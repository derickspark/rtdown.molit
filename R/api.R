# MOLIT (국토교통부) RTMSDataSvc API client (internal).
#
# 4가지 부동산 유형 × 매매/전월세 = 총 8개 엔드포인트를 지원한다.
# 모든 엔드포인트는 동일한 요청 변수
# (serviceKey / LAWD_CD / DEAL_YMD / pageNo / numOfRows) 를 받는다.
# XML 응답을 파싱해 list-of-list 로 모은 뒤 .rows_to_tibble() 로 변환한다.

# property_type × data_type → MOLIT 엔드포인트 URL
.PROPERTY_URLS <- list(
  apt = list(
    trade = paste0("https://apis.data.go.kr/1613000/RTMSDataSvcAptTrade/",
                   "getRTMSDataSvcAptTrade"),
    rent  = paste0("https://apis.data.go.kr/1613000/RTMSDataSvcAptRent/",
                   "getRTMSDataSvcAptRent")
  ),
  rh = list(
    # 2026-10 공공데이터포털 명세 변경: 연립다세대 매매만 "2" 버전 주소를 쓴다.
    trade = paste0("https://apis.data.go.kr/1613000/RTMSDataSvcRHTrade2/",
                   "getRTMSDataSvcRHTrade2"),
    rent  = paste0("https://apis.data.go.kr/1613000/RTMSDataSvcRHRent/",
                   "getRTMSDataSvcRHRent")
  ),
  sh = list(
    trade = paste0("https://apis.data.go.kr/1613000/RTMSDataSvcSHTrade/",
                   "getRTMSDataSvcSHTrade"),
    rent  = paste0("https://apis.data.go.kr/1613000/RTMSDataSvcSHRent/",
                   "getRTMSDataSvcSHRent")
  ),
  offi = list(
    trade = paste0("https://apis.data.go.kr/1613000/RTMSDataSvcOffiTrade/",
                   "getRTMSDataSvcOffiTrade"),
    rent  = paste0("https://apis.data.go.kr/1613000/RTMSDataSvcOffiRent/",
                   "getRTMSDataSvcOffiRent")
  )
)

# 화면 표시용 한글 라벨
.PROPERTY_LABELS <- list(
  apt  = "아파트",
  rh   = "연립다세대",
  sh   = "단독/다가구",
  offi = "오피스텔"
)

# 인증 관련 오류 코드에 대한 한 줄 안내.
.auth_hint <- function(code, property, type) {
  svc <- sub(".*/get", "", .resolve_url(property, type))
  switch(
    as.character(code),
    "30" = , "20" = sprintf(
      " \u2014 공공데이터포털에서 `%s` 활용신청이 승인됐는지, 키가 맞는지 확인하세요.",
      svc),
    "22" = " \u2014 일일 호출 한도를 초과했습니다.",
    "31" = " \u2014 키 활용기간이 만료됐습니다.",
    "04" = , "4" = " \u2014 제공기관(국토부) 서버 오류입니다. 포털 점검 공지를 확인하고 나중에 다시 시도하세요.",
    ""
  )
}

.resolve_url <- function(property, type) {
  if (!property %in% names(.PROPERTY_URLS)) {
    stop(sprintf("알 수 없는 부동산 유형: %s", property), call. = FALSE)
  }
  if (!type %in% c("trade", "rent")) {
    stop(sprintf("알 수 없는 거래 유형: %s", type), call. = FALSE)
  }
  .PROPERTY_URLS[[property]][[type]]
}

# 잠깐 뒤 다시 하면 풀릴 수 있는 오류 (네트워크 끊김, 서버 일시 오류 등).
.stop_transient <- function(msg) {
  stop(structure(
    class = c("rtdown_transient", "error", "condition"),
    list(message = msg, call = NULL)
  ))
}

# fn() 을 실행하고, 일시적 오류면 잠깐 쉬었다가 다시 시도한다.
# 인증 오류처럼 다시 해도 같은 오류는 바로 올린다.
.with_retry <- function(fn, retries = 2L, waits = c(2, 5, 10)) {
  retries <- suppressWarnings(as.integer(retries %||% 0L))
  if (is.na(retries) || retries < 0L) retries <- 0L
  attempt <- 0L
  repeat {
    attempt <- attempt + 1L
    out <- tryCatch(fn(), rtdown_transient = function(e) e)
    if (!inherits(out, "rtdown_transient")) return(out)
    if (attempt > retries) {
      msg <- conditionMessage(out)
      if (retries > 0L) {
        msg <- sprintf("%s (%d회 재시도 후에도 실패)", msg, retries)
      }
      stop(msg, call. = FALSE)
    }
    .sleep(waits[min(attempt, length(waits))])
  }
}

.sleep <- function(secs) Sys.sleep(secs)

# 응답 본문 앞부분을 한 줄로 (진단용).
.body_snippet <- function(body, n = 120L) {
  if (length(body) == 0L) return("")
  txt <- tryCatch(rawToChar(body[seq_len(min(length(body), 600L))]),
                  error = function(e) "")
  txt <- iconv(txt, "UTF-8", "UTF-8", sub = "")
  if (is.na(txt)) return("")
  txt <- gsub("<[^>]*>", " ", txt)
  txt <- trimws(gsub("[[:space:]]+", " ", txt))
  substr(txt, 1L, n)
}

# 한 페이지 호출 → list(rows, total). 오류는 stop() / .stop_transient().
.fetch_page <- function(url, decoded_key, lawd_cd, deal_ymd, page,
                        num_of_rows, timeout, property, type) {
  req <- httr2::req_url_query(
    httr2::request(url),
    serviceKey = decoded_key,
    LAWD_CD    = lawd_cd,
    DEAL_YMD   = deal_ymd,
    pageNo     = as.character(page),
    numOfRows  = as.character(num_of_rows)
  )
  req <- httr2::req_user_agent(req, "R-rtdown.molit/0.5.0")
  req <- httr2::req_timeout(req, as.numeric(timeout))
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

  # 인터넷 끊김·DNS 실패·타임아웃은 요청 자체가 실패한다.
  resp <- tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      detail <- conditionMessage(e)
      if (!is.null(e$parent)) {
        detail <- conditionMessage(e$parent)
      }
      detail <- trimws(gsub("[[:space:]]+", " ", detail))
      .stop_transient(sprintf(
        "네트워크 오류 \u2014 인터넷/DNS 연결을 확인하세요: %s", detail))
    }
  )
  status <- httr2::resp_status(resp)
  body <- if (httr2::resp_has_body(resp)) {
    httr2::resp_body_raw(resp)
  } else {
    raw(0)
  }
  # 공공데이터포털은 인증 오류를 HTTP 4xx + XML 본문(OpenAPI_ServiceResponse)
  # 으로 돌려준다. 상태코드만 보고 멈추면 원인이 가려지므로 본문을 먼저 읽는다.
  doc <- tryCatch(
    if (length(body) > 0L) xml2::read_xml(body) else NULL,
    error = function(e) NULL
  )
  if (is.null(doc)) {
    # XML 이 아닌 응답: 관문(게이트웨이)의 차단·과부하·점검 화면 등.
    snip <- .body_snippet(body)
    .stop_transient(sprintf(
      "MOLIT HTTP %d%s \u2014 서버가 XML 이 아닌 응답을 보냈습니다 (일시적 차단·과부하·점검일 수 있음).",
      status, if (nzchar(snip)) sprintf(" [%s]", snip) else ""))
  }

  # OpenAPI_ServiceResponse 형식 인증/쿼터 오류
  rr <- xml2::xml_text(
    xml2::xml_find_first(doc, ".//cmmMsgHeader/returnReasonCode")
  )
  if (!is.na(rr) && nzchar(rr) && !(rr %in% c("00", "0", "000"))) {
    err <- xml2::xml_text(xml2::xml_find_first(doc, ".//cmmMsgHeader/errMsg"))
    auth <- xml2::xml_text(xml2::xml_find_first(doc, ".//cmmMsgHeader/returnAuthMsg"))
    msg <- sprintf("MOLIT API 오류 (HTTP %d, 코드=%s): %s / %s%s",
                   status, rr,
                   if (is.na(err)) "" else err,
                   if (is.na(auth)) "" else auth,
                   .auth_hint(rr, property, type))
    # 01(어플리케이션 오류)·04(HTTP 오류)·05(연결 실패) 는 제공기관 서버의
    # 일시 오류일 수 있어 재시도 대상.
    if (rr %in% c("01", "1", "04", "4", "05", "5")) .stop_transient(msg)
    stop(msg, call. = FALSE)
  }
  if (status %in% c(429L, 500L, 502L, 503L, 504L)) {
    .stop_transient(sprintf("MOLIT HTTP %d", status))
  }
  if (status >= 400L) {
    stop(sprintf("MOLIT HTTP %d", status), call. = FALSE)
  }
  rc <- xml2::xml_text(xml2::xml_find_first(doc, ".//resultCode"))
  if (!is.na(rc) && nzchar(rc) && !(rc %in% c("00", "0", "000"))) {
    rm <- xml2::xml_text(xml2::xml_find_first(doc, ".//resultMsg"))
    stop(sprintf("MOLIT API 오류 (코드=%s): %s",
                 rc, if (is.na(rm)) "" else rm),
         call. = FALSE)
  }

  items <- xml2::xml_find_all(doc, ".//items/item")
  rows <- lapply(items, function(it) {
    kids <- xml2::xml_children(it)
    vals <- xml2::xml_text(kids)
    names(vals) <- xml2::xml_name(kids)
    as.list(vals)
  })
  total <- suppressWarnings(as.integer(
    xml2::xml_text(xml2::xml_find_first(doc, ".//totalCount"))))
  list(rows = rows, total = total)
}

# 단일 (property, type, 시군구, 계약월) 호출 → tibble.
# 페이지네이션 자동 처리.
.fetch_property <- function(property, type, lawd_cd, deal_ymd,
                            service_key, num_of_rows = 1000L,
                            timeout = 30L,
                            sigungu_nm = NA_character_,
                            retries = 2L) {
  url <- .resolve_url(property, type)

  if (is.null(service_key) || !nzchar(service_key)) {
    service_key <- rtdown_get_molit_key()
  }
  if (!nzchar(service_key)) {
    stop("MOLIT 서비스 키가 필요합니다. `rtdown_set_molit_key(...)` 로 설정하세요.",
         call. = FALSE)
  }
  decoded_key <- utils::URLdecode(service_key)

  lawd_cd  <- as.character(lawd_cd)
  deal_ymd <- as.character(deal_ymd)
  if (!grepl("^[0-9]{5}$", lawd_cd)) {
    stop(sprintf("LAWD_CD 는 5자리 숫자여야 합니다: %s", lawd_cd),
         call. = FALSE)
  }
  if (!grepl("^[0-9]{6}$", deal_ymd)) {
    stop(sprintf("DEAL_YMD 는 6자리 YYYYMM 이어야 합니다: %s", deal_ymd),
         call. = FALSE)
  }

  all_rows <- list()
  page <- 1L
  repeat {
    res <- .with_retry(
      function() .fetch_page(url, decoded_key, lawd_cd, deal_ymd, page,
                             num_of_rows, timeout, property, type),
      retries = retries
    )
    all_rows <- c(all_rows, res$rows)
    total_count <- res$total
    if (is.na(total_count)) total_count <- length(all_rows)
    if (length(all_rows) >= total_count || length(res$rows) == 0L) break
    page <- page + 1L
    if (page > 100L) break
  }

  .rows_to_tibble(all_rows, property = property, type = type,
                  lawd_cd = lawd_cd, deal_ymd = deal_ymd,
                  sigungu_nm = sigungu_nm)
}

# 시군구 × 월 순회 → 단일 tibble.
# verbose = TRUE 일 때 cli::cli_progress_bar 로 한 줄 진행 표시
# (현재 항목 / 경과 / 남은 / 총 예상 시간) 를 같이 갱신한다.
.run_download <- function(property, type,
                          lawd_codes, sigungu_names,
                          ymd_list, service_key,
                          timeout = 30L, verbose = TRUE,
                          max_consecutive_fail = 5L, retries = 2L) {
  total <- length(lawd_codes) * length(ymd_list)
  property_label <- .PROPERTY_LABELS[[property]] %||% property
  type_label <- if (type == "trade") "매매" else "전월세"

  if (isTRUE(verbose)) {
    cli::cli_alert_info(sprintf(
      "MOLIT %s %s API · 시군구 %d개 × 기간 %d개월 = 총 %d회 호출",
      property_label, type_label,
      length(lawd_codes), length(ymd_list), total
    ))
  }

  # 진행률 + 시간 표시 (한 줄에 in-place 갱신).
  # 자료 수집 도중 현재 어떤 시군구·월을 호출하는지 (status), 누적
  # 경과 시간 / 남은 예상 시간 (ETA) / 전체 예상 시간을 모두 보여준다.
  # cli 빌트인 토큰은 pb_elapsed / pb_eta 까지만 있고 "총 시간" 은 없으므로,
  # `extra = list(total = ...)` 로 직접 계산해 주입한다.
  pb <- NULL
  start_time <- NULL
  if (isTRUE(verbose) && total > 0L) {
    start_time <- Sys.time()
    pb <- cli::cli_progress_bar(
      name = sprintf("%s %s 다운로드", property_label, type_label),
      total = total,
      format = paste0(
        "[{cli::pb_current}/{cli::pb_total}] {cli::pb_status}  ",
        "\u2502 \uacbd\uacfc {cli::pb_elapsed} ",
        "\u2502 \ub0a8\uc740 ~{cli::pb_eta} ",
        "\u2502 \ucd1d ~{cli::pb_extra$total}"
      ),
      format_done = paste0(
        "{cli::pb_current}/{cli::pb_total}\ud68c \ud638\ucd9c \uc885\ub8cc \u00b7 ",
        "\ucd1d \uc18c\uc694 {cli::pb_elapsed}"
      ),
      extra = list(total = "?"),
      clear = FALSE,
      .auto_close = FALSE
    )
  }

  pieces <- vector("list", total)
  failed <- list()
  k <- 0L
  # 같은 오류가 연속되면 (서버 장애·인증 오류 등) 남은 호출을 중단한다.
  max_fail <- suppressWarnings(as.numeric(max_consecutive_fail %||% 0))
  if (length(max_fail) != 1L || is.na(max_fail) || max_fail <= 0) max_fail <- Inf
  streak <- 0L
  last_err <- NULL
  aborted <- FALSE
  for (i in seq_along(lawd_codes)) {
    sg_code <- lawd_codes[i]
    sg_name <- sigungu_names[i]
    for (ymd in ymd_list) {
      if (aborted) break
      k <- k + 1L
      call_err <- NULL
      label <- sprintf("%s (%s) \u00b7 %s",
                       sg_name %||% sg_code, sg_code, ymd)
      # 진행 표시: 현재 호출 직전에 status 를 위치명으로 갱신.
      if (!is.null(pb)) {
        cli::cli_progress_update(id = pb, set = k - 1L, status = label)
      }
      tib <- tryCatch(
        .fetch_property(property = property, type = type,
                        lawd_cd = sg_code, deal_ymd = ymd,
                        service_key = service_key, timeout = timeout,
                        sigungu_nm = sg_name, retries = retries),
        error = function(e) {
          msg <- conditionMessage(e)
          call_err <<- msg
          failed[[length(failed) + 1L]] <<- list(
            property = property, type = type, lawd_cd = sg_code,
            sigungu_nm = sg_name, deal_ymd = ymd, error = msg
          )
          if (isTRUE(verbose)) {
            cli::cli_alert_warning(sprintf("\u2197 %s \u00b7 \uc2e4\ud328: %s",
                                           label, msg))
          }
          .empty_result(property, type, sg_code, sg_name, ymd)
        }
      )
      pieces[[k]] <- tib
      if (is.null(call_err)) {
        streak <- 0L
        last_err <- NULL
      } else {
        streak <- if (identical(call_err, last_err)) streak + 1L else 1L
        last_err <- call_err
        if (streak >= max_fail && k < total) aborted <- TRUE
      }
      # 호출 완료 후: 카운트 +1 + 총 시간 추정값 갱신.
      if (!is.null(pb)) {
        elapsed_s <- as.numeric(
          difftime(Sys.time(), start_time, units = "secs")
        )
        total_str <- if (k >= 1L && elapsed_s > 0) {
          .fmt_secs(elapsed_s * total / k)
        } else {
          "?"
        }
        cli::cli_progress_update(
          id = pb, set = k, status = label,
          extra = list(total = total_str)
        )
      }
    }
    if (aborted) break
  }
  if (!is.null(pb)) {
    cli::cli_progress_done(id = pb)
  }
  if (aborted) {
    warning(sprintf(paste0(
      "같은 오류가 %d회 연속되어 중단했습니다 (%d/%d회 호출, 남은 %d회 생략). ",
      "마지막 오류: %s"),
      streak, k, total, total - k, last_err), call. = FALSE)
  }

  # 결합이 실패해도 받은 자료를 조용히 버리지 않는다:
  # 경고를 내고 조각들을 attr(result, "pieces") 로 남긴다.
  bind_error <- NULL
  combined <- tryCatch(
    do.call(rbind, pieces),
    error = function(e) {
      bind_error <<- conditionMessage(e)
      .empty_result(property, type)
    }
  )
  if (is.null(combined)) combined <- .empty_result(property, type)
  if (!is.null(bind_error)) {
    warning(sprintf(
      "받은 자료를 하나로 합치지 못했습니다 (%s). 조각은 attr(result, \"pieces\") 에 있습니다.",
      bind_error), call. = FALSE)
  }

  if (isTRUE(verbose)) {
    if (nrow(combined) > 0L) {
      cli::cli_alert_success(sprintf(
        "다운로드 완료: 총 %d건 (실패 %d건)",
        nrow(combined), length(failed)
      ))
    } else {
      cli::cli_alert_info(sprintf("수신 0건 (실패 %d건)", length(failed)))
    }
  }
  combined <- tibble::as_tibble(combined)
  attr(combined, "failed") <- failed
  attr(combined, "aborted") <- aborted
  if (!is.null(bind_error)) attr(combined, "pieces") <- pieces
  combined
}
