#' Interactively download MOLIT 부동산 실거래 자료
#'
#' Each of these four functions walks the user through the same five
#' sequential menu / readline prompts:
#' \enumerate{
#'   \item 자료 유형 선택 (매매 / 전월세)
#'   \item 시·도 선택
#'   \item 해당 시·도의 \dQuote{전체} 또는 시·군·구 하나 선택
#'   \item 시작 연월 (YYYYMM) 입력
#'   \item 종료 연월 (YYYYMM) 입력
#' }
#' and then performs the corresponding MOLIT API calls (시군구 × 월 순회) and
#' returns a single combined `tibble`. The four functions differ only in
#' which MOLIT endpoint family they hit:
#'
#' \describe{
#'   \item{\code{rtdown_apt()}}{아파트 매매(`RTMSDataSvcAptTrade`) /
#'     전월세(`RTMSDataSvcAptRent`)}
#'   \item{\code{rtdown_RH()}}{연립다세대 매매(`RTMSDataSvcRHTrade2`) /
#'     전월세(`RTMSDataSvcRHRent`)}
#'   \item{\code{rtdown_SH()}}{단독/다가구 매매(`RTMSDataSvcSHTrade`) /
#'     전월세(`RTMSDataSvcSHRent`)}
#'   \item{\code{rtdown_O()}}{오피스텔 매매(`RTMSDataSvcOffiTrade`) /
#'     전월세(`RTMSDataSvcOffiRent`)}
#' }
#'
#' All five prompt values can also be passed as arguments — when **every**
#' prompt argument is supplied (`type`, `sido_code`, `sigungu` 또는
#' `lawd_cd`, `ymd_from`, `ymd_to`), the function runs non-interactively
#' and never reads from `stdin` (useful for tests / scripting).
#'
#' @param type Optional `"trade"` (매매) or `"rent"` (전월세). If `NULL`,
#'   shows an interactive menu prompt.
#' @param sido_code Optional 2-digit 시도 code (e.g. `"11"`). If `NULL`, asks.
#' @param sigungu Optional. `"all"` for the entire 시도, or a single 시군구
#'   한글명 (e.g. `"강남구"`) — must be unique within the 시도. Mutually
#'   exclusive with `lawd_cd`.
#' @param lawd_cd Optional 5-digit 시군구 코드. Bypasses both `sido_code` and
#'   `sigungu` lookups when supplied.
#' @param ymd_from,ymd_to Optional YYYYMM character (length-1).
#' @param service_key MOLIT service key. Defaults to
#'   [rtdown_get_molit_key()] (which reads `RTDOWN_MOLIT_KEY`).
#' @param api_timeout Per-request timeout in seconds (default 30).
#' @param verbose If `TRUE` (default), prints `cli` progress.
#' @param confirm If `TRUE` (default) and the resulting plan involves more
#'   than one API call, ask for `y/N` confirmation before downloading.
#' @param max_consecutive_fail 같은 오류로 연속 실패한 호출이 이 횟수에
#'   이르면 남은 호출을 중단한다 (기본 5). 서버 장애나 인증 오류 때 호출
#'   한도를 아끼기 위함. `0` 또는 `Inf` 면 끄기. 중단되면 그때까지 받은
#'   자료를 반환하고 `attr(result, "aborted")` 가 `TRUE` 가 된다.
#' @param retries 네트워크 끊김·DNS 실패·서버 일시 오류 때 호출 하나당 다시
#'   시도할 횟수 (기본 2, 각각 2초·5초 쉰 뒤). 인증 오류처럼 다시 해도 같은
#'   오류는 재시도하지 않는다. `0` 이면 끄기. 그래도 실패한 (시군구, 월) 은
#'   [rtdown_retry_failed()] 로 나중에 다시 받을 수 있다.
#' @param bldrgst 다운로드 후 건축물대장을 붙일지. `NULL` (기본) 이면
#'   대화형 세션에서 "건축물대장 정보를 불러올까요?" 라고 묻고, 예일 때만
#'   붙인다 (아니오면 실거래가 결과 그대로 종료, 비대화형이면 묻지 않고
#'   붙이지도 않음). `TRUE` 는 묻지 않고 붙이고, `FALSE` 는 묻지도 붙이지도
#'   않는다. **단독/다가구 (`rtdown_SH()`) 는 묻지 않는다** (API 가 지번을
#'   가려 주어 조회할 수 없음). `BRHub.molit` 패키지가 필요하다. 자세한
#'   내용은 [rtdown_add_bldrgst()].
#' @param bldrgst_type 붙일 건축물대장 종류. `NULL` (기본) 이면 아파트는
#'   `"recap_title"` (총괄표제부), 연립다세대·오피스텔은 `"title"` (표제부).
#'
#' @return A `tibble` of all transactions (one row per 거래/계약).
#'   Columns include `lawd_cd`, `sigungu_nm`, `deal_ymd`, `data_type`,
#'   `property_type` (`"apt"` / `"rh"` / `"sh"` / `"offi"`), schema fields
#'   (`apt_nm`, `mhouse_nm`, `house_type`, `offi_nm`, `floor`,
#'   `exclu_use_ar`, `land_ar`, `plottage_ar`, `total_floor_ar`, ...), derived
#'   `deal_amount_won` / `price_per_m2_won` (전용면적 기준, 단독/다가구는
#'   연면적 기준; or rent equivalents),
#'   `full_address`, `full_address_road`, `deal_date`.
#'   `attr(result, "failed")` is a list of `(property, lawd_cd, sigungu_nm,
#'   deal_ymd, error)` records for any failed (sigungu, month) pairs.
#'
#' @examples
#' \dontrun{
#' rtdown_set_molit_key("...")
#'
#' # 인터랙티브 — 5단계 메뉴
#' df_apt  <- rtdown_apt()
#' df_rh   <- rtdown_RH()
#' df_sh   <- rtdown_SH()
#' df_offi <- rtdown_O()
#'
#' # 비대화형 (스크립트용) — 모든 인자 직접 전달
#' df <- rtdown_apt(
#'   type = "trade", sido_code = "11", sigungu = "강남구",
#'   ymd_from = "202501", ymd_to = "202604"
#' )
#' df <- rtdown_O(
#'   type = "trade", lawd_cd = "11680",
#'   ymd_from = "202501", ymd_to = "202604"
#' )
#' }
#'
#' @name rtdown_property
NULL

#' @rdname rtdown_property
#' @export
rtdown_apt <- function(type = NULL, sido_code = NULL, sigungu = NULL,
                       lawd_cd = NULL, ymd_from = NULL, ymd_to = NULL,
                       service_key = NULL, api_timeout = 30L,
                       verbose = TRUE, confirm = TRUE,
                       max_consecutive_fail = 5L,
                       bldrgst = NULL, bldrgst_type = NULL, retries = 2L) {
  .rtdown_property(property = "apt",
                   type = type, sido_code = sido_code, sigungu = sigungu,
                   lawd_cd = lawd_cd, ymd_from = ymd_from, ymd_to = ymd_to,
                   service_key = service_key, api_timeout = api_timeout,
                   verbose = verbose, confirm = confirm,
                   max_consecutive_fail = max_consecutive_fail,
                   bldrgst = bldrgst, bldrgst_type = bldrgst_type,
                   retries = retries)
}

#' @rdname rtdown_property
#' @export
rtdown_RH <- function(type = NULL, sido_code = NULL, sigungu = NULL,
                      lawd_cd = NULL, ymd_from = NULL, ymd_to = NULL,
                      service_key = NULL, api_timeout = 30L,
                      verbose = TRUE, confirm = TRUE,
                      max_consecutive_fail = 5L,
                      bldrgst = NULL, bldrgst_type = NULL, retries = 2L) {
  .rtdown_property(property = "rh",
                   type = type, sido_code = sido_code, sigungu = sigungu,
                   lawd_cd = lawd_cd, ymd_from = ymd_from, ymd_to = ymd_to,
                   service_key = service_key, api_timeout = api_timeout,
                   verbose = verbose, confirm = confirm,
                   max_consecutive_fail = max_consecutive_fail,
                   bldrgst = bldrgst, bldrgst_type = bldrgst_type,
                   retries = retries)
}

#' @rdname rtdown_property
#' @export
rtdown_SH <- function(type = NULL, sido_code = NULL, sigungu = NULL,
                      lawd_cd = NULL, ymd_from = NULL, ymd_to = NULL,
                      service_key = NULL, api_timeout = 30L,
                      verbose = TRUE, confirm = TRUE,
                      max_consecutive_fail = 5L,
                      bldrgst = NULL, bldrgst_type = NULL, retries = 2L) {
  .rtdown_property(property = "sh",
                   type = type, sido_code = sido_code, sigungu = sigungu,
                   lawd_cd = lawd_cd, ymd_from = ymd_from, ymd_to = ymd_to,
                   service_key = service_key, api_timeout = api_timeout,
                   verbose = verbose, confirm = confirm,
                   max_consecutive_fail = max_consecutive_fail,
                   bldrgst = bldrgst, bldrgst_type = bldrgst_type,
                   retries = retries)
}

#' @rdname rtdown_property
#' @export
rtdown_O <- function(type = NULL, sido_code = NULL, sigungu = NULL,
                     lawd_cd = NULL, ymd_from = NULL, ymd_to = NULL,
                     service_key = NULL, api_timeout = 30L,
                     verbose = TRUE, confirm = TRUE,
                     max_consecutive_fail = 5L,
                     bldrgst = NULL, bldrgst_type = NULL, retries = 2L) {
  .rtdown_property(property = "offi",
                   type = type, sido_code = sido_code, sigungu = sigungu,
                   lawd_cd = lawd_cd, ymd_from = ymd_from, ymd_to = ymd_to,
                   service_key = service_key, api_timeout = api_timeout,
                   verbose = verbose, confirm = confirm,
                   max_consecutive_fail = max_consecutive_fail,
                   bldrgst = bldrgst, bldrgst_type = bldrgst_type,
                   retries = retries)
}

# ── 공통 본체 ─────────────────────────────────────────────────────

.rtdown_property <- function(property,
                             type, sido_code, sigungu, lawd_cd,
                             ymd_from, ymd_to,
                             service_key, api_timeout,
                             verbose, confirm,
                             max_consecutive_fail = 5L,
                             bldrgst = NULL, bldrgst_type = NULL, retries = 2L) {
  if (!property %in% names(.PROPERTY_URLS)) {
    stop(sprintf("알 수 없는 부동산 유형: %s", property), call. = FALSE)
  }
  property_label <- .PROPERTY_LABELS[[property]] %||% property

  # ── Step 1: 자료 유형 ──────────────────────────────────
  if (is.null(type)) {
    .require_interactive("자료 유형(type)")
    cli::cli_h2(sprintf("[ 1 / 5 ] %s 자료 유형", property_label))
    api_label <- function(t) {
      sub("^.*/get", "", .resolve_url(property, t))
    }
    type_choices <- c(
      sprintf("%s 매매 (%s)", property_label, api_label("trade")),
      sprintf("%s 전월세 (%s)", property_label, api_label("rent"))
    )
    type_choice <- .menu_prompt(
      type_choices,
      prompt = sprintf("%s 자료 유형을 선택하세요 (1-%d, 0=취소): ",
                       property_label, length(type_choices))
    )
    if (type_choice == 0L) {
      cli::cli_alert_warning("취소되었습니다.")
      return(invisible(NULL))
    }
    type <- if (type_choice == 1L) "trade" else "rent"
  }
  type <- match.arg(type, c("trade", "rent"))
  type_label <- if (type == "trade") "매매" else "전월세"

  # ── Step 2: 시·도 ──────────────────────────────────────
  sido_df <- rtdown_sido_table()
  if (is.null(sido_code) && is.null(lawd_cd)) {
    .require_interactive("시·도 (sido_code)")
    cli::cli_h2("[ 2 / 5 ] 시·도")
    labels <- sprintf("%s  (%s)", sido_df$sido_name, sido_df$sido_code)
    sido_choice <- .menu_prompt(
      labels,
      prompt = sprintf("시·도를 선택하세요 (1-%d, 0=취소): ", length(labels))
    )
    if (sido_choice == 0L) {
      cli::cli_alert_warning("취소되었습니다.")
      return(invisible(NULL))
    }
    sido_code <- sido_df$sido_code[sido_choice]
  }
  if (is.null(sido_code) && !is.null(lawd_cd)) {
    sido_code <- substr(as.character(lawd_cd), 1L, 2L)
  }
  sido_code <- as.character(sido_code)
  sido_name_row <- sido_df$sido_name[sido_df$sido_code == sido_code]
  if (length(sido_name_row) == 0L) {
    stop(sprintf("알 수 없는 시·도 코드: %s", sido_code), call. = FALSE)
  }
  sido_name <- sido_name_row[1L]

  # ── Step 3: 시·군·구 (전체 또는 단일) ─────────────────
  sg_df <- rtdown_sigungu_table(sido_code)
  if (nrow(sg_df) == 0L) {
    stop(sprintf("시·도 %s(%s) 산하 시군구를 찾을 수 없습니다.",
                 sido_name, sido_code), call. = FALSE)
  }
  if (is.null(lawd_cd) && is.null(sigungu)) {
    .require_interactive("시·군·구 (sigungu / lawd_cd)")
    cli::cli_h2("[ 3 / 5 ] 시·군·구")
    sg_choices <- c(
      sprintf("(전체) %s 산하 %d개 시군구", sido_name, nrow(sg_df)),
      sprintf("%s  (%s)", sg_df$sigungu_name, sg_df$lawd_cd)
    )
    sg_choice <- .menu_prompt(
      sg_choices,
      prompt = sprintf(
        "%s 의 시·군·구를 선택하세요 (1=전체, 2-%d=개별, 0=취소): ",
        sido_name, length(sg_choices))
    )
    if (sg_choice == 0L) {
      cli::cli_alert_warning("취소되었습니다.")
      return(invisible(NULL))
    }
    if (sg_choice == 1L) {
      lawd_codes    <- sg_df$lawd_cd
      sigungu_names <- sg_df$sigungu_name
      location_label <- sprintf("%s 전체 (%d개)", sido_name, nrow(sg_df))
    } else {
      idx <- sg_choice - 1L
      lawd_codes    <- sg_df$lawd_cd[idx]
      sigungu_names <- sg_df$sigungu_name[idx]
      location_label <- sg_df$sigungu_name[idx]
    }
  } else if (!is.null(lawd_cd)) {
    lawd_cd <- as.character(lawd_cd)
    matched <- sg_df[sg_df$lawd_cd == lawd_cd, , drop = FALSE]
    if (nrow(matched) == 0L) {
      # 구가 있는 시의 시 코드 (수원시 41110 등) 인지 확인해 안내한다.
      all_sg <- rtdown_sigungu_table(sido_code, callable_only = FALSE)
      parent <- all_sg$sigungu_name[all_sg$lawd_cd == lawd_cd]
      if (length(parent) == 1L) {
        kids <- sg_df[startsWith(sg_df$sigungu_name, paste0(parent, " ")), ,
                      drop = FALSE]
        stop(sprintf(paste0(
          "`lawd_cd = '%s'` (%s) 는 구가 있는 시의 코드라 실거래가 자료가 ",
          "없습니다. 구 코드를 쓰세요: %s"),
          lawd_cd, parent,
          paste(sprintf("%s(%s)", sub(paste0(parent, " "), "",
                                      kids$sigungu_name, fixed = TRUE),
                        kids$lawd_cd), collapse = ", ")), call. = FALSE)
      }
      stop(sprintf("`lawd_cd = '%s'` 가 시·도 %s 안에 없습니다.",
                   lawd_cd, sido_name), call. = FALSE)
    }
    lawd_codes    <- matched$lawd_cd
    sigungu_names <- matched$sigungu_name
    location_label <- matched$sigungu_name
  } else {
    sigungu <- as.character(sigungu)
    if (identical(tolower(sigungu), "all") ||
        identical(sigungu, "전체")) {
      lawd_codes    <- sg_df$lawd_cd
      sigungu_names <- sg_df$sigungu_name
      location_label <- sprintf("%s 전체 (%d개)", sido_name, nrow(sg_df))
    } else {
      matched <- sg_df[grepl(sigungu, sg_df$sigungu_name, fixed = TRUE), ,
                       drop = FALSE]
      if (nrow(matched) == 0L) {
        stop(sprintf("`sigungu = '%s'` 와 일치하는 시군구가 없습니다.",
                     sigungu), call. = FALSE)
      }
      if (nrow(matched) > 1L) {
        stop(sprintf(
          "`sigungu = '%s'` 가 %d개와 매치됩니다 — 정확한 한글명 또는 lawd_cd 로 지정하세요: %s",
          sigungu, nrow(matched),
          paste(matched$sigungu_name, collapse = ", ")
        ), call. = FALSE)
      }
      lawd_codes    <- matched$lawd_cd
      sigungu_names <- matched$sigungu_name
      location_label <- matched$sigungu_name
    }
  }

  # ── Step 4: 시작 YYYYMM ────────────────────────────────
  if (is.null(ymd_from)) {
    .require_interactive("시작 연월 (ymd_from)")
    cli::cli_h2("[ 4 / 5 ] 시작 연월")
    ymd_from <- .prompt_ymd(
      "시작 연월 (YYYYMM 6자리 숫자, 예: 202501, 빈 입력=취소): "
    )
    if (is.null(ymd_from)) return(invisible(NULL))
  }

  # ── Step 5: 종료 YYYYMM ────────────────────────────────
  if (is.null(ymd_to)) {
    .require_interactive("종료 연월 (ymd_to)")
    cli::cli_h2("[ 5 / 5 ] 종료 연월")
    ymd_to <- .prompt_ymd(
      "종료 연월 (YYYYMM 6자리 숫자, 예: 202604, 빈 입력=취소): "
    )
    if (is.null(ymd_to)) return(invisible(NULL))
  }

  ymd_from <- as.character(ymd_from)
  ymd_to <- as.character(ymd_to)
  ymd_list <- .expand_month_range(ymd_from, ymd_to)

  # ── 다운로드 계획 요약 + 확인 ──────────────────────────
  total_calls <- length(lawd_codes) * length(ymd_list)
  cli::cli_h2("다운로드 계획")
  cli::cli_ul(c(
    sprintf("부동산  : %s", property_label),
    sprintf("자료 유형: %s", type_label),
    sprintf("지역    : %s", location_label),
    sprintf("기간    : %s ~ %s (%d개월)",
            ymd_list[1L], ymd_list[length(ymd_list)], length(ymd_list)),
    sprintf("API 호출: 시군구 %d × 월 %d = 총 %d회",
            length(lawd_codes), length(ymd_list), total_calls)
  ))

  if (isTRUE(confirm) && interactive() && total_calls > 1L) {
    if (!.prompt_yn("진행할까요? (y/N): ", default_yes = FALSE)) {
      cli::cli_alert_warning("취소되었습니다.")
      return(invisible(NULL))
    }
  }

  # ── 실행 ───────────────────────────────────────────────
  result <- .run_download(
    property      = property,
    type          = type,
    lawd_codes    = lawd_codes,
    sigungu_names = sigungu_names,
    ymd_list      = ymd_list,
    service_key   = service_key,
    timeout       = api_timeout,
    verbose       = verbose,
    max_consecutive_fail = max_consecutive_fail,
    retries       = retries
  )

  # ── 마지막 질문: 건축물대장 연결 ───────────────────────
  # 아니오 → 그대로 종료, 예 → 주소 기준으로 건축물대장을 붙인다
  # (아파트 = 총괄표제부, 연립다세대·오피스텔 = 표제부, 단독/다가구 = 묻지 않음).
  .maybe_add_bldrgst(result, property = property, bldrgst = bldrgst,
                     bldrgst_type = bldrgst_type,
                     service_key = service_key, verbose = verbose)
}

# 인터랙티브 환경이 아닌데 인자도 안 주어졌을 때 명확한 에러.
.require_interactive <- function(label) {
  if (!interactive()) {
    stop(sprintf(
      "비대화형 환경에서는 `%s` 를 인자로 직접 전달해야 합니다.", label
    ), call. = FALSE)
  }
  invisible(NULL)
}
