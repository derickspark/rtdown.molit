#' 실거래가 결과에 건축물대장 붙이기
#'
#' `rtdown_apt()` 등이 돌려준 실거래가 표의 주소(시군구 + 읍면동 + 지번)로
#' 건축물대장을 조회해 각 거래 행 옆에 붙인다. 조회는 `BRHub.molit`
#' 패키지의 `brhub_bind()` 가 맡는다. 같은 주소는 한 번만 조회한다.
#'
#' 붙이는 대장 종류는 부동산 유형에 따라 다르다.
#' \tabular{lll}{
#'   **유형** \tab **대장** \tab **이유** \cr
#'   아파트 (`rtdown_apt()`) \tab 총괄표제부 \tab 단지 전체가 한 줄 \cr
#'   연립다세대 (`rtdown_RH()`) \tab 표제부 \tab 한 동짜리가 많아 총괄표제부가 없음 \cr
#'   오피스텔 (`rtdown_O()`) \tab 표제부 \tab 위와 같음 \cr
#'   단독/다가구 (`rtdown_SH()`) \tab 붙이지 않음 \tab API 가 지번을 가려서 줌 (`1**`)
#' }
#'
#' 표제부는 건물 한 동마다 한 줄이라, 한 필지에 여러 동이 있으면 그대로
#' 붙일 때 거래 행이 동 수만큼 늘어난다 (실거래가 자료에는 동 정보가 없어
#' 어느 동인지 가릴 수 없다). 그래서 **표제부가 여러 건인 필지는 총괄표제부
#' 한 줄로 바꿔 붙인다** (`multi_recap = TRUE`). 총괄표제부가 없는 필지는
#' 연면적이 가장 큰 표제부 한 건만 남기고 `brhub_message` 에 그 사실을
#' 적는다. 어느 대장이 붙었는지는 `regstr_kind_cd_nm` 열 (`표제부` /
#' `일반건축물` / `총괄표제부`), 그 필지의 표제부 건수는 `bldrgst_n_title`
#' 열에서 볼 수 있다. 따라서 거래 한 건은 항상 한 행으로 남는다.
#'
#' 세 다운로드 함수(아파트·연립다세대·오피스텔)는 대화형 세션에서
#' 다운로드가 끝난 뒤 "건축물대장 정보를 불러올까요?" 라고 묻고, **예** 일
#' 때만 이 함수를 실행한다. **아니오** 면 실거래가 결과를 그대로 돌려주고
#' 끝낸다. 단독/다가구는 묻지 않는다.
#'
#' @param data 실거래가 결과 `tibble` (`sigungu_nm`, `umd_nm`, `jibun` 열
#'   필요).
#' @param type 건축물대장 종류. `NULL` (기본) 이면 자료의 `property_type`
#'   에 따라 위 표대로 정한다. 직접 주려면 `"recap_title"`, `"title"` 등
#'   (`BRHub.molit::brhub_types()` 참고).
#' @param multi_recap `type` 이 `"title"` 일 때만 쓰인다. `TRUE` (기본) 면
#'   표제부가 여러 건인 필지를 총괄표제부 한 줄로 바꾼다. `FALSE` 면
#'   표제부를 그대로 붙여 거래 행이 동 수만큼 늘어난다.
#' @param service_key 인증키. 기본값은 [rtdown_get_molit_key()]. 이 키로
#'   공공데이터포털의 "건축HUB_건축물대장정보 서비스" 활용신청이 되어
#'   있어야 한다.
#' @param verbose 진행 상황 표시 여부.
#' @param ... `BRHub.molit::brhub_bind()` 에 전달되는 인자
#'   (`keep_empty`, `max_rows`, `max_consecutive_fail` 등).
#'
#' @return 입력 열 + `bldrgst_address` (조회에 쓴 주소) + 건축물대장 열 +
#'   상태 열 (`brhub_status`, `brhub_message`, `brhub_n`) +
#'   `bldrgst_n_title` (표제부로 조회했을 때 그 필지의 표제부 건수). 건축물대장 열
#'   이름이 실거래가 열과 겹치면 뒤에 `_br` 이 붙는다.
#'
#' @examples
#' \dontrun{
#' df <- rtdown_apt(type = "trade", lawd_cd = "11680",
#'                  ymd_from = "202504", ymd_to = "202504")
#' out <- rtdown_add_bldrgst(df)                  # 아파트 → 총괄표제부
#' out <- rtdown_add_bldrgst(df, type = "title")  # 표제부로 바꾸기
#'
#' # 다운로드와 한 번에 (묻지 않고 바로 붙이기)
#' out <- rtdown_apt(type = "trade", lawd_cd = "11680",
#'                   ymd_from = "202504", ymd_to = "202504", bldrgst = TRUE)
#' }
#'
#' @export
rtdown_add_bldrgst <- function(data, type = NULL, multi_recap = TRUE,
                               service_key = NULL, verbose = TRUE, ...) {
  .require_brhub()
  if (!is.data.frame(data)) {
    stop("`data` 는 실거래가 결과 데이터프레임이어야 합니다.", call. = FALSE)
  }
  if (is.null(type)) type <- .bldrgst_type_for_data(data)
  need <- c("sigungu_nm", "umd_nm", "jibun")
  miss <- setdiff(need, names(data))
  if (length(miss) > 0L) {
    stop(sprintf("`data` 에 필요한 열이 없습니다: %s",
                 paste(miss, collapse = ", ")), call. = FALSE)
  }
  if (is.null(service_key) || !nzchar(service_key)) {
    service_key <- rtdown_get_molit_key()
  }
  keep_attr <- attributes(data)[c("failed", "aborted", "pieces")]

  data <- tibble::as_tibble(data)
  data$bldrgst_address <- .bldrgst_address(data)


  data$.rt_row <- seq_len(nrow(data))
  out <- BRHub.molit::brhub_bind(
    data, address = "bldrgst_address", type = type,
    service_key = service_key, verbose = verbose, ...
  )
  out$bldrgst_n_title <- NA_integer_
  if (identical(type, "title")) {
    out$bldrgst_n_title <- as.integer(out$brhub_n)
    if (isTRUE(multi_recap)) {
      out <- .replace_multi_with_recap(out, data, service_key = service_key,
                                       verbose = verbose, ...)
    }
  }
  out <- out[order(out$.rt_row), , drop = FALSE]
  out$.rt_row <- NULL
  out <- tibble::as_tibble(out)
  for (nm in names(keep_attr)) {
    if (!is.null(keep_attr[[nm]])) attr(out, nm) <- keep_attr[[nm]]
  }
  out
}

# 표제부가 여러 건(= 한 필지에 건물 여러 동)인 거래는 표제부 대신
# 총괄표제부 한 줄로 바꾼다. 거래 행이 동 수만큼 늘어나지 않게 하기 위함.
# 총괄표제부가 없는 필지는 연면적이 가장 큰 표제부 한 건만 남긴다.
.replace_multi_with_recap <- function(out, data, service_key = NULL,
                                      verbose = TRUE, ...) {
  multi <- !is.na(out$brhub_n) & out$brhub_n > 1L
  if (!any(multi)) return(out)

  single_part <- out[!multi, , drop = FALSE]
  multi_part  <- out[multi, , drop = FALSE]
  ids <- unique(multi_part$.rt_row)
  n_title <- multi_part$bldrgst_n_title[match(ids, multi_part$.rt_row)]

  if (isTRUE(verbose)) {
    cli::cli_alert_info(sprintf(
      "건물이 여러 동인 필지의 거래 %s건은 총괄표제부로 바꿉니다.",
      format(length(ids), big.mark = ",")))
  }
  recap <- BRHub.molit::brhub_bind(
    data[match(ids, data$.rt_row), , drop = FALSE],
    address = "bldrgst_address", type = "recap_title",
    service_key = service_key, verbose = verbose, ...
  )
  recap$bldrgst_n_title <- n_title[match(recap$.rt_row, ids)]

  # 총괄표제부를 못 받은 거래: 연면적이 가장 큰 표제부 한 건으로 대신한다.
  got <- recap$.rt_row[recap$brhub_status == "ok"]
  need_fb <- setdiff(ids, got)
  fallback <- NULL
  if (length(need_fb) > 0L) {
    cand <- multi_part[multi_part$.rt_row %in% need_fb, , drop = FALSE]
    area <- if ("tot_area" %in% names(cand)) cand$tot_area else NA_real_
    area[is.na(area)] <- -Inf
    ord <- order(cand$.rt_row, -area)
    cand <- cand[ord, , drop = FALSE]
    fallback <- cand[!duplicated(cand$.rt_row), , drop = FALSE]
    fallback$brhub_message <- sprintf(
      "총괄표제부 없음 \u2014 표제부 %d건 중 연면적이 가장 큰 1건",
      fallback$bldrgst_n_title)
    recap <- recap[recap$.rt_row %in% got, , drop = FALSE]
  }
  .bind_fill_rows(list(single_part, recap, fallback))
}

# 열이 서로 다른 표들을 NA 로 채워 세로로 합친다.
.bind_fill_rows <- function(lst) {
  lst <- lst[!vapply(lst, function(d) is.null(d) || nrow(d) == 0L,
                     logical(1L))]
  if (length(lst) == 0L) return(tibble::tibble())
  all_names <- unique(unlist(lapply(lst, names), use.names = FALSE))
  cols <- lapply(all_names, function(nm) {
    do.call(c, lapply(lst, function(d) {
      if (nm %in% names(d)) d[[nm]] else rep(NA, nrow(d))
    }))
  })
  names(cols) <- all_names
  tibble::as_tibble(cols)
}

# 부동산 유형별 기본 건축물대장 종류.
#   아파트 → 총괄표제부 (단지 전체 한 줄)
#   연립다세대·오피스텔 → 표제부 (한 동짜리가 많아 총괄표제부가 없다)
#   단독/다가구 → 없음 (API 가 지번을 가려 주므로 조회 불가)
.BLDRGST_TYPE <- c(apt = "recap_title", rh = "title", offi = "title")

.BLDRGST_LABEL <- c(recap_title = "총괄표제부", title = "표제부")

.bldrgst_default_type <- function(property) {
  property <- as.character(property %||% "")
  if (length(property) != 1L || !property %in% names(.BLDRGST_TYPE)) {
    return(NULL)
  }
  unname(.BLDRGST_TYPE[property])
}

# 자료의 property_type 으로 기본 종류를 정한다.
.bldrgst_type_for_data <- function(data) {
  props <- if ("property_type" %in% names(data)) {
    unique(stats::na.omit(as.character(data$property_type)))
  } else {
    character(0)
  }
  if (length(props) == 0L) return("recap_title")
  if (length(props) > 1L) {
    stop(paste0(
      "자료에 부동산 유형이 여러 개 섞여 있습니다 (",
      paste(props, collapse = ", "),
      "). `type` 을 직접 지정하거나 유형별로 나눠 실행하세요."),
      call. = FALSE)
  }
  type <- .bldrgst_default_type(props)
  if (is.null(type)) {
    stop(paste0(
      "단독/다가구는 API 가 지번을 가려서 주므로 (예: 1**) ",
      "건축물대장을 붙일 수 없습니다."), call. = FALSE)
  }
  type
}

# 시군구명 + 읍면동명 + 지번 → brhub_bind 가 읽는 지번 주소.
# 지번이 비었거나 가려진(*) 행은 번지 없이 두어 조회 대상에서 빠지게 한다.
.bldrgst_address <- function(data) {
  sg  <- trimws(as.character(data$sigungu_nm))
  umd <- trimws(as.character(data$umd_nm))
  jib <- trimws(as.character(data$jibun))
  sg[is.na(sg)] <- ""
  umd[is.na(umd)] <- ""
  jib[is.na(jib)] <- ""
  ok <- nzchar(umd) & grepl("^(산)?[0-9]+(-[0-9]+)?$", jib)
  out <- trimws(paste(sg, umd))
  out[ok] <- paste(out[ok], jib[ok])
  out
}

.BRHUB_MIN_VERSION <- "0.2.0"

.has_brhub <- function() {
  requireNamespace("BRHub.molit", quietly = TRUE) &&
    utils::packageVersion("BRHub.molit") >= .BRHUB_MIN_VERSION
}

.require_brhub <- function() {
  if (!.has_brhub()) {
    stop(paste0(
      "건축물대장 연결에는 BRHub.molit (>= ", .BRHUB_MIN_VERSION,
      ") 패키지가 필요합니다. 설치:\n",
      "  devtools::install_github(\"derickspark/BRHub.molit\")"),
      call. = FALSE)
  }
  invisible(TRUE)
}

.is_interactive <- function() interactive()

# 다운로드 직후: 건축물대장을 붙일지 정하고(필요하면 묻고) 붙인다.
#   단독/다가구      → 묻지도 붙이지도 않는다 (지번이 가려져 조회 불가)
#   bldrgst = FALSE → 그대로 반환
#   bldrgst = TRUE  → 묻지 않고 붙임
#   bldrgst = NULL  → 대화형이면 묻고, 아니면 그대로 반환
# 종류(bldrgst_type)를 주지 않으면 유형별 기본값을 쓴다:
#   아파트 = 총괄표제부, 연립다세대·오피스텔 = 표제부.
.maybe_add_bldrgst <- function(result, property, bldrgst = NULL,
                               bldrgst_type = NULL,
                               service_key = NULL, verbose = TRUE) {
  if (isFALSE(bldrgst)) return(result)
  if (!is.data.frame(result) || nrow(result) == 0L) return(result)

  type <- bldrgst_type %||% .bldrgst_default_type(property)
  if (is.null(type)) {
    # 단독/다가구: 묻지 않는다.
    if (isTRUE(bldrgst) && isTRUE(verbose)) {
      cli::cli_alert_warning(paste0(
        "단독/다가구는 API 가 지번을 가려서 주므로 건축물대장을 ",
        "붙이지 않습니다."))
    }
    return(result)
  }
  label <- .BLDRGST_LABEL[type]
  if (is.na(label)) label <- type

  if (is.null(bldrgst)) {
    if (!.is_interactive()) return(result)
    n_addr <- length(unique(.bldrgst_address(result)))
    cli::cli_h2("건축물대장")
    yes <- .prompt_yn(sprintf(
      "건축물대장 정보를 불러올까요? (%s \u00b7 서로 다른 주소 %s개 \u2192 약 %s회 호출) (y/N): ",
      label, format(n_addr, big.mark = ","), format(n_addr, big.mark = ",")),
      default_yes = FALSE)
    # 아니오 → 실거래가 결과 그대로 종료
    if (!isTRUE(yes)) return(result)
  }

  # 예 → 건축물대장 연결. 실패해도 받아 둔 실거래가 결과는 지킨다.
  tryCatch(
    rtdown_add_bldrgst(result, type = type,
                       service_key = service_key, verbose = verbose),
    error = function(e) {
      cli::cli_alert_danger(sprintf(
        "건축물대장을 붙이지 못했습니다 \u2014 실거래가 결과만 반환합니다: %s",
        conditionMessage(e)))
      result
    }
  )
}
