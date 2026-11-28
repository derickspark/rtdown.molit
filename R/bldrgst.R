#' 실거래가 결과에 건축물대장 붙이기
#'
#' `rtdown_apt()` 등이 돌려준 실거래가 표의 주소(시군구 + 읍면동 + 지번)로
#' 건축물대장을 조회해 각 거래 행 옆에 붙인다. 조회는 `BRHub.molit`
#' 패키지의 `brhub_bind()` 가 맡는다. 같은 주소는 한 번만 조회한다.
#'
#' 기본은 **총괄표제부**다. 총괄표제부는 한 필지에 건물이 여러 동인
#' 경우(아파트 단지 등)에만 있으므로, 한 동짜리 건물(빌라·오피스텔 다수)은
#' `brhub_status` 가 `"no_data"` 로 남는다. 그런 자료는
#' `type = "title"` (표제부) 로 받는 편이 낫다.
#'
#' 단독/다가구(`rtdown_SH()`) 는 API 가 지번을 가려서 주므로 (`1**`)
#' 건축물대장을 붙일 수 없다.
#'
#' 네 다운로드 함수는 대화형 세션에서 다운로드가 끝난 뒤
#' "건축물대장 정보를 불러올까요?" 라고 묻고, **예** 일 때만 이 함수를
#' 실행한다. **아니오** 면 실거래가 결과를 그대로 돌려주고 끝낸다.
#'
#' @param data 실거래가 결과 `tibble` (`sigungu_nm`, `umd_nm`, `jibun` 열
#'   필요).
#' @param type 건축물대장 종류. 기본 `"recap_title"` (총괄표제부).
#'   `BRHub.molit::brhub_types()` 참고.
#' @param service_key 인증키. 기본값은 [rtdown_get_molit_key()]. 이 키로
#'   공공데이터포털의 "건축HUB_건축물대장정보 서비스" 활용신청이 되어
#'   있어야 한다.
#' @param verbose 진행 상황 표시 여부.
#' @param ... `BRHub.molit::brhub_bind()` 에 전달되는 인자
#'   (`keep_empty`, `max_rows`, `max_consecutive_fail` 등).
#'
#' @return 입력 열 + `bldrgst_address` (조회에 쓴 주소) + 건축물대장 열 +
#'   상태 열 (`brhub_status`, `brhub_message`, `brhub_n`). 건축물대장 열
#'   이름이 실거래가 열과 겹치면 뒤에 `_br` 이 붙는다.
#'
#' @examples
#' \dontrun{
#' df <- rtdown_apt(type = "trade", lawd_cd = "11680",
#'                  ymd_from = "202504", ymd_to = "202504")
#' out <- rtdown_add_bldrgst(df)                  # 총괄표제부
#' out <- rtdown_add_bldrgst(df, type = "title")  # 표제부
#'
#' # 다운로드와 한 번에 (묻지 않고 바로 붙이기)
#' out <- rtdown_apt(type = "trade", lawd_cd = "11680",
#'                   ymd_from = "202504", ymd_to = "202504", bldrgst = TRUE)
#' }
#'
#' @export
rtdown_add_bldrgst <- function(data, type = "recap_title",
                               service_key = NULL, verbose = TRUE, ...) {
  .require_brhub()
  if (!is.data.frame(data)) {
    stop("`data` 는 실거래가 결과 데이터프레임이어야 합니다.", call. = FALSE)
  }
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

  if ("property_type" %in% names(data) &&
      any(data$property_type == "sh", na.rm = TRUE) && isTRUE(verbose)) {
    cli::cli_alert_warning(paste0(
      "단독/다가구는 API 가 지번을 가려서 주므로 (예: 1**) ",
      "건축물대장을 찾을 수 없습니다."))
  }

  out <- BRHub.molit::brhub_bind(
    data, address = "bldrgst_address", type = type,
    service_key = service_key, verbose = verbose, ...
  )
  for (nm in names(keep_attr)) {
    if (!is.null(keep_attr[[nm]])) attr(out, nm) <- keep_attr[[nm]]
  }
  out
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
#   bldrgst = FALSE → 그대로 반환
#   bldrgst = TRUE  → 묻지 않고 붙임
#   bldrgst = NULL  → 대화형이면 묻고, 아니면 그대로 반환
.maybe_add_bldrgst <- function(result, bldrgst = NULL,
                               bldrgst_type = "recap_title",
                               service_key = NULL, verbose = TRUE) {
  if (isFALSE(bldrgst)) return(result)
  if (!is.data.frame(result) || nrow(result) == 0L) return(result)

  if (is.null(bldrgst)) {
    if (!.is_interactive()) return(result)
    n_addr <- length(unique(.bldrgst_address(result)))
    cli::cli_h2("건축물대장")
    yes <- .prompt_yn(sprintf(
      "건축물대장 정보를 불러올까요? (총괄표제부 · 서로 다른 주소 %s개 → 약 %s회 호출) (y/N): ",
      format(n_addr, big.mark = ","), format(n_addr, big.mark = ",")),
      default_yes = FALSE)
    # 아니오 → 실거래가 결과 그대로 종료
    if (!isTRUE(yes)) return(result)
  }

  # 예 → 건축물대장 연결. 실패해도 받아 둔 실거래가 결과는 지킨다.
  tryCatch(
    rtdown_add_bldrgst(result, type = bldrgst_type,
                       service_key = service_key, verbose = verbose),
    error = function(e) {
      cli::cli_alert_danger(sprintf(
        "건축물대장을 붙이지 못했습니다 — 실거래가 결과만 반환합니다: %s",
        conditionMessage(e)))
      result
    }
  )
}
