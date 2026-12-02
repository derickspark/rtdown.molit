#' 실패한 (시군구, 월) 만 다시 받기
#'
#' 다운로드 결과의 `attr(result, "failed")` 에 남은 (시군구, 월) 을 다시
#' 호출해, 성공한 자료를 원래 결과에 합쳐 돌려준다. 네트워크가 끊겼거나
#' 서버가 잠시 오류를 냈을 때, 전체를 처음부터 다시 받지 않아도 된다.
#'
#' @param result `rtdown_apt()` 등이 돌려준 결과.
#' @param service_key,api_timeout,verbose,retries 다운로드 함수와 같다.
#'
#' @return 원래 행 + 새로 받은 행. `attr(result, "failed")` 는 이번에도
#'   실패한 것만 남는다. 건축물대장을 이미 붙인 결과라면 새로 받은 행에는
#'   건축물대장 열이 비어 있으므로, 실패분을 먼저 다시 받은 뒤
#'   [rtdown_add_bldrgst()] 를 실행하는 편이 좋다.
#'
#' @examples
#' \dontrun{
#' df <- rtdown_RH(type = "trade", sido_code = "41", sigungu = "all",
#'                 ymd_from = "202501", ymd_to = "202512", bldrgst = FALSE)
#' length(attr(df, "failed"))        # 실패한 호출 수
#' df <- rtdown_retry_failed(df)     # 실패분만 다시
#' }
#'
#' @export
rtdown_retry_failed <- function(result, service_key = NULL,
                                api_timeout = 30L, verbose = TRUE,
                                retries = 2L) {
  if (!is.data.frame(result)) {
    stop("`result` 는 다운로드 결과 데이터프레임이어야 합니다.", call. = FALSE)
  }
  failed <- attr(result, "failed")
  if (length(failed) == 0L) {
    if (isTRUE(verbose)) cli::cli_alert_success("다시 받을 실패분이 없습니다.")
    return(result)
  }
  fallback_type <- if ("data_type" %in% names(result) && nrow(result) > 0L) {
    as.character(result$data_type[1L])
  } else {
    NA_character_
  }
  if (isTRUE(verbose)) {
    cli::cli_alert_info(sprintf("실패한 %d건을 다시 받습니다.",
                                length(failed)))
  }

  pieces <- list()
  still <- list()
  for (f in failed) {
    type <- f$type %||% fallback_type
    if (is.na(type)) {
      f$error <- "자료 유형(type)을 알 수 없어 다시 받지 못했습니다."
      still[[length(still) + 1L]] <- f
      next
    }
    tib <- tryCatch(
      .fetch_property(property = f$property, type = type,
                      lawd_cd = f$lawd_cd, deal_ymd = f$deal_ymd,
                      service_key = service_key, timeout = api_timeout,
                      sigungu_nm = f$sigungu_nm, retries = retries),
      error = function(e) e
    )
    label <- sprintf("%s (%s) · %s", f$sigungu_nm %||% f$lawd_cd,
                     f$lawd_cd, f$deal_ymd)
    if (inherits(tib, "error")) {
      f$type <- type
      f$error <- conditionMessage(tib)
      still[[length(still) + 1L]] <- f
      if (isTRUE(verbose)) {
        cli::cli_alert_warning(sprintf("%s · 다시 실패: %s", label, f$error))
      }
    } else {
      pieces[[length(pieces) + 1L]] <- tib
      if (isTRUE(verbose)) {
        cli::cli_alert_success(sprintf("%s · %d건", label, nrow(tib)))
      }
    }
  }

  out <- .bind_fill_rows(c(list(tibble::as_tibble(result)), pieces))
  if (nrow(out) == 0L) out <- tibble::as_tibble(result)
  attr(out, "failed") <- still
  attr(out, "aborted") <- FALSE
  if (isTRUE(verbose)) {
    cli::cli_alert_info(sprintf(
      "다시 받기 완료: 성공 %d건 · 여전히 실패 %d건 · 전체 %s행",
      length(pieces), length(still), format(nrow(out), big.mark = ",")))
  }
  out
}
