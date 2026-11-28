.deals <- function() {
  x <- tibble::tibble(
    sigungu_nm = "서울특별시 강남구",
    umd_nm = c("대치동", "대치동", "역삼동", "개포동", ""),
    jibun = c("316", "316", "736-1", "1**", "5"),
    property_type = "apt",
    apt_nm = c("은마", "은마", "A", "B", "C")
  )
  attr(x, "failed") <- list("kept")
  x
}

test_that(".bldrgst_address builds a lot address, dropping masked lots", {
  expect_equal(
    .bldrgst_address(.deals()),
    c("서울특별시 강남구 대치동 316", "서울특별시 강남구 대치동 316",
      "서울특별시 강남구 역삼동 736-1", "서울특별시 강남구 개포동",
      "서울특별시 강남구"))
})

test_that("rtdown_add_bldrgst passes addresses and type to brhub_bind", {
  skip_if_not_installed("BRHub.molit", "0.2.0")
  seen <- NULL
  testthat::local_mocked_bindings(
    brhub_bind = function(data, address, type, service_key, verbose, ...) {
      seen <<- list(address = address, type = type, key = service_key,
                    addr = data[[address]])
      data$bld_nm <- "X"
      data$brhub_status <- "ok"
      data
    },
    .package = "BRHub.molit")
  out <- rtdown_add_bldrgst(.deals(), service_key = "K", verbose = FALSE)
  expect_equal(seen$address, "bldrgst_address")
  expect_equal(seen$type, "recap_title")
  expect_equal(seen$key, "K")
  expect_equal(seen$addr[3], "서울특별시 강남구 역삼동 736-1")
  expect_equal(nrow(out), 5L)
  expect_equal(out$apt_nm[1], "은마")
  expect_equal(attr(out, "failed"), list("kept"))
  expect_error(rtdown_add_bldrgst(data.frame(x = 1), service_key = "K"),
               "필요한 열이 없습니다")
})

test_that("the question: No returns the download untouched", {
  asked <- 0L
  testthat::local_mocked_bindings(
    .is_interactive = function() TRUE,
    .prompt_yn = function(prompt, ...) {
      asked <<- asked + 1L
      expect_match(prompt, "건축물대장 정보를 불러올까요")
      FALSE
    },
    rtdown_add_bldrgst = function(...) stop("붙이면 안 됨"))
  d <- .deals()
  expect_identical(.maybe_add_bldrgst(d), d)
  expect_equal(asked, 1L)
})

test_that("the question: Yes binds the 총괄표제부", {
  got <- NULL
  testthat::local_mocked_bindings(
    .is_interactive = function() TRUE,
    .prompt_yn = function(prompt, ...) TRUE,
    rtdown_add_bldrgst = function(data, type, ...) {
      got <<- type
      data$bound <- TRUE
      data
    })
  out <- .maybe_add_bldrgst(.deals())
  expect_equal(got, "recap_title")
  expect_true(all(out$bound))
})

test_that("bldrgst = FALSE / TRUE / non-interactive never ask", {
  testthat::local_mocked_bindings(
    .prompt_yn = function(...) stop("물어보면 안 됨"),
    rtdown_add_bldrgst = function(data, ...) {
      data$bound <- TRUE
      data
    })
  d <- .deals()
  testthat::local_mocked_bindings(.is_interactive = function() TRUE)
  expect_identical(.maybe_add_bldrgst(d, bldrgst = FALSE), d)
  expect_true(all(.maybe_add_bldrgst(d, bldrgst = TRUE)$bound))
  expect_identical(.maybe_add_bldrgst(d[0, ], bldrgst = TRUE), d[0, ])
  testthat::local_mocked_bindings(.is_interactive = function() FALSE)
  expect_identical(.maybe_add_bldrgst(d), d)
})

test_that("a failure while binding keeps the downloaded data", {
  testthat::local_mocked_bindings(
    rtdown_add_bldrgst = function(...) stop("boom"))
  d <- .deals()
  out <- NULL
  expect_message(out <- .maybe_add_bldrgst(d, bldrgst = TRUE), "boom")
  expect_identical(out, d)
})
