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
      data$brhub_n <- 1L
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
  expect_identical(.maybe_add_bldrgst(d, "apt"), d)
  expect_equal(asked, 1L)
})

test_that("the question: Yes binds the register type for the property", {
  got <- NULL
  prompts <- character(0)
  testthat::local_mocked_bindings(
    .is_interactive = function() TRUE,
    .prompt_yn = function(prompt, ...) {
      prompts <<- c(prompts, prompt)
      TRUE
    },
    rtdown_add_bldrgst = function(data, type, ...) {
      got <<- c(got, type)
      data$bound <- TRUE
      data
    })
  out <- .maybe_add_bldrgst(.deals(), "apt")
  expect_true(all(out$bound))
  .maybe_add_bldrgst(.deals(), "rh")
  .maybe_add_bldrgst(.deals(), "offi")
  expect_equal(got, c("recap_title", "title", "title"))
  expect_match(prompts[1], "총괄표제부")
  expect_match(prompts[2], "\\(표제부")
  expect_match(prompts[3], "\\(표제부")
  # 직접 지정하면 그 종류를 쓴다
  .maybe_add_bldrgst(.deals(), "apt", bldrgst_type = "title")
  expect_equal(got[4], "title")
})

test_that("단독/다가구 is never asked and never bound", {
  testthat::local_mocked_bindings(
    .is_interactive = function() TRUE,
    .prompt_yn = function(...) stop("물어보면 안 됨"),
    rtdown_add_bldrgst = function(...) stop("붙이면 안 됨"))
  d <- .deals()
  expect_identical(.maybe_add_bldrgst(d, "sh"), d)
  expect_identical(.maybe_add_bldrgst(d, "sh", bldrgst = TRUE,
                                      verbose = FALSE), d)
})

test_that("default type follows property_type in the data", {
  d <- .deals()
  expect_equal(.bldrgst_type_for_data(d), "recap_title")
  d$property_type <- "rh"
  expect_equal(.bldrgst_type_for_data(d), "title")
  d$property_type <- "offi"
  expect_equal(.bldrgst_type_for_data(d), "title")
  d$property_type <- "sh"
  expect_error(.bldrgst_type_for_data(d), "단독/다가구")
  d$property_type <- c("apt", "rh", "apt", "apt", "apt")
  expect_error(.bldrgst_type_for_data(d), "여러 개 섞여")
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
  expect_identical(.maybe_add_bldrgst(d, "apt", bldrgst = FALSE), d)
  expect_true(all(.maybe_add_bldrgst(d, "apt", bldrgst = TRUE)$bound))
  expect_identical(.maybe_add_bldrgst(d[0, ], "apt", bldrgst = TRUE), d[0, ])
  testthat::local_mocked_bindings(.is_interactive = function() FALSE)
  expect_identical(.maybe_add_bldrgst(d, "apt"), d)
})

test_that("a failure while binding keeps the downloaded data", {
  testthat::local_mocked_bindings(
    rtdown_add_bldrgst = function(...) stop("boom"))
  d <- .deals()
  out <- NULL
  expect_message(out <- .maybe_add_bldrgst(d, "apt", bldrgst = TRUE), "boom")
  expect_identical(out, d)
})

# brhub_bind 흉내: 주소별로 정해 둔 표제부/총괄표제부 건수를 돌려준다.
.fake_brhub_bind <- function(calls) {
  function(data, address, type, service_key, verbose, ...) {
    calls$types <- c(calls$types, type)
    addr <- data[[address]]
    rows <- lapply(seq_len(nrow(data)), function(i) {
      a <- addr[i]
      n <- if (type == "title") {
        if (grepl("316$", a)) 3L else if (grepl("700$", a)) 2L else
          if (grepl("736-1$", a)) 1L else 0L
      } else {
        if (grepl("316$", a)) 1L else 0L   # 700 번지는 총괄표제부 없음
      }
      base <- data[rep(i, max(n, 1L)), , drop = FALSE]
      if (n > 0L) {
        base$regstr_kind_cd_nm <- if (type == "title") "표제부" else "총괄표제부"
        base$bld_nm <- paste0(type, seq_len(n))
        base$tot_area <- c(10, 30, 20)[seq_len(n)]
      } else {
        base$regstr_kind_cd_nm <- NA_character_
        base$bld_nm <- NA_character_
        base$tot_area <- NA_real_
      }
      if (type == "recap_title") {
        base$main_bld_cnt <- if (n > 0L) 3 else NA_real_
      }
      base$brhub_status <- if (n > 0L) "ok" else "no_data"
      base$brhub_message <- ""
      base$brhub_n <- n
      base
    })
    tibble::as_tibble(do.call(rbind, rows))
  }
}

.rh_deals <- function() tibble::tibble(
  deal = 1:5,
  sigungu_nm = "서울특별시 강남구",
  umd_nm = c("대치동", "역삼동", "대치동", "역삼동", "역삼동"),
  jibun = c("316", "736-1", "316", "700", "9999"),
  property_type = "rh")

test_that("multi-building parcels are replaced by the 총괄표제부", {
  skip_if_not_installed("BRHub.molit", "0.2.0")
  calls <- new.env(); calls$types <- character(0)
  testthat::local_mocked_bindings(brhub_bind = .fake_brhub_bind(calls),
                                  .package = "BRHub.molit")
  out <- rtdown_add_bldrgst(.rh_deals(), service_key = "K", verbose = FALSE)
  # 거래 한 건 = 한 행, 원래 순서 유지
  expect_equal(out$deal, 1:5)
  expect_equal(calls$types, c("title", "recap_title"))
  # 316: 표제부 3건 → 총괄표제부 1건
  expect_equal(out$regstr_kind_cd_nm[c(1, 3)], rep("총괄표제부", 2))
  expect_equal(out$bld_nm[1], "recap_title1")
  expect_equal(out$bldrgst_n_title[c(1, 3)], c(3L, 3L))
  expect_equal(out$main_bld_cnt[1], 3)
  # 736-1: 표제부 1건 그대로
  expect_equal(out$regstr_kind_cd_nm[2], "표제부")
  expect_equal(out$bldrgst_n_title[2], 1L)
  expect_true(is.na(out$main_bld_cnt[2]))
  # 700: 총괄표제부 없음 → 연면적 최대 표제부 1건 + 안내
  expect_equal(out$regstr_kind_cd_nm[4], "표제부")
  expect_equal(out$tot_area[4], 30)
  expect_match(out$brhub_message[4], "총괄표제부 없음.*2건")
  expect_equal(out$brhub_status[4], "ok")
  # 9999: 대장 없음
  expect_equal(out$brhub_status[5], "no_data")
  expect_false(".rt_row" %in% names(out))
})

test_that("multi_recap = FALSE keeps one row per building", {
  skip_if_not_installed("BRHub.molit", "0.2.0")
  calls <- new.env(); calls$types <- character(0)
  testthat::local_mocked_bindings(brhub_bind = .fake_brhub_bind(calls),
                                  .package = "BRHub.molit")
  out <- rtdown_add_bldrgst(.rh_deals(), multi_recap = FALSE,
                            service_key = "K", verbose = FALSE)
  expect_equal(calls$types, "title")
  expect_equal(as.integer(table(out$deal)), c(3L, 1L, 3L, 2L, 1L))
})

test_that("apartments (총괄표제부) are not post-processed", {
  skip_if_not_installed("BRHub.molit", "0.2.0")
  calls <- new.env(); calls$types <- character(0)
  testthat::local_mocked_bindings(brhub_bind = .fake_brhub_bind(calls),
                                  .package = "BRHub.molit")
  d <- .rh_deals(); d$property_type <- "apt"
  out <- rtdown_add_bldrgst(d, service_key = "K", verbose = FALSE)
  expect_equal(calls$types, "recap_title")
  expect_equal(nrow(out), 5L)
  expect_true(all(is.na(out$bldrgst_n_title)))
})
