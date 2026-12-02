# 비대화형 모드 — 모든 인자 직접 전달.
# rtdown_*() 안쪽 깊은 곳의 httr2::req_perform 을 가로채야 하므로
# mockery::stub (1단계만 적용) 대신 local_mocked_bindings 를 쓴다.

.fake_resp <- function(body, status = 200L) {
  httr2::response(
    status_code = status,
    headers = list(`Content-Type` = "application/xml; charset=utf-8"),
    body = charToRaw(body)
  )
}

# 부동산 유형별로 적절한 단지/유형 필드를 포함한 가짜 응답 한 줄을 만든다.
.simple_body_for <- function(property, type) {
  name_field <- switch(
    property,
    apt  = c(aptNm = "테스트APT"),
    rh   = c(mhouseNm = "테스트빌라"),
    sh   = c(houseType = "단독"),
    offi = c(offiNm = "테스트오피스텔")
  )
  type_field <- if (type == "trade") {
    c(dealAmount = "150,000")
  } else {
    c(deposit = "30,000", monthlyRent = "0", contractType = "신규")
  }
  fields <- c(
    umdNm = "역삼동", jibun = "1",
    floor = "10", excluUseAr = "84.99",
    dealYear = "2025", dealMonth = "4", dealDay = "15",
    buildYear = "2010",
    name_field, type_field
  )
  inner <- paste0(
    mapply(function(k, v) sprintf("<%s>%s</%s>", k, v, k),
           names(fields), fields),
    collapse = ""
  )
  paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<response><header><resultCode>000</resultCode>",
    "<resultMsg>OK</resultMsg></header>",
    "<body><items><item>", inner, "</item></items>",
    "<numOfRows>1</numOfRows><pageNo>1</pageNo>",
    "<totalCount>1</totalCount></body></response>"
  )
}

test_that("rtdown_apt 비대화형 단일 시군구 단일 월", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    testthat::local_mocked_bindings(
      req_perform = function(req, ...) .fake_resp(.simple_body_for("apt", "trade")),
      .package = "httr2"
    )
    df <- rtdown_apt(
      type = "trade", sido_code = "11", sigungu = "강남구",
      ymd_from = "202504", ymd_to = "202504",
      verbose = FALSE, confirm = FALSE
    )
    expect_s3_class(df, "tbl_df")
    expect_equal(nrow(df), 1L)
    expect_equal(df$lawd_cd, "11680")
    expect_equal(df$sigungu_nm, "서울특별시 강남구")
    expect_equal(df$deal_ymd, "202504")
    expect_equal(df$property_type, "apt")
    expect_equal(df$apt_nm, "테스트APT")
    expect_equal(df$deal_amount_won, 150000 * 10000)
  })
})

test_that("rtdown_RH 비대화형 — 연립다세대 매매", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    testthat::local_mocked_bindings(
      req_perform = function(req, ...) .fake_resp(.simple_body_for("rh", "trade")),
      .package = "httr2"
    )
    df <- rtdown_RH(
      type = "trade", sido_code = "11", sigungu = "강남구",
      ymd_from = "202504", ymd_to = "202504",
      verbose = FALSE, confirm = FALSE
    )
    expect_equal(nrow(df), 1L)
    expect_equal(df$property_type, "rh")
    expect_equal(df$mhouse_nm, "테스트빌라")
    expect_equal(df$apt_nm, "")
  })
})

test_that("rtdown_SH 비대화형 — 단독", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    testthat::local_mocked_bindings(
      req_perform = function(req, ...) .fake_resp(.simple_body_for("sh", "trade")),
      .package = "httr2"
    )
    df <- rtdown_SH(
      type = "trade", sido_code = "11", sigungu = "강남구",
      ymd_from = "202504", ymd_to = "202504",
      verbose = FALSE, confirm = FALSE
    )
    expect_equal(nrow(df), 1L)
    expect_equal(df$property_type, "sh")
    expect_equal(df$house_type, "단독")
  })
})

test_that("rtdown_O 비대화형 — 오피스텔 전월세", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    testthat::local_mocked_bindings(
      req_perform = function(req, ...) .fake_resp(.simple_body_for("offi", "rent")),
      .package = "httr2"
    )
    df <- rtdown_O(
      type = "rent", lawd_cd = "11680",
      ymd_from = "202504", ymd_to = "202504",
      verbose = FALSE, confirm = FALSE
    )
    expect_equal(nrow(df), 1L)
    expect_equal(df$property_type, "offi")
    expect_equal(df$data_type, "rent")
    expect_equal(df$offi_nm, "테스트오피스텔")
    expect_equal(df$deposit_won, 30000 * 10000)
  })
})

test_that("rtdown_apt 비대화형 시도 전체 + 다중 월 (서울 25 자치구 × 3 개월)", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    testthat::local_mocked_bindings(
      req_perform = function(req, ...) .fake_resp(.simple_body_for("apt", "trade")),
      .package = "httr2"
    )
    df <- rtdown_apt(
      type = "trade", sido_code = "11", sigungu = "all",
      ymd_from = "202501", ymd_to = "202503",
      verbose = FALSE, confirm = FALSE
    )
    expect_equal(nrow(df), 75L)
    expect_setequal(unique(df$deal_ymd), c("202501", "202502", "202503"))
    expect_equal(length(unique(df$lawd_cd)), 25L)
    expect_true(all(df$property_type == "apt"))
  })
})

test_that("rtdown_apt 잘못된 시도 코드 → stop()", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    expect_error(
      rtdown_apt(
        type = "trade", sido_code = "99", sigungu = "all",
        ymd_from = "202504", ymd_to = "202504",
        verbose = FALSE, confirm = FALSE
      ),
      regexp = "알 수 없는 시"
    )
  })
})

test_that("rtdown_apt 매치되는 시군구 없음 → stop()", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    expect_error(
      rtdown_apt(
        type = "trade", sido_code = "11", sigungu = "존재하지않는동",
        ymd_from = "202504", ymd_to = "202504",
        verbose = FALSE, confirm = FALSE
      ),
      regexp = "일치하는 시군구"
    )
  })
})

test_that("비대화형인데 인자 누락 → stop()", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    expect_error(
      rtdown_apt(
        sido_code = "11", sigungu = "강남구",
        ymd_from = "202504", ymd_to = "202504",
        verbose = FALSE, confirm = FALSE
      ),
      regexp = "비대화형"
    )
  })
})

test_that("같은 오류가 연속되면 남은 호출을 중단한다", {
  n_calls <- 0L
  err_body <- paste0(
    '<?xml version="1.0"?><OpenAPI_ServiceResponse><cmmMsgHeader>',
    "<errMsg>HTTP_ERROR</errMsg><returnAuthMsg>x</returnAuthMsg>",
    "<returnReasonCode>04</returnReasonCode>",
    "</cmmMsgHeader></OpenAPI_ServiceResponse>"
  )
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    testthat::local_mocked_bindings(
      req_perform = function(req, ...) {
        n_calls <<- n_calls + 1L
        .fake_resp(err_body)
      },
      .package = "httr2"
    )
    expect_warning(
      df <- rtdown_apt(
        type = "trade", sido_code = "11", sigungu = "all",
        ymd_from = "202501", ymd_to = "202503",
        verbose = FALSE, confirm = FALSE, max_consecutive_fail = 3L,
        retries = 0L
      ),
      regexp = "3회 연속"
    )
    expect_equal(n_calls, 3L)
    expect_true(attr(df, "aborted"))
    expect_equal(length(attr(df, "failed")), 3L)

    n_calls <- 0L
    df2 <- rtdown_apt(
      type = "trade", lawd_cd = "11680",
      ymd_from = "202501", ymd_to = "202504",
      verbose = FALSE, confirm = FALSE, max_consecutive_fail = 0,
      retries = 0L
    )
    expect_equal(n_calls, 4L)
    expect_false(attr(df2, "aborted"))
  })
})

test_that("lawd_cd of a city that has 구 gives a helpful error", {
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    expect_error(
      rtdown_apt(type = "trade", lawd_cd = "41110",
                 ymd_from = "202504", ymd_to = "202504",
                 verbose = FALSE, confirm = FALSE),
      "구가 있는 시.*장안구\\(41111\\)")
  })
})

test_that("rtdown_retry_failed re-fetches only the failed months", {
  fail_month <- "202502"
  testthat::local_mocked_bindings(.sleep = function(secs) NULL)
  seen <- character(0)
  withr::with_envvar(c(RTDOWN_MOLIT_KEY = "TESTKEY"), {
    testthat::local_mocked_bindings(
      req_perform = function(req, ...) {
        ym <- sub(".*DEAL_YMD=([0-9]{6}).*", "\\1", req$url)
        seen <<- c(seen, ym)
        if (identical(ym, fail_month)) stop("Could not resolve host")
        .fake_resp(.simple_body_for("sh", "trade"))
      },
      .package = "httr2"
    )
    df <- rtdown_SH(type = "trade", lawd_cd = "41830",
                    ymd_from = "202501", ymd_to = "202503",
                    verbose = FALSE, confirm = FALSE, retries = 0L)
    expect_equal(nrow(df), 2L)
    f <- attr(df, "failed")
    expect_equal(length(f), 1L)
    expect_equal(f[[1]]$deal_ymd, "202502")
    expect_equal(f[[1]]$type, "trade")
    expect_match(f[[1]]$error, "네트워크 오류")

    # 네트워크가 돌아온 뒤 실패분만 다시
    fail_month <- "none"
    seen <- character(0)
    df2 <- rtdown_retry_failed(df, verbose = FALSE)
    expect_equal(seen, "202502")
    expect_equal(nrow(df2), 3L)
    expect_setequal(df2$deal_ymd, c("202501", "202502", "202503"))
    expect_equal(length(attr(df2, "failed")), 0L)
    expect_identical(rtdown_retry_failed(df2, verbose = FALSE), df2)
  })
})
