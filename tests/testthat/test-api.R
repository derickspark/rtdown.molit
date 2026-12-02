.fake_xml_body <- function(items, total = length(items)) {
  item_xml <- vapply(items, function(it) {
    inner <- paste0(
      mapply(
        function(k, v) sprintf("<%s>%s</%s>", k, v, k),
        names(it), it
      ),
      collapse = ""
    )
    sprintf("<item>%s</item>", inner)
  }, character(1L))
  sprintf(
    paste0(
      '<?xml version="1.0" encoding="UTF-8"?>',
      "<response><header><resultCode>000</resultCode>",
      "<resultMsg>OK</resultMsg></header>",
      "<body><items>%s</items>",
      "<numOfRows>%d</numOfRows><pageNo>1</pageNo>",
      "<totalCount>%d</totalCount></body></response>"
    ),
    paste(item_xml, collapse = ""),
    length(items), total
  )
}

.fake_xml_resp <- function(body, status = 200L) {
  httr2::response(
    status_code = status,
    headers = list(`Content-Type` = "application/xml; charset=utf-8"),
    body = charToRaw(body)
  )
}

test_that(".resolve_url 4 properties × 2 types", {
  expect_match(.resolve_url("apt", "trade"),  "RTMSDataSvcAptTrade")
  expect_match(.resolve_url("apt", "rent"),   "RTMSDataSvcAptRent")
  expect_match(.resolve_url("rh",  "trade"),
               "RTMSDataSvcRHTrade2/getRTMSDataSvcRHTrade2$")
  expect_match(.resolve_url("rh",  "rent"),   "RTMSDataSvcRHRent")
  expect_match(.resolve_url("sh",  "trade"),  "RTMSDataSvcSHTrade")
  expect_match(.resolve_url("sh",  "rent"),   "RTMSDataSvcSHRent")
  expect_match(.resolve_url("offi","trade"),  "RTMSDataSvcOffiTrade")
  expect_match(.resolve_url("offi","rent"),   "RTMSDataSvcOffiRent")
  expect_error(.resolve_url("xx", "trade"))
  expect_error(.resolve_url("apt", "buy"))
})

test_that(".fetch_property validates LAWD_CD / DEAL_YMD format", {
  expect_error(.fetch_property("apt", "trade", "1234", "202504",
                               service_key = "k"))
  expect_error(.fetch_property("apt", "trade", "11680", "20250",
                               service_key = "k"),
               regexp = "DEAL_YMD")
})

test_that(".fetch_property apt trade parses items into a tibble", {
  body <- .fake_xml_body(list(
    list(umdNm = "역삼동", jibun = "1", aptNm = "역삼아파트",
         floor = "10", excluUseAr = "84.99",
         dealYear = "2025", dealMonth = "4", dealDay = "15",
         buildYear = "2010", dealAmount = "150,000")
  ))
  testthat::local_mocked_bindings(
    .package = "httr2",
    req_perform = function(req, ...) .fake_xml_resp(body))
  df <- .fetch_property("apt", "trade", "11680", "202504",
                        service_key = "K", sigungu_nm = "강남구")
  expect_equal(nrow(df), 1L)
  expect_equal(df$apt_nm, "역삼아파트")
  expect_equal(df$deal_amount_manwon, 150000)
  expect_equal(df$lawd_cd, "11680")
  expect_equal(df$sigungu_nm, "강남구")
  expect_equal(df$property_type, "apt")
  expect_equal(df$data_type, "trade")
})

test_that(".fetch_property rh trade — mhouseNm 캡처", {
  body <- .fake_xml_body(list(
    list(umdNm = "성수동", mhouseNm = "성수빌라", houseType = "다세대",
         excluUseAr = "60.0",
         dealYear = "2025", dealMonth = "4", dealDay = "10",
         buildYear = "1995", dealAmount = "45,000")
  ))
  testthat::local_mocked_bindings(
    .package = "httr2",
    req_perform = function(req, ...) .fake_xml_resp(body))
  df <- .fetch_property("rh", "trade", "11200", "202504",
                        service_key = "K")
  expect_equal(df$property_type, "rh")
  expect_equal(df$mhouse_nm, "성수빌라")
  expect_equal(df$apt_nm, "")
})

test_that(".fetch_property offi rent — offiNm + deposit", {
  body <- .fake_xml_body(list(
    list(umdNm = "삼성동", offiNm = "삼성타워", floor = "12",
         excluUseAr = "33.5",
         dealYear = "2025", dealMonth = "4", dealDay = "5",
         buildYear = "2018",
         deposit = "10,000", monthlyRent = "85",
         contractType = "신규")
  ))
  testthat::local_mocked_bindings(
    .package = "httr2",
    req_perform = function(req, ...) .fake_xml_resp(body))
  df <- .fetch_property("offi", "rent", "11680", "202504",
                        service_key = "K")
  expect_equal(df$property_type, "offi")
  expect_equal(df$data_type, "rent")
  expect_equal(df$offi_nm, "삼성타워")
  expect_equal(df$deposit_won, 10000 * 10000)
})

test_that("OpenAPI_ServiceResponse 인증오류 → stop()", {
  err_body <- paste0(
    '<?xml version="1.0"?>',
    "<OpenAPI_ServiceResponse><cmmMsgHeader>",
    "<errMsg>SERVICE ERROR</errMsg>",
    "<returnAuthMsg>SERVICE_KEY_IS_NOT_REGISTERED_ERROR</returnAuthMsg>",
    "<returnReasonCode>30</returnReasonCode>",
    "</cmmMsgHeader></OpenAPI_ServiceResponse>"
  )
  testthat::local_mocked_bindings(
    .package = "httr2",
    req_perform = function(req, ...) .fake_xml_resp(err_body))
  expect_error(
    .fetch_property("apt", "trade", "11680", "202504",
                    service_key = "K"),
    regexp = "코드=30"
  )
})

test_that("HTTP 5xx → stop()", {
  testthat::local_mocked_bindings(.sleep = function(secs) NULL)
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) .fake_xml_resp("", status = 503L),
    .package = "httr2")
  expect_error(.fetch_property("apt", "trade", "11680", "202504",
                               service_key = "K"),
               regexp = "HTTP 503")
})

test_that("HTTP 403 + 인증오류 본문 → 원인 코드와 안내가 보인다", {
  err_body <- paste0(
    '<?xml version="1.0"?>',
    "<OpenAPI_ServiceResponse><cmmMsgHeader>",
    "<errMsg>SERVICE_KEY_IS_NOT_REGISTERED_ERROR</errMsg>",
    "<returnAuthMsg>x</returnAuthMsg>",
    "<returnReasonCode>30</returnReasonCode>",
    "</cmmMsgHeader></OpenAPI_ServiceResponse>"
  )
  testthat::local_mocked_bindings(
    .package = "httr2",
    req_perform = function(req, ...) .fake_xml_resp(err_body, status = 403L))
  expect_error(
    .fetch_property("rh", "trade", "11680", "202504", service_key = "K"),
    regexp = "HTTP 403, 코드=30.*RTMSDataSvcRHTrade2"
  )
})

test_that("network failure is retried, then succeeds", {
  waits <- numeric(0)
  testthat::local_mocked_bindings(.sleep = function(secs) {
    waits <<- c(waits, secs)
  })
  calls <- 0L
  body <- .fake_xml_body(list(list(umdNm = "역삼동", jibun = "1",
                                   dealAmount = "1,000")))
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      if (calls <= 2L) {
        stop("Could not resolve hostname [apis.data.go.kr]")
      }
      .fake_xml_resp(body)
    },
    .package = "httr2")
  df <- .fetch_property("sh", "trade", "41830", "202504", service_key = "K")
  expect_equal(nrow(df), 1L)
  expect_equal(calls, 3L)
  expect_equal(waits, c(2, 5))
})

test_that("network failure that persists reports a clear message", {
  testthat::local_mocked_bindings(.sleep = function(secs) NULL)
  calls <- 0L
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      stop("Could not resolve host: apis.data.go.kr")
    },
    .package = "httr2")
  expect_error(
    .fetch_property("sh", "trade", "41830", "202504", service_key = "K"),
    "네트워크 오류.*Could not resolve host.*2회 재시도")
  expect_equal(calls, 3L)
  calls <- 0L
  expect_error(
    .fetch_property("sh", "trade", "41830", "202504", service_key = "K",
                    retries = 0L),
    "네트워크 오류")
  expect_equal(calls, 1L)
})

test_that("non-XML 403 is retried and shows what the server said", {
  testthat::local_mocked_bindings(.sleep = function(secs) NULL)
  calls <- 0L
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      .fake_xml_resp("<html><body><h1>Forbidden</h1> blocked", status = 403L)
    },
    .package = "httr2")
  expect_error(
    .fetch_property("rh", "trade", "11680", "202504", service_key = "K"),
    "MOLIT HTTP 403 \\[Forbidden blocked\\].*XML 이 아닌")
  expect_equal(calls, 3L)
})

test_that("auth errors are not retried; server error code 04 is", {
  testthat::local_mocked_bindings(.sleep = function(secs) NULL)
  mk <- function(code) paste0(
    '<?xml version="1.0"?><OpenAPI_ServiceResponse><cmmMsgHeader>',
    "<errMsg>E</errMsg><returnAuthMsg>x</returnAuthMsg>",
    sprintf("<returnReasonCode>%s</returnReasonCode>", code),
    "</cmmMsgHeader></OpenAPI_ServiceResponse>")
  calls <- 0L
  code <- "30"
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      .fake_xml_resp(mk(code), status = if (code == "30") 403L else 200L)
    },
    .package = "httr2")
  expect_error(.fetch_property("rh", "trade", "11680", "202504",
                               service_key = "K"), "코드=30")
  expect_equal(calls, 1L)
  calls <- 0L
  code <- "04"
  expect_error(.fetch_property("rh", "trade", "11680", "202504",
                               service_key = "K"), "코드=04.*재시도")
  expect_equal(calls, 3L)
})
