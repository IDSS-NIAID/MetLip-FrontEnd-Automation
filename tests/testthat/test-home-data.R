new_record <- r"({
  "RequestId": "amaralep-20251217-ML1",
  "InternalRequestId": 20214,
  "Status": "Approved",
  "StatusId": 3,
  "SubStatus": "Report to collaborator",
  "ApprovedDate": "2025-12-29T12:32:45.943",
  "Requester": "Eduardo Pinheiro Amaral",
  "RequesterOrgPath": "NIAID DIR LCIM",
  "ReqesterIC": "NIAID",
  "SubmittedSampleCount": 30,
  "MethodCounts": [
    {"Method": "LMs", "SampleCount": 30},
    {"Method": "TBL", "SampleCount": 30}
  ]
})"

old_record <- r"({
  "RequestId": "bradfieldcj-20231020-ML1",
  "InternalRequestId": 491,
  "Status": "Complete",
  "StatusId": 6,
  "SubStatus": "Billed",
  "ApprovedDate": "2023-10-23T10:20:59.22",
  "Requester": "Clinton Bradfield",
  "RequesterOrgPath": "NIAID DIR LISB SSS",
  "ReqesterIC": "NIAID",
  "SubmittedSampleCount": 315,
  "MethodCounts": [
    {"Method": "A+18K-1", "SampleCount": 1},
    {"Method": "A+18K-2", "SampleCount": 1},
    {"Method": "A+18K-3", "SampleCount": 1}
  ]
})"

both <- function() parse_tas_requests(paste0("[", new_record, ",", old_record, "]"))

test_that("fiscal year runs October to September", {
  expect_equal(tas_fiscal_year(as.Date("2025-09-30")), 2025L)
  expect_equal(tas_fiscal_year(as.Date("2025-10-01")), 2026L)
  expect_equal(tas_fiscal_year(as.Date("2025-12-29")), 2026L)
  expect_true(is.na(tas_fiscal_year(as.Date(NA))))
})

test_that("a newer request is parsed with method information", {
  parsed <- both()
  req <- parsed$requests[parsed$requests$request_id == "amaralep-20251217-ML1", ]

  expect_equal(nrow(req), 1L)
  expect_equal(req$ic, "NIAID")
  expect_equal(req$submitted_samples, 30)
  expect_equal(req$acquired_samples, 60)  # 30 samples x 2 methods
  expect_false(req$is_legacy)
  expect_false(req$is_billed)
  expect_equal(req$fiscal_year, 2026L)
  expect_equal(format(req$approved_day), "2025-12-29")
  expect_equal(sum(parsed$methods$request_id == "amaralep-20251217-ML1"), 2L)
})

test_that("a legacy request keeps its submitted total but has no acquired total", {
  req <- both()$requests
  req <- req[req$request_id == "bradfieldcj-20231020-ML1", ]

  expect_true(req$is_legacy)
  expect_true(req$is_billed)
  expect_equal(req$submitted_samples, 315)
  expect_true(is.na(req$acquired_samples))
  expect_equal(req$fiscal_year, 2024L)  # approved Oct 2023
})

test_that("the corrected IC spelling is accepted", {
  fixed <- sub("ReqesterIC", "RequesterIC", new_record, fixed = TRUE)
  expect_equal(parse_tas_requests(paste0("[", fixed, "]"))$requests$ic, "NIAID")
})

test_that("missing ApprovedDate and MethodCounts do not break parsing", {
  json <- r"([{"RequestId": "x-1", "Status": "Submitted", "ApprovedDate": null,
               "SubmittedSampleCount": 5}])"
  req <- parse_tas_requests(json)$requests

  expect_true(is.na(req$approved_date))
  expect_true(is.na(req$fiscal_year))
  expect_false(req$is_legacy)  # unknown date is not treated as legacy
  expect_equal(req$acquired_samples, 0)
  expect_equal(req$submitted_samples, 5)
})

test_that("an empty response gives empty tables", {
  parsed <- parse_tas_requests("[]")
  expect_equal(nrow(parsed$requests), 0L)
  expect_equal(nrow(parsed$methods), 0L)
})

test_that("request lookup ignores case and surrounding spaces", {
  requests <- both()$requests
  expect_equal(nrow(find_request(requests, "  BradfieldCJ-20231020-ML1 ")), 1L)
  expect_equal(nrow(find_request(requests, "nope")), 0L)
  expect_equal(nrow(find_request(requests, "")), 0L)
})

test_that("window totals count each request once and exclude legacy acquired", {
  requests <- both()$requests
  all_time <- summarise_window(requests, "2020-01-01", "2030-01-01")
  expect_equal(all_time$requests, 2L)
  expect_equal(all_time$submitted_samples, 345)
  expect_equal(all_time$acquired_samples, 60)
  expect_equal(all_time$legacy_requests, 1L)
  expect_equal(all_time$complete_requests, 1L)

  # Duplicated rows (e.g. a repeated fetch) must not double count.
  doubled <- rbind(requests, requests)
  expect_equal(summarise_window(doubled, "2020-01-01", "2030-01-01")$requests, 2L)

  fy26 <- summarise_window(requests, "2025-10-01", "2026-09-30")
  expect_equal(fy26$requests, 1L)
})

test_that("a request with many method entries is parsed correctly", {
  entries <- paste(sprintf('{"Method":"M%d","SampleCount":1}', 1:300), collapse = ",")
  json <- sprintf(
    '[{"RequestId":"big-1","Status":"Complete","SubStatus":"Billed","ApprovedDate":"2025-01-01T00:00:00","SubmittedSampleCount":300,"MethodCounts":[%s]},
      {"RequestId":"none-1","Status":"Submitted","SubmittedSampleCount":5}]',
    entries
  )
  parsed <- parse_tas_requests(json)

  expect_equal(nrow(parsed$requests), 2L)
  expect_equal(nrow(parsed$methods), 300L)
  expect_equal(parsed$requests$method_entries, c(300L, 0L))
  expect_equal(parsed$requests$method_total, c(300, 0))
  expect_equal(parsed$requests$acquired_samples, c(300, 0))
  expect_equal(unique(parsed$methods$request_id), "big-1")
})

test_that("a web page is refused as a TAS token", {
  expect_error(check_tas_token("<!DOCTYPE html><html></html>"), "web page")
  expect_error(check_tas_token("  <html>"), "web page")
  expect_error(check_tas_token(""), "web page")
  expect_silent(check_tas_token("eyJhbGciOiJIUzI1NiJ9.payload.signature"))
})

test_that("the TAS client supports a custom audience and the export URL", {
  default <- new_tas_client(api_key = "k", upn = "u@example.org")
  expect_equal(default$audience, "NiaidTasProduction")
  expect_match(default$export_url, "rtb.nih.gov/api/ExportPcsApiCaller", fixed = TRUE)

  dev <- new_tas_client(
    api_key = "k", upn = "u@example.org",
    base_url = "https://tas-future.niaid.nih.gov", audience = "NiaidTasFuture"
  )
  expect_equal(dev$audience, "NiaidTasFuture")
  expect_match(dev$export_url, "tas-future.niaid.nih.gov/api/ExportPcsApiCaller", fixed = TRUE)
})
