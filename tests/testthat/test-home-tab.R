test_that("sample data covers the situations the Home tab must handle", {
  r <- home_sample_requests()$requests

  expect_gt(nrow(r), 100)
  expect_false(anyDuplicated(r$request_id) > 0)
  expect_true(any(r$is_legacy))
  expect_true(any(r$is_billed))
  expect_true(any(r$status == "Cancelled"))
  expect_true(any(r$status == "In Progress"))
  expect_true(any(r$sub_status %in% "Ready to Bill"))
  expect_true(any(is.na(r$approved_day)))
  expect_true(tas_fiscal_year(Sys.Date()) %in% r$fiscal_year)
  expect_true(all(is.na(r$acquired_samples[r$is_legacy])))
  expect_true(all(r$submitted_samples > 0))
})

test_that("fiscal-year windows run October 1 to September 30", {
  w <- home_fy_window(2026)
  expect_equal(w$from, as.Date("2025-10-01"))
  expect_equal(w$to, as.Date("2026-09-30"))
  expect_equal(home_fy_window("2026")$from, as.Date("2025-10-01"))
})

test_that("fiscal-year choices list newest first after All years", {
  r <- home_sample_requests()$requests
  choices <- home_fy_choices(r)

  expect_equal(unname(choices[1]), "all")
  years <- as.integer(unname(choices[-1]))
  expect_equal(years, sort(years, decreasing = TRUE))
  expect_match(names(choices)[2], "^FY \\d{4} \\(Oct \\d{4} .+ Sep \\d{4}\\)$")
})

test_that("fiscal-year totals add up to the all-time total (no double counting)", {
  r <- home_sample_requests()$requests
  years <- unique(r$fiscal_year[!is.na(r$fiscal_year)])

  per_year <- vapply(years, function(y) {
    w <- home_fy_window(y)
    summarise_window(r, w$from, w$to)$requests
  }, numeric(1))
  all_time <- summarise_window(r, "1900-01-01", "2999-12-31")

  expect_equal(sum(per_year), all_time$requests)
  expect_equal(all_time$requests, sum(!is.na(r$approved_day)))
  expect_equal(all_time$complete_requests,
               sum(r$status %in% "Complete" & !is.na(r$approved_day)))
})

test_that("the status plot shows active requests, with Approved split by SubStatus", {
  skip_if_not_installed("plotly")
  r <- home_sample_requests()$requests

  built <- function(p) plotly::plotly_build(p)$x$data
  total_plotted <- function(p) {
    sum(vapply(built(p), function(trace) sum(trace$y), numeric(1)))
  }
  stages <- function(p) unique(unlist(lapply(built(p), function(trace) as.character(trace$x))))

  active <- sum(!(r$status %in% c("Complete", "Cancelled")))
  p <- home_status_plot(r)
  expect_s3_class(p, "plotly")
  expect_equal(total_plotted(p), active)
  expect_equal(total_plotted(home_status_plot(r, exclude = character())), nrow(r))

  expect_false("Approved" %in% stages(p))
  expect_true("Pending Estimate Acceptance" %in% stages(p))
  expect_true("In Progress" %in% stages(p))
  approved_subs <- unique(r$sub_status[r$status == "Approved"])
  expect_true(all(approved_subs %in% stages(p)))
  expect_false(any(c("Complete", "Cancelled") %in% stages(p)))
})

test_that("Approved sub-statuses follow workflow order", {
  skip_if_not_installed("plotly")
  r <- home_sample_requests()$requests
  p <- home_status_plot(r)
  order <- plotly::plotly_build(p)$x$layout$xaxis$categoryarray
  approved <- order[order %in% r$sub_status[r$status == "Approved"]]
  expected <- home_substatus_order[home_substatus_order %in% approved]
  expect_equal(approved[approved %in% home_substatus_order], expected)
})

test_that("the status plot returns NULL when there is nothing to show", {
  skip_if_not_installed("plotly")
  r <- home_sample_requests()$requests
  expect_null(home_status_plot(r[0, ]))
  expect_null(home_status_plot(r[r$status %in% c("Complete", "Cancelled"), ]))
})

test_that("the complete plot counts Complete requests by SubStatus", {
  skip_if_not_installed("plotly")
  r <- home_sample_requests()$requests

  p <- home_complete_plot(r)
  expect_s3_class(p, "plotly")
  built <- plotly::plotly_build(p)$x$data[[1]]
  expect_equal(sum(built$values), sum(r$status %in% "Complete"))
  expect_true(all(c("Billed", "Ready to Bill") %in% built$labels))
})

test_that("the complete plot returns NULL without Complete requests", {
  skip_if_not_installed("plotly")
  r <- home_sample_requests()$requests
  expect_null(home_complete_plot(r[!(r$status %in% "Complete"), ]))
})

test_that("blank SubStatus values are grouped as Unspecified", {
  skip_if_not_installed("plotly")
  r <- home_sample_requests()$requests
  r$sub_status[r$status %in% "Complete"][1] <- ""
  built <- plotly::plotly_build(home_complete_plot(r))$x$data[[1]]
  expect_true("Unspecified" %in% built$labels)
  expect_false("" %in% built$labels)
})

test_that("the IC plot totals each measure and combines the smaller ICs", {
  skip_if_not_installed("plotly")
  r <- requests_in_window(home_sample_requests()$requests, "1900-01-01", "2999-12-31")

  plotted <- function(p) plotly::plotly_build(p)$x$data[[1]]
  expect_equal(sum(plotted(home_ic_plot(r, "requests"))$x), nrow(r))
  expect_equal(sum(plotted(home_ic_plot(r, "submitted_samples"))$x),
               sum(r$submitted_samples))
  expect_equal(sum(plotted(home_ic_plot(r, "acquired_samples"))$x),
               sum(r$acquired_samples, na.rm = TRUE))

  few <- plotted(home_ic_plot(r, "requests", top_n = 2))
  expect_equal(length(few$y), 3L)
  expect_equal(sum(few$x), nrow(r))
  expect_null(home_ic_plot(r[0, ]))
})

test_that("the requester table adds up to the IC's requests, most first", {
  r <- requests_in_window(home_sample_requests()$requests, "1900-01-01", "2999-12-31")
  tbl <- home_requester_table(r, "NIAID")

  expect_equal(names(tbl), c("Requester", "Requests", "Submitted samples", "Acquired samples"))
  expect_equal(sum(tbl$Requests), sum(r$ic == "NIAID", na.rm = TRUE))
  expect_equal(sum(tbl[["Submitted samples"]]),
               sum(r$submitted_samples[r$ic %in% "NIAID"]))
  expect_equal(tbl$Requests, sort(tbl$Requests, decreasing = TRUE))
  expect_equal(nrow(home_requester_table(r, "no-such-ic")), 0L)
})

test_that("the Home data source defaults to live data and can be set to sample", {
  withr::local_envvar(TAS_HOME_DATA = NA)
  expect_equal(home_data_source(), "live")
  withr::local_envvar(TAS_HOME_DATA = "SAMPLE")
  expect_equal(home_data_source(), "sample")
  withr::local_envvar(TAS_HOME_DATA = "anything-else")
  expect_equal(home_data_source(), "live")
})
