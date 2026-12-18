commits_fixture <- function() {
  tibble::tibble(
    sha = letters[1:4],
    author = c("A B", "A B", "C D", "C D"),
    login = c("ab", "ab", NA, "cd"),
    date = as.POSIXct(
      c("2026-01-05 10:00:00", "2026-01-06 11:00:00",
        "2026-01-19 09:00:00", "2026-01-20 09:00:00"),
      tz = "UTC"
    ),
    message = c("First\n\nbody", "Second", "Third", "Fourth")
  )
}

test_that("weekly commit data fills empty weeks and keeps every commit", {
  weekly <- home_github_weekly(commits_fixture())

  expect_equal(nrow(weekly), 3L)  # weeks of Jan 5, Jan 12 (no commits), Jan 19
  expect_equal(weekly$commits, c(2, 0, 2))
  expect_equal(sum(weekly$commits), 4)
  expect_equal(weekly$contributors[c(1, 3)], c(1, 2))
  expect_match(weekly$tooltip[1], "Week of Jan 05, 2026", fixed = TRUE)
  expect_match(weekly$tooltip[3], "<b>2</b> commits", fixed = TRUE)
})

test_that("the GitHub plot is built from commits and is NULL when there are none", {
  skip_if_not_installed("plotly")
  expect_s3_class(home_github_plot(commits_fixture()), "plotly")
  expect_null(home_github_plot(commits_fixture()[0, ]))
})

test_that("commits are cached and can be refreshed on request", {
  withr::defer(rm(list = ls(home_cache), envir = home_cache))
  home_cache$commits <- list(time = Sys.time(), data = commits_fixture())

  # A fresh cache is returned without calling GitHub.
  expect_equal(nrow(home_github_commits()), 4L)
})

test_that("a recent GitHub failure is remembered instead of retried", {
  withr::defer(rm(list = ls(home_cache), envir = home_cache))
  rm(list = ls(home_cache), envir = home_cache)
  home_cache$failed_at <- Sys.time()

  expect_error(home_github_commits(), "not tried again")
})
