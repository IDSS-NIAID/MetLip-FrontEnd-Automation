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

test_that("new commits are added to saved ones without duplicates, newest first", {
  saved <- commits_fixture()
  newer <- tibble::tibble(
    sha = c("d", "e"),  # "d" is already saved
    author = "E F", login = "ef",
    date = as.POSIXct(c("2026-01-21 09:00:00", "2026-01-22 09:00:00"), tz = "UTC"),
    message = c("Fourth again", "Fifth")
  )
  testthat::local_mocked_bindings(home_fetch_commits = function(...) newer)

  merged <- home_update_commits(saved, keep_since = as.POSIXct("2000-01-01", tz = "UTC"))
  expect_equal(sort(merged$sha), c("a", "b", "c", "d", "e"))
  expect_equal(merged$sha[1], "e")
  expect_false(anyDuplicated(merged$sha) > 0)

  # Commits older than the keep window are dropped.
  recent <- home_update_commits(saved, keep_since = as.POSIXct("2026-01-19", tz = "UTC"))
  expect_equal(sort(recent$sha), c("c", "d", "e"))
})

test_that("the first load downloads everything, and later loads only what is new", {
  calls <- list()
  testthat::local_mocked_bindings(home_fetch_commits = function(...) {
    calls[[length(calls) + 1]] <<- list(...)
    commits_fixture()
  })
  keep <- as.POSIXct("2000-01-01", tz = "UTC")

  home_update_commits(NULL, keep_since = keep)
  expect_length(calls[[1]], 0L)

  home_update_commits(commits_fixture(), keep_since = keep)
  expect_equal(calls[[2]]$since, max(commits_fixture()$date))
})

test_that("saved commits round-trip through the disk cache and bad files are ignored", {
  file <- withr::local_tempfile(fileext = ".rds")
  testthat::local_mocked_bindings(home_github_cache_file = function() file)

  expect_null(home_read_commit_cache())
  home_write_commit_cache(commits_fixture())
  expect_equal(home_read_commit_cache(), commits_fixture())

  writeLines("not an rds file", file)
  expect_null(home_read_commit_cache())
})
