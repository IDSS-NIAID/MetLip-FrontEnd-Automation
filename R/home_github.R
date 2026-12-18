# GitHub activity panel for the Home tab: commits to the Colab-Dat-Viz
# repository, plotted as weekly activity. The weekly summary and the final
# plotly chart are the user's own script (the last plot in
# Github_commit_history.R), unchanged except for package-qualified function
# names and a function wrapper.

HOME_GITHUB_OWNER <- "IDSS-NIAID"
HOME_GITHUB_REPO <- "Colab-Dat-Viz"

# Commits are cached for an hour so that each new session does not call GitHub.
home_cache <- new.env(parent = emptyenv())

#' Fetch commits from GitHub
#'
#' Needs the gh package. Private repositories, and heavy use, need a GitHub
#' token (the `GITHUB_PAT` environment variable).
#' @noRd
home_fetch_commits <- function(owner = HOME_GITHUB_OWNER, repo = HOME_GITHUB_REPO,
                               since = Sys.Date() - 365) {
  res <- gh::gh(
    "/repos/{owner}/{repo}/commits",
    owner = owner,
    repo  = repo,
    since = format(as.POSIXct(since), "%Y-%m-%dT%H:%M:%SZ"),
    per_page = 100,
    .limit = Inf          # auto-paginate through all pages
  )

  commits <- lapply(res, function(x) {
    tibble::tibble(
      sha     = x$sha,
      author  = x$commit$author$name %||% NA_character_,
      login   = x$author$login %||% NA_character_,
      date    = as.POSIXct(x$commit$author$date, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      message = x$commit$message
    )
  })
  if (!length(commits)) {
    return(tibble::tibble(
      sha = character(), author = character(), login = character(),
      date = as.POSIXct(character(), tz = "UTC"), message = character()
    ))
  }
  dplyr::bind_rows(commits)
}

#' Can GitHub be reached right now? Gives up after a few seconds, so an
#' unreachable network never holds the app up for long.
#' @noRd
home_github_reachable <- function(timeout = 4) {
  response <- tryCatch(
    httr::GET("https://api.github.com", httr::timeout(timeout)),
    error = function(e) NULL
  )
  !is.null(response)
}

#' Commits for the past year
#'
#' Cached for an hour. When GitHub cannot be reached, the failure is remembered
#' for `retry_after` seconds so that new sessions fail at once instead of
#' waiting again.
#'
#' @param force Try GitHub again even if the cache is fresh or a recent attempt failed.
#' @noRd
home_github_commits <- function(force = FALSE, max_age = 3600, retry_after = 600, ...) {
  seconds_since <- function(time) as.numeric(difftime(Sys.time(), time, units = "secs"))

  cached <- home_cache$commits
  if (!force && !is.null(cached) && seconds_since(cached$time) < max_age) {
    return(cached$data)
  }

  failed_at <- home_cache$failed_at
  if (!force && !is.null(failed_at) && seconds_since(failed_at) < retry_after) {
    stop("GitHub could not be reached a few minutes ago, so it was not tried again. ",
         "Click \"Reload from GitHub\" to try now.", call. = FALSE)
  }

  if (!home_github_reachable()) {
    home_cache$failed_at <- Sys.time()
    stop("Cannot reach GitHub (api.github.com). Check the network or VPN connection.",
         call. = FALSE)
  }

  data <- tryCatch(
    home_fetch_commits(...),
    error = function(e) {
      home_cache$failed_at <- Sys.time()
      stop(e)
    }
  )
  home_cache$failed_at <- NULL
  home_cache$commits <- list(time = Sys.time(), data = data)
  data
}

#' Weekly commit summary with the tooltip text
#' @param commits A table with `login`, `author`, `date` and `message` columns.
#' @noRd
home_github_weekly <- function(commits) {
  commits |>
    dplyr::mutate(
      who  = dplyr::coalesce(login, author),
      week = lubridate::floor_date(as.Date(date), unit = "week", week_start = 1),
      first_line = stringr::word(message, 1, sep = "\n")
    ) |>
    dplyr::group_by(week) |>
    dplyr::summarise(
      commits      = dplyr::n(),
      contributors = dplyr::n_distinct(who),
      top_authors  = {
        tab <- sort(table(who), decreasing = TRUE)
        paste0(names(tab)[1:min(3, length(tab))], " (", tab[1:min(3, length(tab))], ")",
               collapse = "<br>")
      },
      latest_msg   = first_line[which.max(date)],
      .groups = "drop"
    ) |>
    tidyr::complete(
      week = seq(min(week), max(week), by = "week"),
      fill = list(commits = 0, contributors = 0, top_authors = "\u2014", latest_msg = "")
    ) |>
    dplyr::arrange(week) |>
    dplyr::mutate(
      delta = commits - dplyr::lag(commits),
      delta_txt = dplyr::case_when(
        is.na(delta) ~ "",
        delta > 0    ~ paste0("\u25b2 ", delta, " vs prior week"),
        delta < 0    ~ paste0("\u25bc ", abs(delta), " vs prior week"),
        TRUE         ~ "No change vs prior week"
      ),
      tooltip = paste0(
        "<b>Week of ", format(week, "%b %d, %Y"), "</b><br>",
        "<b>", commits, "</b> commits \u00b7 ", contributors, " contributor",
        ifelse(contributors == 1, "", "s"), "<br>",
        ifelse(delta_txt == "", "", paste0("<span style='color:#8c959f'>", delta_txt, "</span><br>")),
        "<br>", top_authors,
        ifelse(latest_msg == "", "",
               paste0("<br><br><i>", stringr::str_trunc(latest_msg, 60), "</i>"))
      )
    )
}

#' Commits over time (the weekly activity chart)
#'
#' @param commits Commits as returned by [home_github_commits()].
#' @return A plotly object, or `NULL` when there are no commits.
#' @noRd
home_github_plot <- function(commits,
                             owner = HOME_GITHUB_OWNER, repo = HOME_GITHUB_REPO) {
  if (!nrow(commits)) return(NULL)
  weekly <- home_github_weekly(commits)

  gh_green  <- "#1f883d"
  gh_text   <- "#1f2328"
  gh_muted  <- "#656d76"
  gh_border <- "#d0d7de"

  plot_title <- paste0(owner, "/", repo, " \u00b7 ",
                       format(min(weekly$week), "%b %d, %Y"), " \u2013 ",
                       format(max(weekly$week), "%b %d, %Y"))

  plotly::plot_ly(weekly, x = ~week, y = ~commits, type = "scatter", mode = "lines+markers",
          fill = "tozeroy", fillcolor = "rgba(31,136,61,0.15)",
          line = list(color = gh_green, width = 2),
          marker = list(color = gh_green, size = 6),
          text = ~tooltip, hoverinfo = "text") |>
    plotly::config(displayModeBar = FALSE) |>
    plotly::layout(
      title = list(text = plot_title, x = 0, xanchor = "left",
                   font = list(size = 14, color = gh_muted)),
      font = list(family = "'Segoe UI', Helvetica, Arial, sans-serif", color = gh_muted),
      xaxis = list(title = "", showgrid = FALSE, showline = TRUE, linecolor = gh_border,
                   tickformat = "%b", dtick = "M1"),
      yaxis = list(title = "", gridcolor = gh_border, zeroline = FALSE, rangemode = "tozero"),
      hoverlabel = list(bgcolor = "white", bordercolor = gh_border,
                        font = list(color = gh_text, size = 13), align = "left"),
      margin = list(l = 40, r = 20, t = 50, b = 40)
    )
}
