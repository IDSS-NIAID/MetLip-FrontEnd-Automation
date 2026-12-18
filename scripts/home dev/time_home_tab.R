# Time each step of the Home tab against the TAS server set in your .Renviron
# (development script, not part of the package). Run from the repository root:
#
#   readRenviron("<path to your .Renviron>")   # once per R session
#   source("scripts/home dev/time_home_tab.R")
#
# It makes read-only calls (one token request, a few ExportPcsApiCaller calls,
# and one GitHub request). It prints times and counts only: no request data,
# names or credentials.

devtools::load_all(".")

client <- home_tas_client()
cat("Server:", sub("/api/ExportPcsApiCaller$", "", client$export_url), "\n")
stopifnot(
  "TAS_PCS_API_KEY and TAS_PCS_UPN must be set. Run readRenviron(...) first." =
    nzchar(client$api_key) && nzchar(client$upn)
)

timings <- list()

# Run an expression, record the seconds it took under `label`, and return its
# value. A failing step is reported and recorded as NA, and the script goes on.
timed <- function(label, expr) {
  failed <- FALSE
  started <- proc.time()[["elapsed"]]
  value <- tryCatch(expr, error = function(e) {
    message("  ", label, " failed: ", conditionMessage(e))
    failed <<- TRUE
    NULL
  })
  elapsed <- round(proc.time()[["elapsed"]] - started, 2)
  timings[[label]] <<- if (failed) NA_real_ else elapsed
  invisible(value)
}

# ---- Loading data from TAS (what every user waits for when Home opens) -------
token    <- timed("TAS 1. Get API token", get_tas_token(client))
response <- timed("TAS 2. Call ExportPcsApiCaller", tas_export_pcs_api_caller(client))
if (is.null(response)) stop("The TAS call failed, so the later steps cannot run.", call. = FALSE)
text     <- timed("TAS 3. Read the response text", httr::content(response, "text", encoding = "UTF-8"))
parsed   <- timed("TAS 4. Parse the requests", parse_tas_requests(text))
if (is.null(parsed)) stop("The response could not be parsed.", call. = FALSE)

requests <- parsed$requests
cat(sprintf("Response: %s requests, %s KB\n",
            format(nrow(requests), big.mark = ","),
            format(round(length(response$content) / 1024), big.mark = ",")))

# A refresh when the token is already cached: one call plus parsing.
for (run in 1:3) {
  timed(sprintf("TAS 5. Refresh (token cached), run %d", run), fetch_tas_requests(client))
}

# ---- Summaries and tables ----------------------------------------------------
# Use the fiscal year with the most requests, so every chart has data.
fy <- as.integer(names(which.max(table(requests$fiscal_year))))
cat("Timing the summaries and charts with fiscal year", fy, "\n")
w <- home_fy_window(fy)
timed("Summary cards, one fiscal year", summarise_window(requests, w$from, w$to))
timed("Summary cards, all years", summarise_window(requests, "1900-01-01", "2999-12-31"))
window_requests <- requests_in_window(requests, w$from, w$to)
top_ic <- names(sort(table(window_requests$ic), decreasing = TRUE))[1]
timed("Requester table for the top Institute or Center", home_requester_table(window_requests, top_ic))

# ---- Charts: building the plot, then preparing it for the browser ------------
figures <- list()
make_figure <- function(label, key, expr) {
  figures[[key]] <<- timed(paste(label, "- create"), expr)
  if (!is.null(figures[[key]])) {
    timed(paste(label, "- build for browser"), plotly::plotly_build(figures[[key]]))
  }
}
make_figure("Active requests chart", "status", home_status_plot(requests))
make_figure("Complete requests chart", "complete", home_complete_plot(window_requests))
make_figure("Institute or Center chart", "ic", home_ic_plot(window_requests))

# ---- Page pieces ----------------------------------------------------------------
timed("Palette list", home_palette_choices())
timed("Build the Home page layout", home_ui("home"))

# ---- Downloads ----------------------------------------------------------------
if (home_export_available()) {
  for (key in names(figures)) {
    if (!is.null(figures[[key]])) {
      timed(sprintf("Download file: %s", home_plot_labels[[key]]),
            home_save_plot(figures[[key]], tempfile(fileext = ".html"), home_plot_labels[[key]]))
    }
  }
} else {
  cat("Skipping the download timings: pandoc is not available.\n")
}

# ---- GitHub ---------------------------------------------------------------------
reachable <- timed("GitHub 1. Reachability check", home_github_reachable())
if (isTRUE(reachable)) {
  commits <- timed("GitHub 2. Fetch a year of commits", home_github_commits(force = TRUE))
  if (!is.null(commits)) {
    cat(sprintf("GitHub: %s commits\n", format(nrow(commits), big.mark = ",")))
    github_plot <- timed("GitHub 3. Create the chart", home_github_plot(commits))
    if (!is.null(github_plot)) timed("GitHub 4. Build the chart for the browser", plotly::plotly_build(github_plot))
  }
} else {
  cat("GitHub could not be reached, so its commit timings are skipped.\n")
}

# ---- Results --------------------------------------------------------------------
results <- data.frame(Step = names(timings), Seconds = unlist(timings), row.names = NULL)
cat("\nTimings (seconds; NA means the step failed):\n")
print(results, right = FALSE)

tas_load <- sum(results$Seconds[grepl("^TAS [1-4]\\.", results$Step)], na.rm = TRUE)
cat(sprintf("\nOpening Home waits for the TAS steps 1-4: about %.1f seconds.\n", tas_load))
cat("Browser drawing time is not included in these numbers.\n")
