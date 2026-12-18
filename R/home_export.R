# Export helpers for the Home tab: file names, and saving a plot as a
# standalone interactive HTML file.

home_plot_labels <- c(
  status   = "Active requests by stage",
  complete = "Complete requests",
  ic       = "Requests by Institute or Center",
  github   = "Repository activity"
)

home_export_slugs <- c(
  status   = "active_requests_by_stage",
  complete = "complete_requests",
  ic       = "requests_by_institute_or_center",
  github   = "repository_activity"
)

# Plots whose content depends on the selected fiscal year.
home_period_dependent <- c("complete", "ic")

#' Period text used in file names: `FY2026` or `all_years`
#' @noRd
home_period_label <- function(fiscal_year) {
  fiscal_year <- fiscal_year %||% ""
  if (!nzchar(fiscal_year) || identical(fiscal_year, "all")) "all_years"
  else paste0("FY", fiscal_year)
}

#' File name for one exported plot
#' @noRd
home_export_filename <- function(key, period = NULL) {
  parts <- c(
    "project_analytics", home_export_slugs[[key]],
    if (key %in% home_period_dependent && !is.null(period)) period
  )
  paste0(paste(parts, collapse = "_"), ".html")
}

#' Can plots be saved as self-contained HTML here? (needs pandoc)
#' @noRd
home_export_available <- function() {
  requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available()
}

#' Save a plotly chart as one standalone, interactive HTML file
#'
#' The saved file shows the plotly toolbar, so whoever opens it can also save a
#' PNG image with the camera icon.
#' @noRd
home_save_plot <- function(plot, file, title) {
  widget <- plotly::config(plot, displayModeBar = TRUE, displaylogo = FALSE)
  htmlwidgets::saveWidget(widget, file = file, selfcontained = TRUE, title = title)
  invisible(file)
}
