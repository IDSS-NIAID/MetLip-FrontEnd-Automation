# Plot and window helpers for the Home tab. Each plot is a plain function that
# returns a plotly object, so the same code can feed the dashboard, a single
# plot download and the report.

#' Fiscal-year date window (October 1 to September 30)
#' @noRd
home_fy_window <- function(fiscal_year) {
  fiscal_year <- as.integer(fiscal_year)
  list(
    from = as.Date(sprintf("%d-10-01", fiscal_year - 1L)),
    to = as.Date(sprintf("%d-09-30", fiscal_year))
  )
}

#' Choices for the fiscal-year selector, newest first, plus "All years"
#' @noRd
home_fy_choices <- function(requests) {
  years <- sort(unique(requests$fiscal_year[!is.na(requests$fiscal_year)]),
                decreasing = TRUE)
  stats::setNames(
    c("all", years),
    c("All years", sprintf("FY %d (Oct %d \u2013 Sep %d)", years, years - 1L, years))
  )
}

# TRUE for missing or blank labels.
home_blank <- function(x) is.na(x) | !nzchar(trimws(x))

#' Active requests per Status, stacked by SubStatus
#'
#' Hovering a bar lists every SubStatus for that Status. Statuses are ordered
#' by `StatusId` (pipeline order). Complete requests are finished and have their
#' own chart ([home_complete_plot()]); cancelled requests are left out.
#'
#' @param requests The `requests` table from [parse_tas_requests()].
#' @param exclude Statuses to leave out.
#' @return A plotly object, or `NULL` when there is nothing to plot.
#' @noRd
home_status_plot <- function(requests, exclude = c("Complete", "Cancelled")) {
  r <- requests
  # Missing and blank labels both appear as one readable group.
  r$status[home_blank(r$status)] <- "Unknown"
  r$sub_status[home_blank(r$sub_status)] <- "Unspecified"
  r <- r[!(r$status %in% exclude), , drop = FALSE]
  if (!nrow(r)) return(NULL)

  tab <- as.data.frame(
    table(status = r$status, sub_status = r$sub_status),
    stringsAsFactors = FALSE
  )
  tab <- tab[tab$Freq > 0, , drop = FALSE]

  pipeline_order <- names(sort(tapply(r$status_id, r$status, min)))
  tab$status <- factor(
    tab$status,
    levels = unique(c(pipeline_order, sort(unique(tab$status))))
  )

  plotly::plot_ly(
    tab, x = ~status, y = ~Freq, color = ~sub_status, type = "bar",
    hovertemplate = "%{fullData.name}: %{y} request(s)<extra></extra>"
  ) |>
    plotly::layout(
      barmode = "stack",
      hovermode = "x unified",
      xaxis = list(title = ""),
      yaxis = list(title = "Requests"),
      legend = list(title = list(text = "SubStatus"))
    ) |>
    plotly::config(displayModeBar = FALSE)
}

#' Complete requests by SubStatus (donut)
#'
#' Billed is final; Ready to Bill means the work is done and billing is being
#' finalized. The centre shows the total number of Complete requests.
#'
#' @param requests The `requests` table, already limited to the period to show.
#' @return A plotly object, or `NULL` when there are no Complete requests.
#' @noRd
home_complete_plot <- function(requests) {
  r <- requests[requests$status %in% "Complete", , drop = FALSE]
  if (!nrow(r)) return(NULL)
  r$sub_status[home_blank(r$sub_status)] <- "Unspecified"

  counts <- sort(table(r$sub_status), decreasing = TRUE)
  tab <- data.frame(
    sub_status = names(counts), n = as.integer(counts), stringsAsFactors = FALSE
  )

  # Billed and Ready to Bill keep fixed colours; any other SubStatus is grey-blue.
  fixed <- c("Billed" = "#28644e", "Ready to Bill" = "#176d80")
  colors <- unname(fixed[tab$sub_status])
  other <- is.na(colors)
  colors[other] <- rep_len(c("#8fa6b8", "#b8c7d3", "#6b7f92", "#d5dee6"), sum(other))

  plotly::plot_ly(
    tab, labels = ~sub_status, values = ~n, type = "pie", hole = 0.55,
    sort = FALSE, direction = "clockwise", textinfo = "value",
    marker = list(colors = colors, line = list(color = "#ffffff", width = 2)),
    hovertemplate = "%{label}<br>%{value} request(s) (%{percent})<extra></extra>"
  ) |>
    plotly::layout(
      annotations = list(list(
        text = sprintf("<b>%s</b><br>Complete", format(sum(tab$n), big.mark = ",")),
        x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 16)
      )),
      legend = list(orientation = "h", y = -0.1)
    ) |>
    plotly::config(displayModeBar = FALSE)
}
