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

# Default fishualize palette for the Home charts (the "Yellow boxfish").
HOME_DEFAULT_PALETTE <- "Ostracion_cubicus"

#' n colours from a fishualize palette, as plain #RRGGBB strings
#' @noRd
home_palette_colors <- function(palette = HOME_DEFAULT_PALETTE, n) {
  if (n < 1L) return(character())
  toupper(substr(fishualize::fish(n, option = palette), 1L, 7L))
}

#' Fishualize palettes for the selector, named like the processing tab's list
#' (common name and scientific name).
#' @noRd
home_palette_choices <- function() {
  catalog <- pca_palette_catalog()
  fish <- catalog[catalog$source == "fishualize", , drop = FALSE]
  stats::setNames(fish$palette, fish$label)
}

# Approved SubStatuses in workflow order, left to right in the Status chart.
# This order is a best guess; edit it here if the real workflow differs.
# SubStatuses not listed come after these, alphabetically; "Unspecified" is last.
home_substatus_order <- c(
  "Pending Project Activation or Method Dev", "Waiting for samples",
  "Samples received", "Samples derivatized (optional)", "Ready to inject",
  "Data acquired", "Statistical analysis", "Report to collaborator",
  "Ready to Bill", "Billed"
)

#' Active requests per pipeline stage
#'
#' One bar per stage: each Status is a bar, except `split_status` (Approved),
#' which is broken into one bar per SubStatus in workflow order. Bars are
#' coloured by Status. Complete requests are finished and have their own chart
#' ([home_complete_plot()]); cancelled requests are left out.
#'
#' @param requests The `requests` table from [parse_tas_requests()].
#' @param exclude Statuses to leave out.
#' @param split_status Status shown as one bar per SubStatus.
#' @param palette A fishualize palette name.
#' @return A plotly object, or `NULL` when there is nothing to plot.
#' @noRd
home_status_plot <- function(requests, exclude = c("Complete", "Cancelled"),
                             split_status = "Approved",
                             palette = HOME_DEFAULT_PALETTE) {
  r <- requests
  # Missing and blank labels both appear as one readable group.
  r$status[home_blank(r$status)] <- "Unknown"
  r$sub_status[home_blank(r$sub_status)] <- "Unspecified"
  r <- r[!(r$status %in% exclude), , drop = FALSE]
  if (!nrow(r)) return(NULL)

  split_rows <- r$status %in% split_status
  r$stage <- ifelse(split_rows, r$sub_status, r$status)

  # Bar order: statuses before the split status, its SubStatuses, then the rest.
  others <- unique(r$status[!split_rows])
  other_ids <- vapply(others, function(s) {
    ids <- r$status_id[r$status == s]
    if (all(is.na(ids))) NA_real_ else min(ids, na.rm = TRUE)
  }, numeric(1))
  split_id <- suppressWarnings(min(r$status_id[split_rows], na.rm = TRUE))
  is_before <- !is.na(other_ids) & other_ids < split_id
  before <- others[is_before][order(other_ids[is_before])]
  after <- others[!is_before][order(other_ids[!is_before], others[!is_before])]

  split_sub <- unique(r$stage[split_rows])
  rank <- match(split_sub, home_substatus_order)
  rank[is.na(rank)] <- length(home_substatus_order) + 1L
  rank[split_sub == "Unspecified"] <- length(home_substatus_order) + 2L
  split_sub <- split_sub[order(rank, split_sub)]

  stage_levels <- unique(c(before, split_sub, after))
  status_levels <- unique(c(before, intersect(split_status, r$status), after))
  status_colors <- stats::setNames(
    home_palette_colors(palette, length(status_levels)), status_levels
  )

  tab <- as.data.frame(
    table(stage = r$stage, status = r$status),
    stringsAsFactors = FALSE
  )
  tab <- tab[tab$Freq > 0, , drop = FALSE]
  tab$stage <- factor(tab$stage, levels = stage_levels)

  plotly::plot_ly(
    tab, x = ~stage, y = ~Freq, color = ~status, colors = status_colors,
    type = "bar",
    hovertemplate = "%{fullData.name}<br>%{x}: %{y} request(s)<extra></extra>"
  ) |>
    plotly::layout(
      barmode = "stack",
      xaxis = list(
        title = "", tickangle = -35, automargin = TRUE,
        categoryorder = "array", categoryarray = stage_levels
      ),
      yaxis = list(title = "Requests"),
      legend = list(title = list(text = "Status"))
    ) |>
    plotly::config(displayModeBar = FALSE)
}

#' Complete requests by SubStatus (donut)
#'
#' Billed is final; Ready to Bill means the work is done and billing is being
#' finalized. The centre shows the total number of Complete requests.
#'
#' @param requests The `requests` table, already limited to the period to show.
#' @param palette A fishualize palette name.
#' @return A plotly object, or `NULL` when there are no Complete requests.
#' @noRd
home_complete_plot <- function(requests, palette = HOME_DEFAULT_PALETTE) {
  r <- requests[requests$status %in% "Complete", , drop = FALSE]
  if (!nrow(r)) return(NULL)
  r$sub_status[home_blank(r$sub_status)] <- "Unspecified"

  counts <- sort(table(r$sub_status), decreasing = TRUE)
  tab <- data.frame(
    sub_status = names(counts), n = as.integer(counts), stringsAsFactors = FALSE
  )
  colors <- home_palette_colors(palette, nrow(tab))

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

home_measure_labels <- c(
  requests = "Requests",
  submitted_samples = "Submitted samples",
  acquired_samples = "Total acquired samples"
)

#' Requests, submitted samples or acquired samples per IC
#'
#' Shows the `top_n` ICs; the rest are combined into one "Other" bar.
#'
#' @param requests The `requests` table, already limited to the period to show.
#' @param measure `"requests"`, `"submitted_samples"` or `"acquired_samples"`.
#'   Older requests have no acquired count and contribute 0 to that measure.
#' @param top_n Number of ICs to show individually.
#' @param palette A fishualize palette name.
#' @return A plotly object, or `NULL` when there is nothing to plot.
#' @noRd
home_ic_plot <- function(requests,
                         measure = c("requests", "submitted_samples", "acquired_samples"),
                         top_n = 10L, palette = HOME_DEFAULT_PALETTE) {
  measure <- match.arg(measure)
  r <- requests
  if (!nrow(r)) return(NULL)
  r$ic[home_blank(r$ic)] <- "Unknown"

  value <- switch(measure,
    requests = rep(1, nrow(r)),
    submitted_samples = r$submitted_samples,
    acquired_samples = r$acquired_samples
  )
  value[is.na(value)] <- 0
  totals <- sort(vapply(split(value, r$ic), sum, numeric(1)), decreasing = TRUE)
  if (sum(totals) == 0) return(NULL)

  if (length(totals) > top_n) {
    rest <- totals[-seq_len(top_n)]
    totals <- c(
      totals[seq_len(top_n)],
      stats::setNames(sum(rest), sprintf("Other (%d Institutes or Centers)", length(rest)))
    )
  }
  tab <- data.frame(ic = names(totals), value = as.numeric(totals), stringsAsFactors = FALSE)
  tab$ic <- factor(tab$ic, levels = rev(tab$ic))

  plotly::plot_ly(
    tab, x = ~value, y = ~ic, type = "bar", orientation = "h",
    marker = list(color = home_palette_colors(palette, nrow(tab))),
    hovertemplate = "%{y}: %{x:,.0f}<extra></extra>"
  ) |>
    plotly::layout(
      xaxis = list(title = home_measure_labels[[measure]]),
      yaxis = list(title = "")
    ) |>
    plotly::config(displayModeBar = FALSE)
}

#' Requests per requester for one IC
#'
#' @param requests The `requests` table, already limited to the period to show.
#' @param ic IC name.
#' @return A data frame, one row per requester, most requests first.
#' @noRd
home_requester_table <- function(requests, ic) {
  r <- requests[requests$ic %in% ic, , drop = FALSE]
  by_requester <- split(r, ifelse(home_blank(r$requester), "(unknown)", r$requester))
  out <- data.frame(
    Requester = names(by_requester),
    Requests = vapply(by_requester, nrow, integer(1)),
    `Submitted samples` = vapply(by_requester,
      function(x) sum(x$submitted_samples, na.rm = TRUE), numeric(1)),
    `Acquired samples` = vapply(by_requester,
      function(x) sum(x$acquired_samples, na.rm = TRUE), numeric(1)),
    check.names = FALSE, row.names = NULL, stringsAsFactors = FALSE
  )
  out[order(-out$Requests, -out[["Submitted samples"]], out$Requester), , drop = FALSE]
}
