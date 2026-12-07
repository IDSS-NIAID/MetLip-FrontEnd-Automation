# One sorted index per processed dataset/sample scope. Zeros are observed;
# missing measurements are excluded. The caller supplies the pipeline's study
# samples before detection filtering and imputation.
intensity_retention_index <- function(values) {
  sort(values[!is.na(values)])
}

intensity_retention <- function(sorted_values, cutoff) {
  total <- length(sorted_values)
  # Lower-bound binary search counts values strictly below the cutoff, retaining
  # every tie. Unlike a default findInterval call, hover never checks/re-scans
  # the sorted vector. Vectorized queries also build the empirical curve.
  lower <- rep.int(0L, length(cutoff))
  upper <- rep.int(total, length(cutoff))
  while (any(lower < upper)) {
    active <- which(lower < upper)
    middle <- floor((lower[active] + upper[active]) / 2)
    below <- sorted_values[middle + 1L] < cutoff[active]
    lower[active[below]] <- middle[below] + 1L
    upper[active[!below]] <- middle[!below]
  }
  retained <- total - lower
  data.frame(cutoff = cutoff, retained = retained, total = total,
    percent = if (total) 100 * retained / total else NA_real_)
}

format_intensity_cutoff <- function(value) {
  format(value, big.mark = ",", scientific = FALSE, trim = TRUE, digits = 15)
}

intensity_retention_plot <- function(sorted_values, selected_cutoff) {
  positive <- unique(sorted_values[sorted_values > 0])
  # Preserve the original range, extending it to cover the observed values and
  # selected cutoff. Endpoints show the flat tails, including after the last tie.
  limits <- range(c(1e3, 1e6, positive, selected_cutoff)) * c(.9, 1.1)
  curve <- intensity_retention(sorted_values,
    sort(unique(c(limits, positive, selected_cutoff))))
  selected <- intensity_retention(sorted_values, selected_cutoff)
  selected$label <- sprintf("Selected cutoff %s \u00b7 %.1f%% retained",
    format_intensity_cutoff(selected_cutoff), selected$percent)
  label_on_right <- log10(selected_cutoff) <= mean(log10(limits))

  ggplot2::ggplot(curve, ggplot2::aes(x = cutoff, y = percent)) +
    # >= is left-continuous: drop immediately AFTER an observed intensity.
    ggplot2::geom_step(direction = "vh", color = "dodgerblue3", linewidth = .8) +
    ggplot2::geom_vline(xintercept = selected_cutoff, linetype = "dashed", color = "#a34e00") +
    ggplot2::geom_point(data = selected, shape = 21, size = 3.5,
      fill = "#e87912", color = "#a34e00", stroke = 1) +
    ggplot2::geom_label(data = selected, ggplot2::aes(label = label),
      hjust = if (label_on_right) -.04 else 1.04,
      vjust = if (selected$percent > 85) 1.4 else -.5,
      size = 3.5, color = "#713900", fill = "white", linewidth = .2) +
    ggplot2::scale_x_log10(limits = limits, expand = ggplot2::expansion(mult = 0),
      breaks = function(limits) {
        # Very small observations can span many decades. Use fewer major ticks
        # in that case, keeping the finer 1/5 spacing for ordinary ranges.
        if (diff(log10(limits)) > 4) return(scales::breaks_log(n = 7)(limits))
        powers <- seq(floor(log10(limits[1])), ceiling(log10(limits[2])))
        ticks <- sort(as.vector(outer(c(1, 5), 10^powers)))
        ticks[ticks >= limits[1] & ticks <= limits[2]]
      },
      # Format each tick independently: a tiny tick must not force decimal
      # padding onto every large intensity label on the same axis.
      labels = function(values) vapply(values, function(value) {
        if (is.na(value)) NA_character_ else format_intensity_cutoff(value)
      }, character(1)),
      minor_breaks = NULL, guide = ggplot2::guide_axis(check.overlap = TRUE)) +
    ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
      labels = scales::label_percent(scale = 1), expand = ggplot2::expansion(mult = .02)) +
    ggplot2::labs(x = "Intensity Threshold", y = "Observed measurements retained (%)",
      title = "Impact of intensity threshold on lipid measurements") +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.margin = ggplot2::margin(8, 32, 8, 8))
}

intensity_hover_ui <- function(sorted_values, hover, selected_cutoff = NULL) {
  if (is.null(hover) || !length(sorted_values)) return(NULL)
  coordinates <- unlist(c(hover$x, hover$domain[c("left", "right", "bottom", "top")],
    hover$range[c("left", "right", "bottom", "top")], hover$img_css_ratio[c("x", "y")]),
    use.names = FALSE)
  if (length(coordinates) != 11L || any(!is.finite(coordinates))) return(NULL)
  # Shiny inverts the log scale when its coordinate map includes log metadata;
  # older maps can supply transformed x instead. Stabilize mouse precision,
  # counting and labeling this SAME cutoff, including at repeated intensities.
  cutoff <- if (is.null(hover$log$x)) 10^hover$x else hover$x
  if (!is.finite(cutoff) || cutoff <= 0) return(NULL)
  at_selected <- length(selected_cutoff) == 1L && is.finite(selected_cutoff) &&
    abs(cutoff - selected_cutoff) <= abs(selected_cutoff) * 1e-12
  cutoff <- if (at_selected) selected_cutoff else signif(cutoff, 10)
  value <- intensity_retention(sorted_values, cutoff)
  domain <- hover$domain
  pixels <- hover$range
  x <- (pixels$left + (log10(cutoff) - domain$left) /
    (domain$right - domain$left) * (pixels$right - pixels$left)) / hover$img_css_ratio$x
  y <- (pixels$bottom + (value$percent - domain$bottom) /
    (domain$top - domain$bottom) * (pixels$top - pixels$bottom)) / hover$img_css_ratio$y
  above <- value$percent < 50
  tooltip_y <- y + if (above) -14 else 14
  if (length(selected_cutoff) == 1L) {
    selected_percent <- intensity_retention(sorted_values, selected_cutoff)$percent
    selected_y <- (pixels$bottom + (selected_percent - domain$bottom) /
      (domain$top - domain$bottom) * (pixels$top - pixels$bottom)) / hover$img_css_ratio$y
    # Leave the persistent annotation unobscured when both labels would occupy
    # the same side of a plateau (including at the selected point itself).
    if (above && selected_percent <= 85 && tooltip_y > selected_y - 50 && tooltip_y < selected_y + 80)
      tooltip_y <- selected_y - 50
    if (!above && selected_percent > 85 && tooltip_y > selected_y - 80 && tooltip_y < selected_y + 50)
      tooltip_y <- selected_y + 50
  }
  style <- sprintf("left:clamp(0px, %.2fpx, max(0px, calc(100%% - 290px)));top:%.2fpx;%s",
    x + 14, tooltip_y,
    if (above) "transform:translateY(-100%);" else "")
  shiny::tagList(
    shiny::div(class = "intensity-hover-point", `aria-hidden` = "true",
      style = sprintf("left:%.2fpx;top:%.2fpx;", x, y)),
    shiny::div(class = "pca-hover-label intensity-hover-label", role = "tooltip", style = style,
      shiny::strong("Cutoff: "), format_intensity_cutoff(cutoff), shiny::br(),
      shiny::strong("Retained: "), sprintf("%.1f%%", value$percent), shiny::br(),
      paste(format_intensity_cutoff(value$retained), "out of",
        format_intensity_cutoff(value$total), "observed measurements")))
}
