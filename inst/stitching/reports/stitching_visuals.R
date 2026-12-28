# These portable helpers are embedded in the standalone QMD.
report_diagnostic_png <- function(plot, height) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path), add = TRUE)
  device <- function(filename, width, height, bg, ...) {
    if (requireNamespace("ragg", quietly = TRUE)) {
      ragg::agg_png(filename, width = width, height = height, units = "in", res = 150, background = bg)
    } else {
      grDevices::png(filename, width = width, height = height, units = "in", res = 150,
        bg = bg, type = if (capabilities("cairo")) "cairo" else getOption("bitmapType"))
    }
  }
  ggplot2::ggsave(path, plot, device = device, width = 9, height = height, bg = "white")
  gsub("[\r\n]", "", jsonlite::base64_enc(readBin(path, "raw", n = file.info(path)$size)))
}

report_scale <- function(view, type, fill = FALSE) {
  colors <- if (type == "scores") view$scores_colors else view$loadings_colors
  continuous <- type == "scores" && is.numeric(view$scores$Color)
  if (continuous) {
    if (fill) ggplot2::scale_fill_gradientn(colours = unname(colors), na.value = "#A6A6A6") else
      ggplot2::scale_colour_gradientn(colours = unname(colors), na.value = "#A6A6A6")
  } else {
    if (fill) ggplot2::scale_fill_manual(values = colors, drop = FALSE, na.value = "#A6A6A6") else
      ggplot2::scale_colour_manual(values = colors, drop = FALSE, na.value = "#A6A6A6")
  }
}
report_axis <- function(view, pc) paste0(pc, " (", round(view$variance[[pc]], 1), "%)")
report_pairs <- function(view, type) {
  d <- view[[type]]
  field <- if (type == "scores") "Color" else "Method"
  mapping <- ggplot2::aes(colour = !!rlang::sym(field))
  diagonal <- function(data, mapping, ...) {
    if (type == "scores" && is.numeric(view$scores$Color)) {
      mapping$colour <- NULL
      return(ggplot2::ggplot(data, mapping) + ggplot2::geom_histogram(bins = 20, fill = view$scores_colors[[1]], alpha = .5))
    }
    mapping$fill <- mapping$colour
    ggplot2::ggplot(data, mapping) + ggplot2::geom_histogram(bins = 20, alpha = .5, position = "identity") + report_scale(view, type, TRUE)
  }
  GGally::ggpairs(d, columns = match(view$pcs, names(d)), mapping = mapping,
    columnLabels = vapply(view$pcs, function(pc) report_axis(view, pc), character(1)),
    upper = list(continuous = GGally::wrap("points", alpha = .6, size = 1.2)),
    lower = list(continuous = GGally::wrap("points", alpha = .7, size = 1.5)),
    diag = list(continuous = diagonal), cardinality_threshold = NULL, progress = FALSE,
    legend = if (type == "loadings" || nzchar(view$color)) 1 else NULL) +
    ggplot2::theme_minimal() + ggplot2::theme(legend.position = "bottom") + report_scale(view, type)
}
report_two <- function(view, type) {
  d <- view[[type]]; axes <- view$axes
  field <- if (type == "scores") "Color" else "Method"
  mapping <- ggplot2::aes(x = !!rlang::sym(axes[1]), y = !!rlang::sym(axes[2]), colour = !!rlang::sym(field))
  if (type == "scores" && nzchar(view$shape)) mapping$shape <- rlang::sym("Shape")
  ggplot2::ggplot(d, mapping) + ggplot2::geom_point(size = 2.5, alpha = .8) + report_scale(view, type) +
    ggplot2::theme_minimal() + ggplot2::labs(x = report_axis(view, axes[1]), y = report_axis(view, axes[2]),
      colour = if (type == "scores") view$color else "Method", shape = view$shape) +
    ggplot2::theme(legend.position = "bottom")
}
report_three <- function(view, type) {
  axes <- view$pcs[1:3]; d <- view[[type]]
  field <- if (type == "scores") "Color" else "Method"
  colors <- if (type == "scores") view$scores_colors else view$loadings_colors
  missing <- which(is.na(d[[field]])); keep <- setdiff(seq_len(nrow(d)), missing)
  label <- as.character(htmltools::htmlEscape(if (type == "scores") d$MLS else d$Compound))
  args <- list(x = d[[axes[1]]][keep], y = d[[axes[2]]][keep], z = d[[axes[3]]][keep],
    type = "scatter3d", mode = "markers", text = label[keep], hoverinfo = "text+x+y+z",
    marker = list(size = 4, opacity = .8))
  args$color <- if (is.numeric(d[[field]])) d[[field]][keep] else factor(d[[field]][keep], levels = names(colors))
  args$colors <- if (is.numeric(d[[field]])) unname(colors) else colors
  args$showlegend <- type == "loadings" || nzchar(view$color) || nzchar(view$shape)
  if (type == "scores" && nzchar(view$shape)) {
    args$symbol <- factor(d$Shape[keep]); args$symbols <- c("circle", "square", "diamond", "cross", "x", "circle-open")
  }
  p <- if (length(keep)) do.call(plotly::plot_ly, args) else plotly::plot_ly()
  if (length(missing)) p <- plotly::add_trace(p, x = d[[axes[1]]][missing], y = d[[axes[2]]][missing], z = d[[axes[3]]][missing],
    type = "scatter3d", mode = "markers", text = label[missing], hoverinfo = "text+x+y+z", name = "Missing",
    marker = list(size = 4, opacity = .8, color = "#A6A6A6"), inherit = FALSE)
  plotly::layout(p, scene = list(xaxis = list(title = report_axis(view, axes[1])),
    yaxis = list(title = report_axis(view, axes[2])), zaxis = list(title = report_axis(view, axes[3]))),
    legend = list(orientation = "h"), height = 580, margin = list(l = 0, r = 0, b = 0, t = 20))
}
report_scree <- function(view) {
  ggplot2::ggplot(data.frame(PC = factor(view$pcs, levels = view$pcs), Percent = unname(view$variance)),
    ggplot2::aes(x = .data$PC, y = .data$Percent)) + ggplot2::geom_col(width = .45, fill = "#176d80") +
    ggplot2::theme_minimal() + ggplot2::labs(y = "Contribution (%)")
}
