# Separate display guides from analytical plots. Main Shiny outputs remain ggplots
# so Shiny can calculate the coordinate maps used by zoom, hover and selection.
plot_without_legend <- function(plot) plot + ggplot2::theme(legend.position = "none")

matched_pca_plot <- function(key) key %in% c("pca_scores", "pca_loadings", "pca_biplot", "pca_pairs")

pca_plot_height <- function(key) if (identical(key, "pca_scree")) 750 else 850

pca_plot_size <- function() list(width = 10, height = 8)

plot_profile <- function(key) {
  if (matched_pca_plot(key) || key %in% c("comparison_left", "comparison_right")) "fixed" else "plain"
}

plot_display <- function(plot, profile, dimensions = grDevices::dev.size("in")) {
  if (profile == "fixed") return(comparison_display_plot(plot, dimensions))
  plot <- wrap_plot_labels(plot, dimensions) + ggplot2::theme(plot.caption.position = "plot")
  switch(profile,
    legend = plot_without_legend(plot), plain = plot, stop("Unknown plot layout profile."))
}

wrap_plot_labels <- function(plot, dimensions) {
  for (label in c("title", "subtitle")) if (is.character(plot$labels[[label]]))
    plot$labels[[label]] <- legend_wrap(plot$labels[[label]],
      width = max(20L, floor((dimensions[1] - .8) * if (label == "title") 10 else 12)))
  if (is.character(plot$labels$caption)) plot <- plot + ggplot2::labs(
    caption = legend_wrap(plot$labels$caption, width = max(20L, floor((dimensions[1] - .8) * 14))))
  plot
}

export_plot_output <- function(output, key) {
  htmltools::tagAppendAttributes(output, `data-export-plot` = key)
}

valid_plot_measurement <- function(x) {
  is.list(x) && all(vapply(c("width", "height", "container_width"), function(k)
    is.numeric(x[[k]]) && length(x[[k]]) == 1L && is.finite(x[[k]]) && x[[k]] > 0, logical(1)))
}

latest_plot_measurement <- function(measurements) {
  measurements <- Filter(valid_plot_measurement, measurements)
  if (!length(measurements)) return(NULL)
  sequence <- vapply(measurements, function(x) {
    if (is.numeric(x$sequence) && length(x$sequence) == 1L && is.finite(x$sequence)) x$sequence else 0
  }, numeric(1))
  measurements[which.max(sequence)]
}

# CSS pixels / Shiny's logical resolution reproduce its graphics-device size.
# Device pixel ratio deliberately does not enter this conversion.
capture_plot_layout <- function(key, plot, measurements = list(), size = list(width = 12, height = 8)) {
  comparison <- grepl("^comparison_", key)
  pca <- grepl("^pca_", key)
  res <- 110
  profile <- plot_profile(key)
  reserved <- matched_pca_plot(key)
  separate <- profile != "plain"
  measurement <- measurements[[key]]
  source <- "screen"
  # A resize on any matched PCA tab supplies the whole group's current canvas.
  # Hidden tabs must not export stale dimensions from an earlier window size.
  if (reserved) {
    latest <- latest_plot_measurement(measurements[matched_pca_plot(names(measurements))])
    if (length(latest)) {
      measurement <- latest[[1L]]
      if (!identical(names(latest), key)) source <- "derived"
    }
  }
  if (!valid_plot_measurement(measurement)) {
    family <- if (comparison) "^comparison_" else if (pca) "^pca_" else "^(?!pca_|comparison_)"
    candidates <- measurements[grepl(family, names(measurements), perl = TRUE)]
    latest <- latest_plot_measurement(candidates)
    if (length(latest)) {
      sibling <- latest[[1L]]
      container <- sibling$container_width
      has_legend <- separate && !is.null(plot_legend_parts(plot)$legend)
      right <- pca && container >= 1080 && (reserved || has_legend)
      measurement <- list(width = container - if (right) 308 else 0,
        height = if (comparison) 540 else if (!pca) 800 else pca_plot_height(key),
        container_width = container, legend_position = if (right) "right" else "bottom",
        legend_width = if (right) 300 else 0, gap = if (pca) 8 else 16)
      source <- "derived"
    } else source <- "default"
  }
  measured <- valid_plot_measurement(measurement)
  if (!measured && (is.null(size) || !all(vapply(size[c("width", "height")],
      function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0, logical(1)))))
    stop("Invalid plot dimensions for ", key, ".")
  width <- if (measured) measurement$width / res else size$width
  height <- if (measured) measurement$height / res else size$height
  position <- if (!separate) "none" else if (measured && identical(measurement$legend_position, "bottom")) "bottom" else
    if (comparison) "bottom" else "right"
  list(width = width, height = height, res = res, profile = profile,
    matched_pca = reserved,
    legend_position = position, reserve_legend = reserved && position == "right",
    legend_width = if (measured && is.numeric(measurement$legend_width) &&
      length(measurement$legend_width) == 1L && is.finite(measurement$legend_width) && measurement$legend_width > 0)
      measurement$legend_width / res else 300 / res,
    gap = if (pca) 8 / res else 16 / res, source = source)
}

capture_result_layouts <- function(result, measurements = list()) {
  result$plot_layouts <- stats::setNames(lapply(names(result$plots), function(key)
    capture_plot_layout(key, result$plots[[key]], measurements, result$plot_sizes[[key]])), names(result$plots))
  result$plot_sizes <- lapply(result$plot_layouts, function(x) x[c("width", "height")])
  result
}

plot_layout_table <- function(layouts) {
  if (!length(layouts)) return(data.frame())
  do.call(rbind, lapply(names(layouts), function(key)
    data.frame(Plot = key, layouts[[key]], check.names = FALSE, row.names = NULL)))
}

legend_wrap <- function(labels, width = 32L) {
  if (is.expression(labels) || is.language(labels)) return(labels)
  vapply(as.character(labels), function(label) {
    if (is.na(label)) return(NA_character_)
    lines <- strsplit(label, "\n", fixed = TRUE)[[1L]]
    paste(unlist(lapply(lines, function(line) {
      # strwrap alone does not break long identifiers without spaces.
      words <- strsplit(line, " ", fixed = TRUE)[[1L]]
      words <- unlist(lapply(words, function(word) {
        if (!nzchar(word)) return("")
        starts <- seq.int(1L, nchar(word), by = width)
        substring(word, starts, pmin(starts + width - 1L, nchar(word)))
      }))
      strwrap(paste(words, collapse = " "), width = width)
    })), collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}

legend_inches <- function(grob) c(
  width = grid::convertWidth(sum(grob$widths), "in", valueOnly = TRUE),
  height = grid::convertHeight(sum(grob$heights), "in", valueOnly = TRUE))

stack_legend_guides <- function(guides) {
  if (!length(guides)) return(NULL)
  widths <- lapply(guides, function(g) sum(g$widths))
  heights <- lapply(guides, function(g) sum(g$heights) + grid::unit(.12, "in"))
  combined <- gtable::gtable(widths = do.call(grid::unit.pmax, widths),
    heights = do.call(grid::unit.c, heights))
  for (i in seq_along(guides)) combined <- gtable::gtable_add_grob(combined,
    grid::grobTree(guides[[i]], vp = grid::viewport(x = 0, y = 1,
      width = sum(guides[[i]]$widths), height = sum(guides[[i]]$heights),
      just = c("left", "top"))), t = i, l = 1, clip = "off")
  combined
}

plot_legend_parts <- function(plot) {
  # Measure on a private device; never open Rplots.pdf or disturb a Shiny device.
  grDevices::pdf(file = NULL, width = 10, height = 8)
  on.exit(grDevices::dev.off(), add = TRUE)
  built <- ggplot2::ggplot_build(plot)
  display <- built$plot
  trained_scales <- built$plot$scales$scales
  aesthetics <- display$guides$aesthetics
  overrides <- list()
  for (aesthetic in aesthetics) {
    guide <- display$guides$get_guide(aesthetic)
    params <- guide$params
    params$position <- "right"
    if (inherits(guide, "GuideLegend") && !inherits(guide, "GuideColourbar")) {
      params$ncol <- 1L; params$nrow <- NULL; params$direction <- "vertical"
    }
    if (is.character(params$title)) params$title <- legend_wrap(params$title)
    overrides[[aesthetic]] <- local({
      parent <- guide; settings <- params
      ggplot2::ggproto(NULL, parent, params = settings)
    })
  }
  if (length(overrides)) display <- display + do.call(ggplot2::guides, overrides)
  # Clone scales before wrapping display labels: original plots and data retain
  # their exact categories, palettes, breaks and labels in every other use.
  display$scales <- display$scales$clone()
  for (i in seq_along(display$scales$scales)) {
    scale <- display$scales$scales[[i]]
    if (!length(intersect(scale$aesthetics, aesthetics))) next
    original <- trained_scales[[i]]
    if (original$is_discrete()) {
      breaks <- original$get_breaks()
      labels <- legend_wrap(original$get_labels(breaks))
      scale$labels <- local({ keys <- as.character(breaks); values <- labels
        function(breaks) values[match(as.character(breaks), keys)] })
    }
    if (is.character(scale$name)) scale$name <- legend_wrap(scale$name)
    display$scales$scales[[i]] <- scale
  }
  for (aesthetic in aesthetics) if (is.character(display$labels[[aesthetic]]))
    display$labels[[aesthetic]] <- legend_wrap(display$labels[[aesthetic]])
  display <- display + ggplot2::theme(legend.position = "right", legend.box = "vertical",
    legend.direction = "vertical", legend.title.position = "top",
    legend.text = ggplot2::element_text(size = 10),
    legend.title = ggplot2::element_text(size = 10),
    legend.margin = ggplot2::margin(5, 5, 5, 5))
  gt <- ggplot2::ggplotGrob(display)
  slots <- which(grepl("^guide-box", gt$layout$name))
  boxes <- gt$grobs[slots]
  guides <- unlist(lapply(boxes, function(box) {
    if (!inherits(box, "gtable")) return(list())
    box$grobs[box$layout$name == "guides"]
  }), recursive = FALSE)
  legend <- stack_legend_guides(guides)
  dimensions <- if (is.null(legend)) c(width = 0, height = 0) else legend_inches(legend)
  list(plot = plot_without_legend(plot), legend = legend, guides = guides,
    width = unname(dimensions["width"]), height = unname(dimensions["height"]))
}

# Split categorical guides between complete key/label rows, repeating their
# titles. Continuous guides remain intact, including the existing percent bar.
paginate_legend_guides <- function(guides, height) {
  pages <- list()
  for (guide in guides) {
    rows <- sort(unique(guide$layout$t[grepl("^key-", guide$layout$name)]))
    if (legend_inches(guide)["height"] <= height || !length(rows)) {
      pages[[length(pages) + 1L]] <- guide
      next
    }
    header <- seq_len(min(rows) - 1L)
    footer <- seq.int(max(rows) + 1L, length(guide$heights))
    slice <- function(indices) {
      body <- unlist(lapply(indices, function(i) seq.int(rows[i],
        if (i < length(rows)) rows[i + 1L] - 1L else rows[i])))
      guide[unique(c(header, body, footer)), ]
    }
    start <- 1L
    while (start <= length(rows)) {
      end <- start
      while (end < length(rows) && legend_inches(slice(seq.int(start, end + 1L)))["height"] <= height)
        end <- end + 1L
      pages[[length(pages) + 1L]] <- slice(seq.int(start, end))
      start <- end + 1L
    }
  }
  pages
}

legend_figure_ui <- function(plot, legend_id, height) {
  shiny::div(class = "metlip-figure", style = paste0("--plot-height:", height, ";"),
    shiny::div(class = "metlip-figure-row",
      shiny::div(class = "metlip-figure-main", plot),
      shiny::uiOutput(legend_id, class = "metlip-legend-slot")))
}

bind_plot_legend <- function(output, session, id, plot) {
  parts <- shiny::reactive(tryCatch(plot_legend_parts(plot()), error = function(e) NULL))
  width <- function() max(280L, ceiling(parts()$width * 110) + 12L)
  height <- function() max(1L, ceiling(parts()$height * 110) + 12L)
  output[[paste0(id, "_legend_ui")]] <- shiny::renderUI({
    p <- parts()
    if (is.null(p) || is.null(p$legend)) return(NULL)
    shiny::div(class = "metlip-legend-panel", tabindex = "0", role = "region", `aria-label` = "Plot legend",
      shiny::plotOutput(session$ns(paste0(id, "_legend")),
        width = paste0(width(), "px"), height = paste0(height(), "px")))
  })
  # CSS hides empty slots; their UI must still run to populate them again.
  shiny::outputOptions(output, paste0(id, "_legend_ui"), suspendWhenHidden = FALSE)
  output[[paste0(id, "_legend")]] <- shiny::renderPlot({
    p <- parts(); shiny::req(!is.null(p$legend))
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(x = 0, y = 1, width = grid::unit(p$width, "in"),
      height = grid::unit(p$height, "in"), just = c("left", "top")))
    grid::grid.draw(p$legend)
    grid::popViewport()
  }, width = width, height = height, res = 110, bg = "white")
  invisible(parts)
}

save_pca_pdf <- function(file, plot, width = 10, height = 8) {
  parts <- plot_legend_parts(plot)
  fits <- !is.null(parts$legend) && parts$height <= height - .5 && parts$width <= 3.2
  extra <- if (fits) parts$width + .3 else 0
  grDevices::pdf(file, width = width + extra, height = height, bg = "white", useDingbats = FALSE)
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()
  print(parts$plot, newpage = FALSE, vp = grid::viewport(x = 0, y = 0,
    width = grid::unit(width, "in"), height = grid::unit(height, "in"), just = c("left", "bottom")))
  if (fits) {
    grid::pushViewport(grid::viewport(x = grid::unit(width + .15, "in"), y = grid::unit(height - .25, "in"),
      width = grid::unit(parts$width, "in"), height = grid::unit(parts$height, "in"), just = c("left", "top")))
    grid::grid.draw(parts$legend); grid::popViewport()
  } else if (!is.null(parts$legend)) {
    pages <- paginate_legend_guides(parts$guides, height - 1)
    for (i in seq_along(pages)) {
      grid::grid.newpage()
      grid::grid.text(paste0("Plot legend - ", i, " / ", length(pages)), x = .05, y = .96,
        just = "left", gp = grid::gpar(fontsize = 12, fontface = "bold"))
      g <- pages[[i]]; size <- legend_inches(g)
      grid::pushViewport(grid::viewport(x = .05, y = .91,
        width = grid::unit(size["width"], "in"), height = grid::unit(size["height"], "in"),
        just = c("left", "top")))
      grid::grid.draw(g); grid::popViewport()
    }
  }
  invisible(file)
}

save_result_pdf <- function(file, plot, width, height, pca = FALSE, layout = NULL) {
  if (!is.null(layout)) save_plot_snapshot(file, plot, layout) else if (pca) save_pca_pdf(file, plot, width, height) else
    ggplot2::ggsave(file, plot, device = "pdf", width = width, height = height,
      limitsize = FALSE, useDingbats = FALSE)
}

# The analytical canvas always keeps its captured size. Legends occupy additional
# space, or continuation pages, never space taken away from that canvas.
plot_legend_fits <- function(parts, layout) {
  !is.null(parts$legend) && if (identical(layout$legend_position, "right"))
    parts$height <= layout$height - .2 && parts$width <= layout$legend_width - .1 else
    parts$height <= 260 / layout$res && parts$width <= layout$width - .2
}

save_plot_snapshot <- function(file, plot, layout) {
  width <- layout$width; height <- layout$height
  display <- plot_display(plot, layout$profile, c(width, height))
  if (layout$profile == "plain") {
    ggplot2::ggsave(file, display, device = "pdf", width = width, height = height,
      limitsize = FALSE, useDingbats = FALSE, bg = "white")
    return(invisible(file))
  }
  parts <- plot_legend_parts(plot)
  right <- identical(layout$legend_position, "right")
  # Keep matched PCA PDF pages the same size on narrow layouts too. Bottom
  # legends continue on their own pages rather than changing the figure height.
  fits <- plot_legend_fits(parts, layout) && !(isTRUE(layout$matched_pca) && !right)
  extra_width <- if (right && (fits || isTRUE(layout$reserve_legend))) layout$legend_width + layout$gap else 0
  extra_height <- if (!right && fits) parts$height + layout$gap + .1 else 0
  # Leave sufficient width for continuation legends even on a narrow screen.
  page_width <- max(width + extra_width, if (!fits && !is.null(parts$legend)) parts$width + .4 else 0)
  grDevices::pdf(file, width = page_width, height = height + extra_height,
    bg = "white", useDingbats = FALSE, paper = "special")
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()
  print(display, newpage = FALSE, vp = grid::viewport(x = 0, y = grid::unit(extra_height, "in"),
    width = grid::unit(width, "in"), height = grid::unit(height, "in"), just = c("left", "bottom")))
  if (fits) {
    grid::pushViewport(grid::viewport(
      x = grid::unit(if (right) width + layout$gap else .05, "in"),
      y = grid::unit(if (right) height - .05 else parts$height + .05, "in"),
      width = grid::unit(parts$width, "in"), height = grid::unit(parts$height, "in"), just = c("left", "top")))
    grid::grid.draw(parts$legend); grid::popViewport()
  } else if (!is.null(parts$legend)) {
    pages <- paginate_legend_guides(parts$guides, max(.5, height + extra_height - 1))
    for (i in seq_along(pages)) {
      grid::grid.newpage()
      grid::grid.text(paste0("Plot legend - ", i, " / ", length(pages)), x = .05, y = .96,
        just = "left", gp = grid::gpar(fontsize = 12, fontface = "bold"))
      g <- pages[[i]]; size <- legend_inches(g)
      grid::pushViewport(grid::viewport(x = .05, y = .9,
        width = grid::unit(size["width"], "in"), height = grid::unit(size["height"], "in"), just = c("left", "top")))
      grid::grid.draw(g); grid::popViewport()
    }
  }
  invisible(file)
}

write_legend_images <- function(parts, directory, stem, dpi = 110) {
  if (is.null(parts$legend)) return(character())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  pages <- paginate_legend_guides(parts$guides, 7)
  paths <- character()
  for (i in seq_along(pages)) {
    name <- paste0(stem, "_legend_", i, ".png")
    size <- legend_inches(pages[[i]])
    ggplot2::ggsave(file.path(directory, name), pages[[i]], device = "png",
      width = max(2.55, size["width"] + .1), height = size["height"] + .1,
      units = "in", dpi = dpi, bg = "white", limitsize = FALSE)
    paths <- c(paths, name)
  }
  paths
}
