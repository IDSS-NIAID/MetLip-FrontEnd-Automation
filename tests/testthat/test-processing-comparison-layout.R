comparison_panel_size <- function(plot) {
  table <- ggplot2::ggplotGrob(comparison_display_plot(plot))
  panels <- table$layout[grepl("^panel($|-)", table$layout$name), ]
  c(width = grid::convertWidth(sum(table$widths[seq(min(panels$l), max(panels$r))]), "in", TRUE),
    height = grid::convertHeight(sum(table$heights[seq(min(panels$t), max(panels$b))]), "in", TRUE))
}

test_that("comparison plotting areas keep their size across diagnostics and legends", {
  grDevices::pdf(NULL, width = 5.4, height = 5.4)
  on.exit(grDevices::dev.off())
  data <- data.frame(x = seq(-100, 100, length.out = 16), y = seq(-1, 1, length.out = 16),
    group = paste("A long metadata category", seq_len(16)),
    row = rep(1:4, each = 4), column = rep(1:4, 4))
  base <- ggplot2::ggplot(data, ggplot2::aes(x, y)) + ggplot2::geom_point() + ggplot2::theme_bw()
  variants <- list(base, base + ggplot2::coord_equal(),
    base + ggplot2::aes(colour = group),
    base + ggplot2::labs(caption = "First line\nSecond line", y = "A longer axis title"),
    base + ggplot2::facet_grid(row ~ column, scales = "free"),
    empty_plot("QC evidence is unavailable."))
  sizes <- lapply(variants, comparison_panel_size)
  for (size in sizes) expect_equal(size, sizes[[1]])
  expect_equal(unname(sizes[[1]][1]), unname(sizes[[1]][2]))
})

test_that("comparison PCA padding preserves equal units, data and brush windows", {
  grDevices::pdf(NULL, width = 5.4, height = 5.4)
  on.exit(grDevices::dev.off())
  data <- data.frame(x = c(-100, 100), y = c(-1, 1))
  original <- ggplot2::ggplot(data, ggplot2::aes(x, y)) + ggplot2::geom_point() + ggplot2::coord_equal()
  zoom <- list(xlim = c(25, 75), ylim = c(-.5, .5), facets = list())
  for (plot in list(original, comparison_zoom_plot(original, zoom))) {
    before <- ggplot2::ggplot_build(plot)
    after <- ggplot2::ggplot_build(comparison_display_plot(plot))
    panel <- after$layout$panel_params[[1]]
    previous <- before$layout$panel_params[[1]]
    expect_equal(diff(panel$x.range), diff(panel$y.range))
    expect_equal(mean(panel$x.range), mean(previous$x.range))
    expect_equal(mean(panel$y.range), mean(previous$y.range))
    expect_lte(panel$x.range[1], previous$x.range[1])
    expect_gte(panel$x.range[2], previous$x.range[2])
    expect_lte(panel$y.range[1], previous$y.range[1])
    expect_gte(panel$y.range[2], previous$y.range[2])
    expect_equal(after$data, before$data)
  }
  expect_null(original$coordinates$limits$x)
  expect_null(original$coordinates$limits$y)
})

test_that("comparison plotting areas adapt together on narrower screens", {
  data <- data.frame(x = 1:5, y = 1:5)
  plain <- ggplot2::ggplot(data, ggplot2::aes(x, y)) + ggplot2::geom_point()
  sizes <- lapply(c(3.2, 5.4), function(width) {
    grDevices::pdf(NULL, width = width, height = 5.4)
    on.exit(grDevices::dev.off())
    size <- comparison_panel_size(plain)
    expect_equal(size, comparison_panel_size(plain + ggplot2::coord_equal()))
    expect_equal(unname(size[1]), unname(size[2]))
    expect_lt(size[1], width)
    size
  })
  expect_lt(sizes[[1]][1], sizes[[2]][1])
})

test_that("fixed comparison panels retain Shiny coordinates for zoom and selection", {
  shiny::testServer(function(input, output, session) {
    output$plot <- shiny::renderPlot({
      comparison_display_plot(ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
        ggplot2::geom_point() + ggplot2::coord_equal())
    }, width = 540, height = 540, res = 100)
  }, {
    rendered <- output$plot
    expect_null(rendered$error)
    expect_length(rendered$coordmap$panels, 1)
    panel <- rendered$coordmap$panels[[1]]
    expect_equal(panel$range$right - panel$range$left, panel$range$bottom - panel$range$top)
    expect_equal(panel$domain$right - panel$domain$left, panel$domain$top - panel$domain$bottom)
    expect_equal(panel$mapping, list(x = "wt", y = "mpg"))
  })
})

test_that("PCA scores, loadings, biplot and pairs match through display and zoom changes", {
  values <- outer(1:18, 1:12, function(sample, feature)
    1e5 + 1e4 * sin(sample * feature) + 1e4 * cos(sample + 2 * feature))
  dimnames(values) <- list(paste0("S", 1:18), paste0("F", 1:12))
  result <- list(normalized_long = matrix_long(values), settings = default_settings(),
    metadata = data.frame(Acquired_Sample_ID = rownames(values),
      Group = paste("A long metadata category for sample", 1:18)),
    selection = list(method = "tsn", transform = "none", scaling = "pareto", rationale = "Reviewed."))
  shiny::testServer(pca_server, args = list(current_result = function() result), {
    session$setInputs(x = "PC1", y = "PC2", color = ".Role", color_mode = "auto",
      shape = ".Role", feature_color = "", feature_mode = "categorical", feature_shape = "",
      labels = FALSE, top_n = 12, qc_mode = "project", pairs = c("PC1", "PC2", "PC3"),
      biplot_top_n = 4, biplot_multiplier = 1, biplot_labels = FALSE,
      biplot_feature_color = "", biplot_feature_mode = "categorical")
    original_rotation <- fit()$model$rotation
    dimensions <- function(rendered) {
      expect_null(rendered$error)
      panel <- rendered$coordmap$panels[[1]]
      expect_equal(panel$domain$right - panel$domain$left, panel$domain$top - panel$domain$bottom)
      c(width = panel$range$right - panel$range$left, height = panel$range$bottom - panel$range$top)
    }
    expected <- dimensions(output$scores)
    pairs_dimensions <- function(rendered) {
      expect_null(rendered$error)
      panels <- rendered$coordmap$panels
      c(width = max(vapply(panels, function(p) p$range$right, numeric(1))) -
          min(vapply(panels, function(p) p$range$left, numeric(1))),
        height = max(vapply(panels, function(p) p$range$bottom, numeric(1))) -
          min(vapply(panels, function(p) p$range$top, numeric(1))))
    }
    expect_equal(dimensions(output$biplot), expected)
    expect_equal(pairs_dimensions(output$pairs_plot), expected)
    expect_equal(dimensions(output$loadings), expected)
    expect_equal(unname(expected[1]), unname(expected[2]))
    session$setInputs(color = "Group", labels = TRUE, top_n = 0)
    expect_equal(dimensions(output$scores), expected)
    expect_equal(dimensions(output$loadings), expected)
    expect_equal(dimensions(output$biplot), expected)
    expect_equal(pairs_dimensions(output$pairs_plot), expected)
    session$setInputs(y = "PC3")
    expect_equal(dimensions(output$scores), expected)
    expect_equal(dimensions(output$loadings), expected)
    expect_equal(dimensions(output$biplot), expected)
    expect_equal(pairs_dimensions(output$pairs_plot), expected)

    prepared <- biplot_data()
    built <- ggplot2::ggplot_build(biplot_plot())
    padded <- ggplot2::ggplot_build(plot_display(biplot_plot(), "fixed", c(10, 850 / 110)))
    expect_equal(padded$data, built$data)
    expect_equal(padded$plot$scales$get_scales("x")$secondary.axis$trans(c(-100, 100)),
      c(-100, 100) / prepared$settings$biplot_effective_c)
    session$setInputs(biplot_brush_end = list(generation = zoom_generation$biplot,
      brush = list(xmin = -80, xmax = 120, ymin = -20, ymax = 40)))
    expect_false(is.null(zoom$biplot))
    expect_equal(dimensions(output$biplot), expected)
    expect_equal(biplot_data()$arrows, prepared$arrows)
    session$setInputs(biplot_reset = 1, pairs_brush_end = list(generation = zoom_generation$pairs,
      brush = list(xmin = -80, xmax = 120, ymin = -20, ymax = 40,
        mapping = list(panelvar1 = ".row", panelvar2 = ".column"), panelvar1 = "PC2", panelvar2 = "PC1")))
    expect_false(is.null(zoom$pairs))
    expect_length(output$pairs_plot$coordmap$panels, 1L)
    expect_equal(pairs_dimensions(output$pairs_plot), expected)
    session$setInputs(pairs_reset = 1)
    expect_equal(pairs_dimensions(output$pairs_plot), expected)

    panel <- output$loadings$coordmap$panels[[1]]$domain
    session$setInputs(loadings_brush_end = list(generation = zoom_generation$loadings,
      brush = list(xmin = panel$left / 2, xmax = panel$right / 2,
        ymin = panel$bottom / 4, ymax = panel$top / 4)))
    expect_false(is.null(zoom$loadings))
    expect_equal(dimensions(output$loadings), expected)
    expect_equal(dimensions(output$scores), expected)
    session$setInputs(loadings_reset = 1)
    expect_null(zoom$loadings)
    expect_equal(dimensions(output$loadings), expected)
    expect_equal(fit()$model$rotation, original_rotation)
  })
})

test_that("matched PCA tabs use one canvas height and reserve the same legend width", {
  skip_if_not_installed("xml2")
  ui <- xml2::read_html(as.character(pca_ui("pca")))
  for (id in c("scores", "loadings", "biplot", "pairs_plot")) {
    node <- xml2::xml_find_first(ui, paste0("//*[@id='pca-", id, "']"))
    expect_match(xml2::xml_attr(node, "style"), "height:850px", fixed = TRUE)
    figure <- xml2::xml_find_first(node, "ancestor::div[contains(@class,'pca-matched-figure')]")
    expect_false(inherits(figure, "xml_missing"))
  }
})
