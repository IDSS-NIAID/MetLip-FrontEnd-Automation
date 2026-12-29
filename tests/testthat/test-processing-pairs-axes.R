test_that("PCA pairs labels stay within each cell across score ranges and grid sizes", {
  expect_identical(pca_pairs_tick_labels(c(-1e5, 0, 1e5, 1.5e6, -0.25, 1e-6)),
    c("-100k", "0", "100k", "1.5M", "-0.25", "1e-6"))
  # Reproduce the four-panel export with ~95 pt cells and long signed labels.
  pcs <- paste0("PC", 1:6)
  scores <- data.frame(Acquired_Sample_ID = c("S1", "S2"), PC1 = c(-105000, 122000),
    PC2 = c(-54000, 112000), PC3 = c(-52000, 62000), PC4 = c(-47000, 35000),
    PC5 = c(-0.25, 1.35), PC6 = c(-2e6, 3e6))
  fit <- list(scores = scores, metadata = scores[1], model = list(rotation = as.matrix(scores[pcs])),
    variance = data.frame(PC = pcs, Variance_percent = c(56, 17, 8.9, 5.2, 5, 5)),
    settings = list(stage = "tsn", normalization = "tsn", transform = "none", scaling = "pareto"))
  grDevices::pdf(NULL, pointsize = 9)
  on.exit(grDevices::dev.off())
  for (n in c(2L, 4L, 6L)) {
    pairs <- pca_pairs_plot(fit, pcs[seq_len(n)], shape = "")
    original <- ggplot2::ggplot_build(pairs)$layout$panel_params
    for (width in c(1440, 580)) {
      display <- plot_display(pairs, "fixed", c(width, 850) / 110)
      panels <- ggplot2::ggplot_build(display)$layout$panel_params
      cell <- (as.numeric(display$theme$panel.widths) * 72 - (n - 1) * 6) / n
      for (i in seq_len(n)) {
        expect_equal(panels[[i]]$x.range, original[[i]]$x.range)
        axis <- panels[[i]]$x
        labels <- axis$get_labels()
        expect_identical(labels, panels[[(i - 1L) * n + 1L]]$y$get_labels())
        expect_true(length(labels) %in% 1:3)
        if (n <= 4L) expect_gte(length(labels), 2L)
        if (width == 1440 && n == 4L) expect_length(labels, 3L)
        x <- axis$break_positions() * cell
        half <- graphics::strwidth(labels, units = "inches") * 72 / 2
        expect_true(all(x >= half & x + half <= cell))
        expect_true(all(diff(x) > head(half, -1) + tail(half, -1)))
      }
    }
  }
  focus <- comparison_zoom_plot(pairs, list(facets = list(.column = "PC1", .row = "PC2"),
    xlim = c(-20000, 20000), ylim = c(-10000, 20000)))
  zoomed <- plot_display(focus, "fixed", c(10, 8))
  expect_identical(zoomed$labels$x, "PC1 (56.0%)")
  expect_identical(zoomed$labels$y, "PC2 (17.0%)")
  expect_null(zoomed$scales$get_scales("x"))
  expect_null(zoomed$scales$get_scales("y"))
})
