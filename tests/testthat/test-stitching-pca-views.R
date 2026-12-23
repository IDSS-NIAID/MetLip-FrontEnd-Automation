stitch_view_fixture <- function() {
  x <- outer(seq_len(8), seq_len(15), function(i, j) sin(i * j) + cos(2 * i + j))
  f <- data.frame(Feature_ID = paste0("f", 1:8), Compound = paste0("M", 1:8),
    Dataset = rep(c("A", "B"), each = 4), Method = rep(c("TCMU", "SCFA"), each = 4))
  colnames(x) <- paste0("S", 1:15)
  p <- stitch_fit_pca(list(x = x, features = f))
  # Controlled percentages exercise the exact 5% display boundary independently
  # of the fitted model's data-dependent spectrum.
  p$variance <- c(55, 25, 10, 5, 4, 1, 0, 0)
  list(pca = p, metadata = data.frame(MLS = colnames(x), Group = rep(c("C", "T", "C"), 5)))
}

test_that("ranked PCA views select the top three usable fits and retain full models", {
  p <- stitch_view_fixture()$pca
  candidates <- stats::setNames(lapply(1:5, function(i) list(pca = p)), paste0("H", 1:5))
  candidates$H3$pca <- list(error = "Failed")
  assessment <- list(route = "handle", ranking = data.frame(Handle = paste0("H", c(5, 4, 3, 2, 1)),
    Overall_score = c(NA, 4, 3, 2, 1)), candidates = candidates)
  views <- stitch_top_pca(assessment)
  expect_identical(vapply(views, `[[`, character(1), "handle"), c("H1", "H2", "H4"))
  expect_identical(views[[1]]$pca$model, p$model)
  expect_identical(stitch_visual_pcs(p), paste0("PC", 1:4))
  expect_identical(stitch_pca_axes(p, c("PC5", "PC6")), c("PC1", "PC2"))
  expect_identical(stitch_pca_axes(p, c("PC3", "PC1", "PC4"), 3), c("PC3", "PC1", "PC4"))
  expect_length(stitch_top_pca(list(route = "total", data = list(pca = p))), 1)
  p$variance <- c(98, 2, rep(0, 6))
  expect_identical(stitch_pca_axes(p, dimensions = 3), character())
  expect_identical(stitch_visual_pcs(p), "PC1")
  expect_equal(ncol(p$model$x), 8)
})

test_that("GGally score/loading pairs and 2D plots respect PC eligibility and method colors", {
  f <- stitch_view_fixture()
  scores <- stitch_pca_pairs(f$pca, f$metadata, "scores")
  loadings <- stitch_pca_pairs(f$pca, f$metadata, "loadings")
  expect_s3_class(scores, "ggmatrix")
  expect_s3_class(loadings, "ggmatrix")
  expect_equal(scores$nrow, 4)
  expect_equal(loadings$ncol, 4)
  palette <- stitch_loading_palette(f$pca)
  expect_identical(palette, c(TCMU = "dodgerblue", SCFA = "goldenrod"))
  colors <- ggplot2::ggplot_build(loadings[1, 2])$data[[1]]$colour
  expect_setequal(colors, c("dodgerblue", "goldenrod"))
  path <- tempfile(fileext = ".png"); on.exit(unlink(path))
  grDevices::png(path, width = 900, height = 900)
  tryCatch(print(loadings), finally = grDevices::dev.off())
  expect_gt(file.info(path)$size, 0)
  plots <- stitch_pca_plots(f$pca, f$metadata, axes = c("PC3", "PC4"))
  expect_identical(plots$scores$labels$x, "PC3 (10%)")
  expect_identical(as.character(plots$scree$data$PC), paste0("PC", 1:4))
  f$pca$variance <- c(96, 4, rep(0, 6))
  expect_named(stitch_pca_plots(f$pca, f$metadata), "scree")
  expect_error(stitch_pca_pairs(f$pca, f$metadata), "at least two PCs")
})

test_that("Plotly 3D scores and loadings support qualifying PC choices", {
  f <- stitch_view_fixture()
  p <- stitch_pca_3d(f$pca, f$metadata, c("PC4", "PC2", "PC1"), "scores", "Group")
  built <- plotly::plotly_build(p)
  expect_s3_class(p, "plotly")
  expect_true(all(vapply(built$x$data, function(z) z$type == "scatter3d", logical(1))))
  expect_identical(built$x$layout$scene$xaxis$title, "PC4 (5%)")
  loading <- plotly::plotly_build(stitch_pca_3d(f$pca, f$metadata, c("PC1", "PC2", "PC3"), "loadings"))
  expect_setequal(vapply(loading$x$data, `[[`, character(1), "name"), c("TCMU", "SCFA"))
  expect_error(stitch_pca_3d(f$pca, f$metadata, c("PC1", "PC2", "PC5")), "three different PCs")
  expect_error(stitch_pca_3d(f$pca, f$metadata, c("PC1", "PC1", "PC2")), "three different PCs")
})

test_that("candidate modules offer independent axes and explain insufficient dimensions", {
  f <- stitch_view_fixture(); candidate <- shiny::reactiveVal(list(handle = "H", rank = 1L, pca = f$pca))
  shiny::testServer(stitch_candidate_pca_server, args = list(candidate = candidate,
    metadata = function() f$metadata, color = function() "", shape = function() ""), {
    session$flushReact()
    expect_identical(pcs(), paste0("PC", 1:4))
    expect_match(output$pairs_plots$html, 'class="stitch-ion-loader" role="status"', fixed = TRUE)
    expect_match(output$pairs_plots$html, "Loading scores pairs", fixed = TRUE)
    expect_match(output$pairs_plots$html, "Loading loadings pairs", fixed = TRUE)
    expect_false(grepl("PC5", output$three_axes$html, fixed = TRUE))
    session$setInputs(three_1 = "PC4", three_2 = "PC2", three_3 = "PC1", two_1 = "PC2", two_2 = "PC3")
    expect_identical(axes(3L, "three_"), c("PC4", "PC2", "PC1"))
    expect_identical(axes(2L, "two_"), c("PC2", "PC3"))
    p <- f$pca; p$variance <- c(90, 10, rep(0, 6))
    candidate(list(handle = "New", rank = 1L, pca = p)); session$flushReact()
    expect_match(output$three_status$html, "Only 2", fixed = TRUE)
    expect_null(output$three_axes)
  })
})
