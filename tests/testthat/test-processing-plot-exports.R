export_geometry <- function(width = 1100, height = 850, container = width + 308,
                            position = "right", sequence = 1) {
  list(width = width, height = height, container_width = container,
    legend_position = position, legend_width = if (position == "right") 300 else 0,
    sequence = sequence, pixelratio = 2)
}

pdf_page_geometry <- function(file) {
  bytes <- readBin(file, "raw", n = file.info(file)$size)
  bytes[as.integer(bytes) < 32 | as.integer(bytes) > 126] <- as.raw(32)
  text <- rawToChar(bytes)
  box <- regmatches(text, regexpr("/MediaBox \\[[-0-9. ]+\\]", text))
  count <- regmatches(text, regexpr("/Count [0-9]+", text))
  list(box = as.numeric(strsplit(trimws(gsub("[^0-9. ]", "", box)), " +")[[1]]),
    pages = as.integer(sub("/Count ", "", count)))
}

test_that("captured layouts preserve screen units and derive only missing measurements", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  measurements <- list(pca_scores = export_geometry())
  scores <- capture_plot_layout("pca_scores", p, measurements)
  expect_equal(c(scores$width, scores$height), c(1100, 850) / 110)
  expect_identical(scores$source, "screen")
  expect_identical(scores$profile, "fixed")
  expect_true(scores$reserve_legend)
  loadings <- capture_plot_layout("pca_loadings", p, measurements)
  expect_equal(loadings[c("width", "height")], scores[c("width", "height")])
  expect_identical(loadings$source, "derived")
  pairs <- capture_plot_layout("pca_pairs", p, measurements)
  expect_equal(pairs[c("width", "height")], scores[c("width", "height")])
  expect_identical(pairs$profile, "fixed")
  expect_true(pairs$reserve_legend)
  measurements$pca_scores <- export_geometry(640, 850, 640, "bottom")
  narrow <- capture_plot_layout("pca_loadings", p, measurements)
  expect_equal(narrow$width, 640 / 110)
  expect_false(narrow$reserve_legend)
  expect_identical(narrow$legend_position, "bottom")
  measurements$pca_loadings <- export_geometry(0, 0, 0)
  expect_equal(capture_plot_layout("pca_loadings", p, measurements), narrow)
  fallback <- capture_plot_layout("density", p, size = list(width = 12, height = 9))
  expect_identical(fallback$source, "default")
  expect_equal(c(fallback$width, fallback$height), c(12, 9))
})

test_that("matched PCA exports share the latest canvas after resizing a different tab", {
  keys <- c("pca_scores", "pca_loadings", "pca_biplot", "pca_pairs")
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  measurements <- list(pca_scores = export_geometry(sequence = 1),
    pca_pairs = export_geometry(720, 850, 720, "bottom", sequence = 2))
  layouts <- lapply(keys, function(key) capture_plot_layout(key, p, measurements))
  for (layout in layouts) {
    expect_equal(c(layout$width, layout$height), c(720, 850) / 110)
    expect_identical(layout$profile, "fixed")
    expect_true(layout$matched_pca)
    expect_identical(layout$legend_position, "bottom")
  }
  expect_equal(layouts[[4]]$source, "screen")
  expect_equal(layouts[[3]]$source, "derived")
  measurements$pca_pairs$width <- 0
  expect_equal(capture_plot_layout("pca_biplot", p, measurements)$width, 10)
})

test_that("matched PCA PDF page dimensions do not depend on legend presence", {
  keys <- c("pca_scores", "pca_loadings", "pca_biplot", "pca_pairs")
  plain <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  colored <- plain + ggplot2::aes(colour = factor(cyl))
  directory <- tempfile(); dir.create(directory); on.exit(unlink(directory, recursive = TRUE))
  for (measurement in list(export_geometry(), export_geometry(720, 850, 720, "bottom"))) {
    pages <- lapply(seq_along(keys), function(i) {
      p <- if (i %% 2L) colored else plain
      layout <- capture_plot_layout(keys[i], p, list(pca_loadings = measurement))
      file <- file.path(directory, paste0(keys[i], ".pdf"))
      save_plot_snapshot(file, p, layout)
      pdf_page_geometry(file)
    })
    for (page in pages[-1L]) expect_equal(page$box, pages[[1L]]$box)
    if (measurement$legend_position == "bottom") {
      expect_gt(pages[[1]]$pages, pages[[2]]$pages)
      expect_equal(pages[[1]]$box[4], 850 / 110 * 72, tolerance = .02)
    }
  }
})

test_that("PDF layout uses the screen canvas rather than the surrounding device", {
  p <- ggplot2::ggplot(data.frame(x = c(-100, 100), y = c(-1, 1)), ggplot2::aes(x, y)) +
    ggplot2::geom_point() + ggplot2::coord_equal()
  layout <- capture_plot_layout("pca_scores", p, list(pca_scores = export_geometry()))
  grDevices::pdf(NULL, width = layout$width, height = layout$height)
  screen <- comparison_display_plot(p)
  grDevices::dev.off()
  grDevices::pdf(NULL, width = 20, height = 15)
  on.exit(grDevices::dev.off())
  exported <- plot_display(p, layout$profile, c(layout$width, layout$height))
  before <- ggplot2::ggplot_build(p)
  actual <- ggplot2::ggplot_build(exported)
  expect_equal(actual$layout$panel_params, ggplot2::ggplot_build(screen)$layout$panel_params)
  expect_equal(actual$data, before$data)
  expect_equal(exported$theme$panel.widths, screen$theme$panel.widths)
  expect_equal(exported$theme$panel.heights, screen$theme$panel.heights)
  expect_equal(diff(actual$layout$panel_params[[1]]$x.range), diff(actual$layout$panel_params[[1]]$y.range))
  file <- tempfile(fileext = ".pdf"); on.exit(unlink(file), add = TRUE)
  save_plot_snapshot(file, p, layout)
  info <- pdf_page_geometry(file)
  expect_equal(info$box, c(0, 0, (layout$width + layout$legend_width + layout$gap) * 72, layout$height * 72), tolerance = .02)
  expect_identical(info$pages, 1L)
})

test_that("long legends continue without reducing the analytical canvas", {
  d <- data.frame(x = 1:90, y = sin(1:90), group = paste("Metadata category", 1:90))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = group)) + ggplot2::geom_point()
  layout <- capture_plot_layout("pca_scores", p, list(pca_scores = export_geometry()))
  expect_false(plot_legend_fits(plot_legend_parts(p), layout))
  file <- tempfile(fileext = ".pdf"); on.exit(unlink(file))
  save_plot_snapshot(file, p, layout)
  expect_gt(pdf_page_geometry(file)$pages, 1L)
  expect_equal(pdf_page_geometry(file)$box[4], layout$height * 72, tolerance = .02)
  expect_equal(ggplot2::ggplot_build(plot_display(p, "fixed", c(layout$width, layout$height)))$data,
    ggplot2::ggplot_build(p)$data)
})

plot_export_fixture <- function(data_type = "lipidomics") {
  ids <- c(paste0("S", 1:18), paste0("QC_", 1:3))
  values <- outer(1:12, seq_along(ids), function(feature, sample)
    1e5 + 1e4 * sin(sample * feature) + 1e4 * cos(sample + 2 * feature))
  peak <- data.frame(Lipid = paste0("F", 1:12), values)
  names(peak)[-1] <- ids
  directory <- tempfile(); dir.create(directory); on.exit(unlink(directory, recursive = TRUE))
  utils::write.csv(peak, file.path(directory, "peak.csv"), row.names = FALSE)
  utils::write.csv(data.frame(Acquired_Sample_ID = ids[1:18], Group = rep(c("Control", "Treatment"), 9)),
    file.path(directory, "meta.csv"), row.names = FALSE)
  settings <- default_settings(); settings$orientation <- "lipids_in_rows"; settings$data_type <- data_type
  processed <- process_data(inspect_inputs(file.path(directory, "peak.csv"), file.path(directory, "meta.csv"), settings))
  list(processed = processed, selected = candidate_result(run_comparison(processed), "tsn", "none", "pareto", "QC reviewed."))
}

test_that("all PCA and comparison views reach PDF archives and the portable report unchanged", {
  skip_if_not_installed("png")
  fixture <- plot_export_fixture()
  captured <- new.env(parent = emptyenv())
  shiny::testServer(pca_server, args = list(current_result = function() fixture$selected), {
    session$setInputs(x = "PC1", y = "PC2", color = "Group", color_mode = "categorical", shape = ".Role",
      labels = FALSE, top_n = 4, qc_mode = "exclude", feature_color = "", feature_mode = "categorical", feature_shape = "",
      pairs = c("PC1", "PC2"), biplot_top_n = 4, biplot_multiplier = 1, biplot_labels = FALSE,
      biplot_feature_color = "", biplot_feature_mode = "categorical")
    session$setInputs(loadings_brush_end = list(generation = zoom_generation$loadings,
      brush = list(xmin = -.2, xmax = .2, ymin = -.1, ymax = .1)))
    session$setInputs(`scores_palette-edit` = list(field = "Group", group = "Control",
      palette = "Dark 2", hex = "#4455AA"))
    captured$pca <- pca_snapshot()
    expect_setequal(names(captured$pca$plots), paste0("pca_", c("scores", "loadings", "biplot", "pairs", "scree")))
    expect_equal(captured$pca$zoom$loadings$xlim, c(-.2, .2))
    expect_equal(captured$pca$fit$model$rotation, fit()$model$rotation)
  })
  shiny::testServer(comparison_server, args = list(base_result = function() fixture$processed), {
    session$setInputs(left_method = "tsn", left_scale = "pareto", right_method = "pqn", right_scale = "unit",
      transform = "none", color = "Group", color_mode = "categorical", scope = "all", plot = "density",
      sample = "", feature = "F1", observed = FALSE, compare = 1)
    captured$comparison <- snapshot()
    expect_setequal(names(captured$comparison$plots), c("comparison_left", "comparison_right"))
    expect_identical(captured$comparison$settings$Value[captured$comparison$settings$Field == "diagnostic"], "density")
  })
  result <- apply_comparison_snapshot(apply_pca_snapshot(fixture$selected, captured$pca), captured$comparison)
  measurements <- list(pca_scores = export_geometry(), comparison_left = export_geometry(600, 540, 600, "bottom"),
    density = export_geometry(1200, 800, 1200, "bottom"))
  result <- capture_result_layouts(result, measurements)
  directory <- tempfile(); dir.create(directory); on.exit(unlink(directory, recursive = TRUE))
  write_report_source(result, file.path(directory, "report"))
  report <- readRDS(file.path(directory, "report", "report_data.rds"))
  expect_true(all(c(names(captured$pca$plots), "comparison_left", "comparison_right") %in% report$plots$key))
  expect_equal(report$pca$zoom, captured$pca$zoom)
  colors_setting <- function(settings) jsonlite::fromJSON(settings$Value[settings$Setting == "scores_colors"])
  expect_identical(with(report$pca$plot_settings, Value[Setting == "scores_palette"]), "Dark 2")
  expect_identical(colors_setting(report$pca$plot_settings)$Control, "#4455AA")
  expect_equal(report$comparison_view$settings, captured$comparison$settings)
  for (key in report$plots$key) {
    i <- match(key, report$plots$key)
    dimensions <- dim(png::readPNG(file.path(directory, "report", report$plots$path[i]), native = TRUE))
    layout <- result$plot_layouts[[key]]
    expect_equal(dimensions[2] / dimensions[1], layout$width / layout$height, tolerance = .003)
    expect_equal(report$plots$layout[[i]], layout)
    if (key %in% c("comparison_left", "comparison_right")) {
      expect_lt(max(abs(dimensions - c(layout$height, layout$width) * 300)), 1)
      expect_equal(report$plots$display_width[i], round(layout$width * layout$res))
      legends <- report$plots$legend_paths[[i]]
      expect_gt(length(legends), 0L)
      for (path in legends) {
        legend <- png::readPNG(file.path(directory, "report", path), native = TRUE)
        expect_gte(ncol(legend), floor(2.55 * 300))
      }
    }
  }
  # Compare a report image with the same view rendered using the screen layout.
  key <- "pca_loadings"; layout <- result$plot_layouts[[key]]
  expected <- file.path(directory, "screen.png")
  grDevices::png(expected, width = layout$width, height = layout$height, units = "in", res = layout$res, bg = "white")
  print(comparison_display_plot(captured$pca$plots[[key]]))
  grDevices::dev.off()
  report_image <- png::readPNG(file.path(directory, "report", "figures", paste0(key, ".png")))[, , 1:3]
  screen_image <- png::readPNG(expected)[, , 1:3]
  expect_equal(dim(report_image), dim(screen_image))
  # PNG devices can differ slightly in text antialiasing; layout must agree.
  expect_lt(mean(abs(report_image - screen_image)), .02)
  write_pca_bundle(captured$pca$fit, file.path(directory, "pca"), snapshot = captured$pca, layouts = result$plot_layouts)
  settings <- utils::read.csv(file.path(directory, "pca", "tables", "PCA_plot_settings.csv"))
  expect_identical(with(settings, Value[Setting == "scores_palette"]), "Dark 2")
  expect_identical(colors_setting(settings)$Control, "#4455AA")
  write_results_bundle(result, file.path(directory, "full"))
  for (key in names(captured$pca$plots)) {
    kind <- sub("^pca_", "", key)
    pca_file <- file.path(directory, "pca", "plots", paste0("PCA_", kind, ".pdf"))
    full_file <- file.path(directory, "full", "diagnostic_plots", paste0(key, ".pdf"))
    expect_true(file.exists(pca_file))
    expect_equal(pdf_page_geometry(pca_file), pdf_page_geometry(full_file))
  }
  expect_true(file.exists(file.path(directory, "full", "comparison", "plots", "left_view.pdf")))
  expect_equal(readRDS(file.path(directory, "pca", "model", "PCA_model_and_data.rds"))$model$rotation,
    captured$pca$fit$model$rotation)
})

test_that("browser measurement cache keeps hidden plots and module instances independent", {
  skip_if(!nzchar(Sys.which("node")), "Node is required for the geometry event check")
  result <- system2(Sys.which("node"), test_path("..", "plot-layout.test.cjs"), stdout = TRUE, stderr = TRUE)
  expect_null(attr(result, "status"), info = paste(result, collapse = "\n"))
})

test_that("an unavailable PCA view keeps other plots and its explicit status", {
  values <- outer(seq_len(9), seq_len(4), function(sample, feature) 1000 + sample * feature)
  dimnames(values) <- list(paste0("S", 1:9), paste0("F", 1:4))
  result <- list(normalized_long = matrix_long(values), settings = default_settings(),
    metadata = data.frame(Acquired_Sample_ID = rownames(values)),
    selection = list(method = "tsn", transform = "none", scaling = "pareto", rationale = "Reviewed."))
  shiny::testServer(pca_server, args = list(current_result = function() result), {
    session$setInputs(x = "PC1", y = "", color = ".Role", color_mode = "categorical", shape = ".Role",
      labels = FALSE, top_n = 2, qc_mode = "exclude", feature_color = "", feature_mode = "categorical", feature_shape = "",
      pairs = "PC1", biplot_top_n = 2, biplot_multiplier = 1, biplot_feature_color = "", biplot_feature_mode = "categorical")
    s <- pca_snapshot()
    expect_setequal(names(s$plots), c("pca_scores", "pca_loadings", "pca_scree"))
    expect_setequal(names(s$plot_errors), c("pca_biplot", "pca_pairs"))
    directory <- tempfile(); dir.create(directory); on.exit(unlink(directory, recursive = TRUE))
    write_pca_bundle(s$fit, directory, snapshot = s)
    expect_true(file.exists(file.path(directory, "plots", "PCA_scores.pdf")))
    expect_false(file.exists(file.path(directory, "plots", "PCA_biplot.pdf")))
    expect_identical(readLines(file.path(directory, "PCA_biplot_status.txt")), s$plot_errors$pca_biplot)
  })
})

test_that("report figure helpers retain older snapshots without geometry", {
  environment <- new.env(parent = globalenv())
  sys.source(metlip_processing_resource("reports", "report_helpers.R"), envir = environment)
  old <- list(plots = data.frame(key = "pca_scores", title = "Scores", path = "figures/scores.png"))
  old$plots$legend_paths <- list("figures/legend.png")
  html <- paste(capture.output(environment$report_figures(old, "pca_scores")), collapse = "\n")
  expect_match(html, 'src="figures/scores.png"', fixed = TRUE)
  expect_match(html, 'src="figures/legend.png"', fixed = TRUE)
  expect_false(grepl("--legend-share", html, fixed = TRUE))
})

test_that("report comparisons use paired captions and keep a single available side", {
  helpers <- new.env(parent = globalenv())
  sys.source(metlip_processing_resource("reports", "report_helpers.R"), envir = helpers)
  keys <- c("comparison_left", "comparison_right")
  r <- list(plots = data.frame(key = keys, title = keys, path = paste0(keys, ".png")),
    comparison_view = list(settings = data.frame(
      Field = c("diagnostic", "left_method", "left_scaling", "right_method", "right_scaling", "transform"),
      Value = c("scores", "tsn", "pareto", "pqn", "unit", "log2"))))
  render <- function(r) paste(capture.output(helpers$report_figures(r, keys, comparison = TRUE)), collapse = "\n")
  both <- render(r)
  expect_match(both, 'class="comparison-grid"', fixed = TRUE)
  expect_match(both, 'id="comparison-left">Left · Total sum', fixed = TRUE)
  expect_match(both, 'id="comparison-right">Right · PQN', fixed = TRUE)
  expect_match(both, "PCA scores · Log2 · Pareto", fixed = TRUE)
  expect_match(both, "Figure 1.", fixed = TRUE)
  expect_match(both, "Figure 2.", fixed = TRUE)
  expect_length(regmatches(both, gregexpr("data-enlarge-figure", both, fixed = TRUE))[[1]], 2L)
  r$plots <- r$plots[2, , drop = FALSE]
  r$comparison_view$settings$Value[1] <- "density"
  single <- render(r)
  expect_match(single, "Sample density curves", fixed = TRUE)
  expect_match(single, "comparison_right.png", fixed = TRUE)
  expect_false(grepl("comparison_left|Log2|Unit variance", single))
  r$comparison_view <- NULL
  expect_match(render(r), "Exploratory comparison", fixed = TRUE)
})

test_that("sample and feature palettes follow matching PCA legends in both assays", {
  color_for <- function(plot, group, aesthetic = "colour") {
    scale <- ggplot2::ggplot_build(plot)$plot$scales$get_scales(aesthetic)
    unname(scale$map(group))
  }
  path <- tempfile(fileext = ".csv"); on.exit(unlink(path))
  # F12 has no annotation. The two fields deliberately share a category name.
  utils::write.csv(data.frame(ID = paste0("F", 1:11), Pathway = rep_len(c("A & B", "C"), 11),
    Other = "A & B"), path, row.names = FALSE)
  for (type in c("lipidomics", "metabolomics")) {
    result <- plot_export_fixture(type)$selected
    shiny::testServer(pca_server, args = list(current_result = function() result), {
      session$setInputs(color = "Group", pairs = c("PC1", "PC2"), biplot_top_n = 12,
        `pathways-file_0` = data.frame(name = "pathways.csv", datapath = path), `pathways-key` = "ID",
        feature_color = "Pathway", biplot_feature_color = "Pathway")
      nature <- "ggsci / NPG / nrc"
      expect_identical(scores_palette$selected(), "Dark 2")
      expect_identical(loadings_palette$selected(), nature)
      expect_identical(scores_palette$colors(), pca_palette_colors("Dark 2", c("Control", "Treatment")))
      expect_identical(loadings_palette$colors(), pca_palette_colors(nature, c("A & B", "C")))
      expect_identical(names(scores_palette$colors()), c("Control", "Treatment"))
      expect_identical(names(loadings_palette$colors()), c("A & B", "C"))
      before <- fit()$scores
      session$setInputs(`scores_palette-edit` = list(field = "Group", group = "Control",
        palette = "Dark 2", hex = "#012345"),
        `loadings_palette-edit` = list(field = "Pathway", group = "A & B",
          palette = nature, hex = "#ab34ef"))
      for (kind in c("scores", "pairs", "biplot"))
        expect_identical(color_for(make_plot(kind), "Control"), "#012345")
      expect_identical(color_for(make_plot("loadings"), c("A & B", NA)), c("#AB34EF", "grey65"))
      arrows <- make_plot("biplot")
      expect_identical(color_for(arrows, "A & B", "pathway_colour"), "#AB34EF")
      session$setInputs(biplot_feature_color = "Other")
      expect_false(identical(color_for(make_plot("biplot"), "A & B", "pathway_colour"), "#AB34EF"))
      session$setInputs(color = ".Imputed_fraction", color_mode = "auto")
      expect_null(scores_palette$colors())
      expect_false(ggplot2::ggplot_build(make_plot("scores"))$plot$scales$get_scales("colour")$is_discrete())
      session$setInputs(color_mode = "categorical")
      expect_identical(scores_palette$selected(), "Dark 2")
      expect_true("0" %in% names(scores_palette$colors()))
      session$setInputs(`scores_palette-choose` = list(field = ".Imputed_fraction", palette = nature))
      expect_identical(scores_palette$selected(), nature)
      session$setInputs(color = "Group")
      expect_identical(scores_palette$selected(), "Dark 2")
      expect_identical(scores_palette$colors()[["Control"]], "#012345")
      session$setInputs(color = ".Imputed_fraction")
      expect_identical(scores_palette$selected(), nature)
      expect_identical(fit()$scores, before)
    })
  }
})
