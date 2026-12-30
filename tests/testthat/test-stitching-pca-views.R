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

test_that("report selection retains candidate measurements and emits PCA plots", {
  skip_if_not_installed("knitr")
  f <- stitch_view_fixture()
  r <- list(title = "PCA report", author = "Test", committed_at = "Recorded", route = "handle",
    selection_mode = "manual", reference = "TCMU", second = "SCFA", handle = "Outside top three",
    classes = character(), transform = "none", scaling = "unit", overlap = "B", color = "", shape = "",
    metadata = f$metadata, preprocessing = list(), ranking = data.frame(), evidence = data.frame(),
    final = list(x = matrix(1, 4, 15)), final_pca = list(error = "Final PCA must not be used for handle plots"),
    diagnostic_pca = f$pca,
    pca_views = lapply(1:3, function(i) list(rank = i, handle = paste0("H", i), pca = f$pca)))
  folder <- tempfile(); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  previous_format <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = previous_format), add = TRUE)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "html")
  previous_chunks <- knitr::opts_chunk$get()
  on.exit(knitr::opts_chunk$set(previous_chunks), add = TRUE)
  knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE)
  for (mode in c("manual", "auto")) {
    r$selection_mode <- mode
    snapshot <- stitch_report_snapshot(r)
    count <- if (mode == "manual") 1L else 3L
    labels <- vapply(snapshot$views, `[[`, character(1), "label")
    expect_identical(labels, if (mode == "manual") "Final selected result" else paste0("Rank ", 1:3, ": H", 1:3))
    for (view in snapshot$views) {
      expect_equal(nrow(view$loadings), nrow(f$pca$features))
      expect_identical(view$loadings$Method, f$pca$features$Method)
      expect_equal(as.matrix(view$scores[, view$pcs]), f$pca$model$x[, view$pcs], ignore_attr = TRUE)
    }
    qmd <- file.path(folder, paste0(mode, ".qmd"))
    md <- file.path(folder, paste0(mode, ".md"))
    stitch_write_qmd(r, qmd, snapshot)
    # Reproduce metadata from newer knitr that older Quarto forwards as a cell
    # wrapper. Wrapped rank headings otherwise disappear from HTML tabsets.
    source <- readLines(qmd, warn = FALSE)
    source <- sub("^```\\{r(.*)\\}$", "```{r\\1, original.code='compatibility regression'}", source)
    writeLines(source, qmd)
    withr::with_dir(folder, knitr::knit(qmd, output = md, quiet = TRUE, envir = new.env(parent = globalenv())))
    text <- paste(readLines(md, warn = FALSE), collapse = "\n")
    # Two pairs plots, two 2D plots and a scree plot, plus two 3D widgets per handle.
    expect_length(regmatches(text, gregexpr("!\\[", text))[[1]], 5L * count)
    expect_length(regmatches(text, gregexpr('class="plotly html-widget', text, fixed = TRUE))[[1]], 2L * count)
    expect_false(grepl("Error in|Final PCA must not|At least two PCs|At least three PCs", text))
    # Set this to the Quarto CLI path to verify the final HTML, where the
    # compatibility bug occurs (plain knitr output still contains the plots).
    quarto_cli <- Sys.getenv("METLIP_STITCHING_TEST_QUARTO", unset = "")
    if (nzchar(quarto_cli)) {
      output <- system2(quarto_cli, c("render", shQuote(qmd), "--to", "html"), stdout = TRUE, stderr = TRUE)
      status <- attr(output, "status") %||% 0L
      expect_equal(status, 0L, info = paste(output, collapse = "\n"))
      if (status == 0L) {
        skip_if_not_installed("xml2")
        html <- xml2::read_html(sub("[.]qmd$", ".html", qmd))
        sections <- xml2::xml_find_all(html, '//section[contains(@id,"pca")]')
        expect_length(sections, 3L)
        expect_identical(vapply(sections, function(section) length(xml2::xml_find_all(section, './/img')), integer(1)),
          c(2L, 0L, 3L) * count)
        expect_length(xml2::xml_find_all(html, '//div[contains(@class,"plotly html-widget")]'), 2L * count)
      }
    }
  }
})

test_that("report images include every ranked view with scores and loadings at 300 dpi", {
  f <- stitch_view_fixture()
  settings <- list(metadata = f$metadata, color = "Group", shape = "Group", palette = "Dark 2",
    axes = c("PC3", "PC1"))
  views <- lapply(seq_len(3), function(i) stitch_report_view(f$pca, settings, paste0("Rank ", i, ": H/", i)))
  # Invalid and low-dimensional views should be explained rather than plotted.
  views <- c(views, list(list(label = "Failed fit", error = "PCA unavailable"),
    list(label = "One PC", pcs = "PC1")))
  folder <- tempfile(); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  notes <- stitch_write_report_images(list(views = views), folder)
  expected <- unlist(lapply(seq_len(3), function(i) paste0(sprintf("%02d_rank_%d_h_%d_", i, i, i),
    c("pairs_scores", "pairs_loadings", "2d_scores", "2d_loadings"), ".jpg")))
  expect_setequal(list.files(folder), expected)
  expect_length(notes, 5)
  expect_match(notes[4], "Failed fit: images unavailable - PCA unavailable", fixed = TRUE)
  expect_match(notes[5], "At least two PCs contributing 5% each are required.", fixed = TRUE)
  for (name in expected) {
    path <- file.path(folder, name)
    expect_gt(file.info(path)$size, 0)
    header <- readBin(path, "raw", n = 1024)
    expect_identical(as.integer(header[1:2]), c(255L, 216L))
    jfif <- grepRaw(charToRaw("JFIF"), header, fixed = TRUE)[1]
    expect_false(is.na(jfif))
    if (is.na(jfif)) next
    # JFIF density unit 1 is dots per inch, followed by two big-endian densities.
    expect_identical(as.integer(header[jfif + 7L]), 1L)
    density <- as.integer(header[jfif + 8:11])
    expect_identical(c(256L * density[1] + density[2], 256L * density[3] + density[4]), c(300L, 300L))
  }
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
  expect_setequal(colors, unname(palette))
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

test_that("Stitching palettes stay consistent across PCA views and extend beyond eight groups", {
  f <- stitch_view_fixture()
  choices <- stitch_palette_choices()
  expect_true("Dark 2" %in% choices)
  fish <- unname(choices[grepl("^fishualize /", choices)][1])
  expect_false(is.na(fish))
  for (palette in c("Dark 2", fish)) {
    for (n in c(2L, 12L)) {
      f$metadata$Group <- paste0("Group", rep(seq_len(n), length.out = nrow(f$metadata)))
      groups <- sort(unique(f$metadata$Group))
      expected <- stitch_palette_colors(palette, groups)
      expect_length(unique(expected), n)
      pairs <- stitch_pca_pairs(f$pca, f$metadata, "scores", "Group", palette)
      two <- stitch_pca_plots(f$pca, f$metadata, "Group", palette = palette)
      expect_identical(ggplot2::ggplot_build(pairs[1, 2])$data[[1]]$colour,
        ggplot2::ggplot_build(two$scores)$data[[1]]$colour)
      three <- plotly::plotly_build(stitch_pca_3d(f$pca, f$metadata, c("PC1", "PC2", "PC3"),
        "scores", "Group", palette = palette))
      for (trace in three$x$data) {
        expect_identical(unname(trace$marker$color)[1], unname(plotly::toRGB(expected[[trace$name]]))[1])
      }
      loading <- stitch_loading_palette(f$pca)
      expect_identical(loading, c(TCMU = "dodgerblue", SCFA = "goldenrod"))
      expect_setequal(ggplot2::ggplot_build(two$loadings)$data[[1]]$colour, unname(loading))
      loading_pairs <- stitch_pca_pairs(f$pca, f$metadata, "loadings", palette = palette)
      expect_setequal(ggplot2::ggplot_build(loading_pairs[1, 2])$data[[1]]$colour, unname(loading))
      expect_setequal(ggplot2::ggplot_build(loading_pairs[1, 1])$data[[1]]$fill, unname(loading))
      three_loadings <- plotly::plotly_build(stitch_pca_3d(f$pca, f$metadata, c("PC1", "PC2", "PC3"), "loadings", palette = palette))
      for (trace in three_loadings$x$data)
        expect_identical(unname(trace$marker$color)[1], unname(plotly::toRGB(loading[[trace$name]]))[1])
    }
  }
  expect_identical(unname(stitch_palette_colors("Dark 2", letters[1:8])), toupper(unname(grDevices::palette.colors(8, "Dark 2"))))
  expect_identical(unname(stitch_palette_colors("Dark 2", letters[1:12])), grDevices::hcl.colors(12, "Dark 3"))
  only_b <- f$pca
  only_b$features <- only_b$features[only_b$features$Dataset == "B", ]
  expect_identical(stitch_loading_palette(only_b)[["SCFA"]], stitch_loading_palette(f$pca)[["SCFA"]])
})

test_that("continuous PCA colors and missing metadata render in each view", {
  f <- stitch_view_fixture()
  f$metadata$Value <- seq_len(nrow(f$metadata))
  f$metadata$Value[1] <- NA_real_
  pairs <- stitch_pca_pairs(f$pca, f$metadata, "scores", "Value")
  expect_s3_class(ggplot2::ggplot_build(pairs[1, 1]), "ggplot_built")
  two <- stitch_pca_plots(f$pca, f$metadata, "Value")
  expect_true(two$scores$scales$get_scales("colour")$is_discrete() == FALSE)
  three <- plotly::plotly_build(stitch_pca_3d(f$pca, f$metadata, c("PC1", "PC2", "PC3"), "scores", "Value"))
  expect_true(any(vapply(three$x$data, function(z) identical(z$name, "Missing"), logical(1))))
})
