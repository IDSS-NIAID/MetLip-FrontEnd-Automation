stitch_hover_assessment <- function() list(route = "handle", optimal = "H1",
  ranking = data.frame(Handle = c("H1", "H2"), Overall_score = c(1, 2)),
  evidence = data.frame(Handle = c("H1", "H1", "H2"), Compound = c("<Metabolite&1>", "M2", "M3"),
    Agreement_score = c(1, 2, 3), Angle_error = c(.1, .2, .3), Distance_error = c(.4, .5, .6)))

test_that("larger agreement points and hover targets share deterministic coordinates", {
  assessment <- stitch_hover_assessment()
  withr::local_seed(42); before <- .Random.seed
  points <- stitch_agreement_points(assessment)
  expect_identical(.Random.seed, before)
  expect_identical(points, stitch_agreement_points(assessment))
  expect_identical(points$Agreement_score, assessment$evidence$Agreement_score)
  plotted <- ggplot2::ggplot_build(stitch_diagnostic_plots(assessment)$agreement)$data[[2]]
  expect_equal(plotted$x, points$Plot_x)
  expect_equal(plotted$y, points$Plot_y)
  expect_true(all(plotted$size >= 3))
  plots <- stitch_diagnostic_plots(assessment)
  expect_identical(plots$agreement$labels$x, "Agreement score")
  expect_identical(plots$ranking$labels$x, "Overall score")
  expect_null(plots$agreement$labels$caption)
  expect_null(plots$ranking$labels$caption)
})

test_that("agreement hover identifies the metabolite and all agreement components", {
  points <- stitch_agreement_points(stitch_hover_assessment())
  hover <- list(x = points$Plot_x[1], y = points$Plot_y[1],
    coords_css = list(x = points$Plot_x[1] * 100, y = 500 - points$Plot_y[1] * 500 / 3),
    domain = list(left = 0, right = 5, bottom = 0, top = 3),
    range = list(left = 0, right = 500, bottom = 500, top = 0),
    img_css_ratio = list(x = 1, y = 1), log = list(x = NULL, y = NULL))
  hover$coords_img <- hover$coords_css
  html <- gsub("[[:space:]]+", " ", as.character(stitch_agreement_hover_ui(points, hover)))
  expect_match(html, "&lt;Metabolite&amp;1&gt;", fixed = TRUE)
  expect_match(html, "Candidate handle: H1", fixed = TRUE)
  expect_match(html, "Agreement score: 1", fixed = TRUE)
  expect_match(html, "Angle error: 0.1", fixed = TRUE)
  expect_match(html, "Length error: 0.4", fixed = TRUE)
  retina <- hover
  retina$range <- lapply(retina$range, function(x) x * 2)
  retina$coords_img <- lapply(retina$coords_img, function(x) x * 2)
  retina$img_css_ratio <- list(x = 2, y = 2)
  expect_identical(gsub("[[:space:]]+", " ", as.character(stitch_agreement_hover_ui(points, retina))), html)
  expect_null(stitch_agreement_hover_ui(points, NULL))
  expect_null(stitch_agreement_hover_ui(points, list(coords_css = list(x = 1, y = 1))))
  hover$x <- 4.5; hover$coords_css$x <- hover$coords_img$x <- 450
  expect_null(stitch_agreement_hover_ui(points, hover))
})
