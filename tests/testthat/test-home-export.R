test_that("palette colours come from fishualize", {
  expect_length(home_palette_colors(HOME_DEFAULT_PALETTE, 0), 0L)

  colors <- home_palette_colors(HOME_DEFAULT_PALETTE, 5)
  expect_equal(
    colors,
    toupper(substr(fishualize::fish(5, option = HOME_DEFAULT_PALETTE), 1, 7))
  )
  expect_match(colors, "^#[0-9A-F]{6}$", all = TRUE)
})

test_that("the palette selector lists named fishualize palettes", {
  choices <- home_palette_choices()
  expect_true(HOME_DEFAULT_PALETTE %in% choices)
  expect_true(all(choices %in% as.character(fishualize::fish_palettes())))
  expect_false(anyNA(names(choices)))
})

test_that("the complete plot uses the chosen palette", {
  skip_if_not_installed("plotly")
  r <- home_sample_requests()$requests
  other <- as.character(fishualize::fish_palettes())[2]

  built <- plotly::plotly_build(home_complete_plot(r, palette = other))$x$data[[1]]
  expect_equal(as.character(built$marker$colors),
               home_palette_colors(other, length(built$values)))
})

test_that("export file names include the period only for period-dependent plots", {
  expect_equal(home_period_label("2026"), "FY2026")
  expect_equal(home_period_label("all"), "all_years")
  expect_equal(home_period_label(""), "all_years")
  expect_equal(home_period_label(NULL), "all_years")

  expect_equal(home_export_filename("complete", "FY2026"),
               "project_analytics_complete_requests_FY2026.html")
  expect_equal(home_export_filename("ic", "all_years"),
               "project_analytics_requests_by_institute_or_center_all_years.html")
  expect_equal(home_export_filename("status", "FY2026"),
               "project_analytics_active_requests_by_stage.html")
  expect_equal(home_export_filename("github", "FY2026"),
               "project_analytics_repository_activity.html")
})

test_that("every plot has a label and a file name", {
  expect_setequal(names(home_plot_labels), names(home_export_slugs))
})

test_that("a plot is saved as a standalone HTML file", {
  skip_if_not_installed("plotly")
  skip_if_not_installed("htmlwidgets")
  skip_if_not(home_export_available(), "pandoc is not available")

  r <- home_sample_requests()$requests
  file <- withr::local_tempfile(fileext = ".html")
  home_save_plot(home_complete_plot(r), file, "Complete requests")

  expect_true(file.exists(file))
  expect_gt(file.size(file), 10000)
  expect_match(paste(readLines(file, n = 40, warn = FALSE), collapse = "\n"), "Complete requests")
})

test_that("the Home tab has the title, palette, export and download controls", {
  html <- as.character(home_ui("home"))

  expect_match(html, "Project Analytics", fixed = TRUE)
  expect_match(html, 'id="home-palette"', fixed = TRUE)
  expect_match(html, 'id="home-export_open"', fixed = TRUE)
  for (button in c("status", "complete", "ic", "github")) {
    expect_match(html, paste0('id="home-download_', button, '"'), fixed = TRUE)
  }
})

test_that("the lab photo is found by name, and the section uses the chosen title and caption", {
  photo <- home_lab_photo_file()
  expect_true(is.null(photo) ||
    grepl("^MetLipGroupPhoto_Fall_2026\\.(jpe?g|png|webp)$", photo, ignore.case = TRUE))

  expect_equal(HOME_LAB_PHOTO_TITLE, "MetLip Group Fall '26")
  expect_equal(HOME_LAB_PHOTO_CAPTION, "Bitterroot Brewing")

  if (!is.null(photo)) {
    html <- as.character(home_ui("home"))
    expect_match(html, HOME_LAB_PHOTO_TITLE, fixed = TRUE)
    expect_match(html, "<figcaption>Bitterroot Brewing</figcaption>", fixed = TRUE)
    expect_match(html, photo, fixed = TRUE)
  }
})
