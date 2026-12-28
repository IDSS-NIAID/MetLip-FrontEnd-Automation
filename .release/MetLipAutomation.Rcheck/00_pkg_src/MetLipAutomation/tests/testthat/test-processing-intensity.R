test_that("empirical retention matches direct counts, including ties and missing values", {
  values <- c(0, 5000, 6000, 7500, 7500, 10000, 10000, 20000, NA, NaN)
  index <- intensity_retention_index(values)
  cutoffs <- c(1, 5000, 6250, 7500, 7500.01, 9999.99, 10000, 10000.01, 20000, 20001)
  actual <- intensity_retention(index, cutoffs)
  direct <- vapply(cutoffs, function(x) sum(values >= x, na.rm = TRUE), numeric(1))
  expect_equal(actual$retained, direct)
  expect_equal(actual$total, rep(8, length(cutoffs)))
  expect_equal(actual$percent, direct / 8 * 100)
  expect_equal(actual$percent, 100 * (1 - vapply(cutoffs,
    function(x) sum(values < x, na.rm = TRUE), numeric(1)) / 8))
  expect_equal(intensity_retention(rep(7500, 4), c(7500, 7501))$retained, c(4, 0))
  expect_equal(intensity_retention(numeric(), 1)$retained, 0)
})

test_that("pipeline caches only eligible study observations before filtering", {
  peak <- data.frame(Lipid = c("L1", "L2", "L3", "L4", "d7_SPLASH_standard"),
    S1 = c(5000, 7500, 10000, NA, 999999),
    S2 = c(6000, 7500, 10000, 20000, 999999),
    S3 = c(11000, 12000, 13000, 14000, 999999),
    QC_1 = rep(123456, 5), Blank_1 = rep(654321, 5),
    Unmatched = rep(888888, 5))
  metadata <- data.frame(Acquired_Sample_ID = c("S1", "S2", "S3"))
  peak_path <- tempfile(fileext = ".csv")
  meta_path <- tempfile(fileext = ".csv")
  on.exit(unlink(c(peak_path, meta_path)))
  utils::write.csv(peak, peak_path, row.names = FALSE, na = "NA")
  utils::write.csv(metadata, meta_path, row.names = FALSE)
  settings <- default_settings()
  settings$orientation <- "lipids_in_rows"
  result <- process_data(inspect_inputs(peak_path, meta_path, settings), exclude_unmatched = TRUE)
  expected <- c(5000, 7500, 10000, 6000, 7500, 10000, 20000, 11000, 12000, 13000, 14000)
  expect_equal(result$intensity_index, sort(expected))
  # Low-detection L1/L2 are still represented in this diagnostic.
  expect_lt(nrow(result$normalized_wide), 4)
  plot <- result$plots$intensity_threshold_sensitivity
  expect_equal(plot$data$retained, vapply(plot$data$cutoff,
    function(x) sum(expected >= x), numeric(1)))
  expect_identical(plot$labels$y, "Observed measurements retained (%)")
  expect_identical(plot$layers[[1]]$geom_params$direction, "vh")
  expect_equal(plot$layers[[3]]$data$percent, 100 * 7 / 11)
  expect_equal(plot$layers[[4]]$data$label, "Selected cutoff 10,000 \u00b7 63.6% retained")
})

test_that("hover uses log coordinates and the exact displayed cutoff for counts", {
  values <- intensity_retention_index(c(5000, 7500, 7500, 10000, NA))
  hover <- list(x = 7500, log = list(x = 10),
    domain = list(left = 3, right = 6, bottom = 0, top = 100),
    range = list(left = 100, right = 700, bottom = 500, top = 100),
    img_css_ratio = list(x = 2, y = 2))
  html <- as.character(intensity_hover_ui(values, hover))
  expect_match(html, "7,500", fixed = TRUE)
  expect_match(html, "75.0%", fixed = TRUE)
  expect_match(html, "3 out of 4 observed measurements", fixed = TRUE)
  expect_match(html, "top:100.00px", fixed = TRUE)
  hover$x <- log10(7500)
  hover$log <- NULL
  expect_identical(as.character(intensity_hover_ui(values, hover)), html)
  hover$x <- log10(7500.001)
  expect_match(as.character(intensity_hover_ui(values, hover)), "1 out of 4", fixed = TRUE)
  expect_null(intensity_hover_ui(values, NULL))

  # Preserve a selected fractional cutoff beyond the normal mouse-label
  # precision, so equality still agrees with the persistent annotation.
  selected <- 12345.67890123
  hover$log <- list(x = 10)
  hover$x <- 10^log10(selected)
  html <- as.character(intensity_hover_ui(sort(c(selected, selected, 20000)), hover, selected))
  expect_match(html, format_intensity_cutoff(selected), fixed = TRUE)
  expect_match(html, "3 out of 3", fixed = TRUE)
})
