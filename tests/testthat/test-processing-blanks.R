blank_review_fixture <- function() {
  ids <- c(paste0("S", 1:4), paste0("QC_", 1:3), "Blank_1", "Blank_2")
  values <- outer(1:6, seq_along(ids), function(feature, sample)
    5e4 + 1000 * feature^2 + 500 * sample^2 + 1e4 * sin(feature * sample))
  # This feature passes 50% detection in studies, but fails when blanks join.
  values[6, ] <- c(20000, 25000, 0, 0, 30000, 40000, 50000, 0, 0)
  values[2, 8] <- 0
  peak <- data.frame(Lipid = paste0("F", 1:6), values, check.names = FALSE)
  names(peak)[-1] <- ids
  directory <- tempfile("blank-review-")
  dir.create(directory)
  peak_path <- file.path(directory, "peak.csv")
  meta_path <- file.path(directory, "meta.csv")
  utils::write.csv(peak, peak_path, row.names = FALSE)
  utils::write.csv(data.frame(Acquired_Sample_ID = ids[1:4]), meta_path, row.names = FALSE)
  settings <- default_settings()
  settings$orientation <- "lipids_in_rows"
  list(directory = directory, peak = peak_path, meta = meta_path, settings = settings,
    study = ids[1:4], qc = ids[5:7], blanks = ids[8:9])
}

test_that("blank inclusion follows the selected processing scope through PCA and exports", {
  fixture <- blank_review_fixture()
  on.exit(unlink(fixture$directory, recursive = TRUE))
  expect_false(default_settings()$include_blanks)
  for (invalid in list(NA, NULL, "TRUE", 1, c(TRUE, FALSE))) {
    settings <- fixture$settings
    settings["include_blanks"] <- list(invalid)
    expect_error(validate_settings(settings), "Include blanks must be TRUE or FALSE", fixed = TRUE)
  }
  for (type in c("lipidomics", "metabolomics")) for (include in c(FALSE, TRUE)) {
    settings <- fixture$settings
    settings$data_type <- type
    settings$include_blanks <- include
    review <- inspect_inputs(fixture$peak, fixture$meta, settings)
    expect_length(review$unmatched_study_samples, 0)
    result <- process_data(review)
    expected <- c(fixture$study, if (include) fixture$blanks)
    expect_setequal(unique(result$imputed$Acquired_Sample_ID), expected)
    expect_identical("F6" %in% result$normalized_wide$Lipid, !include)
    expect_identical(result$settings$include_blanks, include)
    expect_equal(length(result$intensity_index), 6 * length(expected))
    comparison <- run_comparison(result)
    expect_setequal(comparison$input$qc, fixture$qc)
    expect_equal(comparison$scorecard$QC_used, rep(3, 4))
    for (method in names(normalization_labels)) {
      selected <- candidate_result(comparison, method, "none", "as_is", "Reviewed")
      expect_setequal(names(selected$normalized_wide)[-1], expected)
      for (mode in c("exclude", "project", "include")) {
        fit <- fit_lipid_pca(selected, transform = "none", scaling = "as_is", qc_mode = mode)
        expect_setequal(rownames(fit$analysis_matrix), c(expected, if (mode == "include") fixture$qc))
        expect_setequal(fit$metadata[[1]][fit$metadata$.Role == "Blank"], if (include) fixture$blanks else character())
        expect_equal(fit$settings$study_samples, 4)
        expect_equal(fit$settings$blank_samples, if (include) 2 else 0)
      }
    }
    selected$selected_pca <- fit
    export <- file.path(fixture$directory, paste(type, include, sep = "-"))
    write_result_tables_bundle(selected, export)
    saved <- utils::read.csv(file.path(export, "processed_data", "processed_pqn_wide.csv"), check.names = FALSE)
    expect_setequal(names(saved)[-1], expected)
    saved_settings <- utils::read.csv(file.path(export, "run_details", "upstream_processing_settings.csv"))
    expect_identical(saved_settings$Value[saved_settings$Setting == "include_blanks"], as.character(include))
    expect_true(any(grepl(if (include) "Blanks are included" else "Blanks are excluded",
      readLines(file.path(export, "TABLES_README.txt")), fixed = TRUE)))
  }
})

test_that("prepared blanks retain supplied values and obey the no-imputation rule", {
  fixture <- blank_review_fixture()
  on.exit(unlink(fixture$directory, recursive = TRUE))
  settings <- fixture$settings
  settings$processing_mode <- "skip"
  for (include in c(FALSE, TRUE)) {
    settings$include_blanks <- include
    review <- inspect_inputs(fixture$peak, fixture$meta, settings)
    review$data$Blank_1[1] <- "-12"
    result <- prepared_selection(process_data(review))
    expected <- c(fixture$study, if (include) fixture$blanks)
    expect_setequal(names(result$normalized_wide)[-1], expected)
    fit <- fit_lipid_pca(result, transform = "none", scaling = "as_is")
    expect_setequal(fit$metadata[[1]][fit$metadata$.Role == "Blank"], if (include) fixture$blanks else character())
    if (include) {
      expect_equal(result$normalized_wide$Blank_1[1:2], c(-12, 0))
      expect_match(prepared_selection(process_data(review), "tsn")$analysis_error, "strictly positive")
    }
    review$data$Blank_1[1] <- "NA"
    incomplete <- prepared_selection(process_data(review))
    if (include) expect_error(fit_lipid_pca(incomplete, transform = "none", scaling = "as_is"), "complete finite matrix") else
      expect_no_error(fit_lipid_pca(incomplete, transform = "none", scaling = "as_is"))
  }
})

test_that("changing blank inclusion retains review decisions and requires refreshed results", {
  fixture <- blank_review_fixture()
  on.exit(unlink(fixture$directory, recursive = TRUE))
  peak <- utils::read.csv(fixture$peak, check.names = FALSE)
  peak$Unmatched <- peak$S1
  utils::write.csv(peak, fixture$peak, row.names = FALSE)
  upload <- function(path) data.frame(name = basename(path), size = file.info(path)$size,
    type = "text/csv", datapath = path)
  for (mode in c("process", "skip")) shiny::testServer(metlip_processing_server, {
    session$setInputs(data_type = "lipidomics", processing_mode = mode,
      peak_file = upload(fixture$peak), meta_file = upload(fixture$meta),
      metadata_column = "Acquired_Sample_ID", data_delim = "auto", meta_delim = "auto",
      orientation = "lipids_in_rows", blank_pattern = fixture$settings$blank_pattern,
      qc_pattern = fixture$settings$qc_pattern, threshold = 10000, presence = 50, impute = 20,
      density_alpha = .15, density_sample_width = .5, density_mean_width = 1.3,
      include_blanks = FALSE)
    session$setInputs(inspect = 1, approve_exclusions = 1)
    expect_true(review_ready())
    expect_identical(approved_signature(), approval_key())
    reviewed_before <- reviewed()
    session$setInputs(run = 1)
    expect_false(is.null(base_result()))
    expect_false(base_result()$settings$include_blanks)
    expect_identical(base_result()$app_version, as.character(utils::packageVersion("MetLipAutomation")))
    session$setInputs(include_blanks = TRUE)
    expect_null(result())
    expect_true(review_ready())
    expect_identical(reviewed(), reviewed_before)
    expect_identical(approved_signature(), approval_key())
    expect_false(pca_ready())
    session$setInputs(run = 2)
    expect_true(base_result()$settings$include_blanks)
    actual <- if (mode == "skip") rownames(base_result()$supplied_study) else unique(base_result()$imputed$Acquired_Sample_ID)
    expect_setequal(actual, c(fixture$study, fixture$blanks))
    session$setInputs(include_blanks = FALSE, run = 3)
    expect_false(base_result()$settings$include_blanks)
    actual <- if (mode == "skip") rownames(base_result()$supplied_study) else unique(base_result()$imputed$Acquired_Sample_ID)
    expect_setequal(actual, fixture$study)
  })
})
