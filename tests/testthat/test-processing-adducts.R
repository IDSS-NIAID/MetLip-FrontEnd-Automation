adduct_fixture <- function(orientation = "lipids_in_rows", delimiter = ",") {
  features <- c("LPC(18:1)+H", "LPC(18:1)+Na", "Chol -H20 +H", "F+H", "F-H",
    "F_1", "d7_SPLASH(18:1)+H", "All_missing+H", "Zero+H", "Other(1)_annotation")
  values <- rep(c("-12.50", "0", "NA", "N/A", "", "1.234567890123456789", "1e-20", " 10.00 "), length.out = 40)
  mat <- matrix(values, nrow = length(features))
  mat[8, ] <- c("NA", "N/A", "", "NA")
  mat[9, ] <- "0"
  if (orientation == "lipids_in_rows") {
    dat <- data.frame(ID = c("Sample Type", features, "batch"),
      rbind(c("Study", "Study", "QC", "Blank"), mat, c("001", "002", "003", "004")),
      check.names = FALSE, stringsAsFactors = FALSE)
    names(dat) <- c("Lipid", " S1 ", " S1 ", "QC_1", "Blank_1")
    positions <- 2:11
  } else {
    dat <- data.frame(batch = c("001", "002", "003", "004"),
      Sample_ID = c(" S1 ", " S1 ", "QC_1", "Blank_1"),
      Sample_Type = c("Study", "Study", "QC", "Blank"), t(mat),
      check.names = FALSE, stringsAsFactors = FALSE)
    names(dat) <- c("batch", "Sample ID", "Sample Type", features)
    positions <- 4:13
  }
  path <- tempfile(fileext = if (delimiter == ",") ".csv" else ".tsv")
  utils::write.table(dat, path, sep = delimiter, quote = TRUE, qmethod = "double", row.names = FALSE)
  settings <- default_settings()
  settings$processing_mode <- "adduct_only"
  list(path = path, data = dat, settings = settings, positions = positions)
}

test_that("shared cleanup preserves legacy rules and collision-safe signal identities", {
  key <- clean_feature_names(c("LPC(18:1)+H", "LPC(18:1)+Na", "Chol-H2O+H",
    "Chol -H20 +H", "F+H", "F-H", "F_1", "Keep", "Other(1)_annotation"))
  expect_identical(key$cleaned, c("LPC(18:1)_1", "LPC(18:1)_2", "Chol_1", "Chol_2",
    "F_2", "F_3", "F_1", "Keep", "Other(1)"))
  expect_identical(key$base[1:2], rep("LPC(18:1)", 2))
  expect_error(clean_feature_names("+H"), "empty lipid name")
})

test_that("adduct-only imports and exports preserve every non-name cell and header", {
  for (orientation in c("lipids_in_rows", "samples_in_rows")) for (delimiter in c(",", "\t")) {
    fixture <- adduct_fixture(orientation, delimiter)
    on.exit(unlink(fixture$path), add = TRUE)
    for (type in c("lipidomics", "metabolomics")) {
      settings <- fixture$settings
      settings$data_type <- type
      # Hidden processing/sample-role settings cannot block or change this path.
      settings$intensity_threshold <- NA_real_
      settings$blank_pattern <- "["
      settings$include_blanks <- NA
      review <- inspect_inputs(fixture$path, settings = settings, notes_path = "/missing/notes.csv")
      expect_identical(review$data, fixture$data)
      expect_identical(review$orientation, orientation)
      expect_equal(review$sample_count, 4)
      expect_equal(nrow(review$name_changes), 10)
      result <- process_data(review)
      expect_identical(dim(result$data), dim(fixture$data))
      expected_names <- c("LPC(18:1)_1", "LPC(18:1)_2", "Chol", "F_2", "F_3", "F_1",
        "d7_SPLASH(18:1)", "All_missing", "Zero", "Other(1)")
      expected <- fixture$data
      if (orientation == "lipids_in_rows") expected[[1]][fixture$positions] <- expected_names else
        names(expected)[fixture$positions] <- expected_names
      expect_identical(result$data, expected)
      expect_identical(review$data, fixture$data) # Running must not mutate the review.
      for (format in c("csv", "tsv")) {
        saved <- tempfile()
        on.exit(unlink(saved), add = TRUE)
        write_adduct_table(result, saved, format)
        roundtrip <- utils::read.table(saved, header = TRUE, sep = if (format == "csv") "," else "\t",
          colClasses = "character", check.names = FALSE, na.strings = character(),
          comment.char = "", quote = "\"", row.names = NULL)
        expect_identical(roundtrip, expected)
      }
      expect_identical(adduct_download_name(result, "csv", "ML 123"),
        paste0("ML_123_", tools::file_path_sans_ext(basename(fixture$path)), "_no_adducts.csv"))
    }
  }
})

test_that("adduct-only validation handles layouts and single samples without exclusions", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  settings <- default_settings()
  settings$processing_mode <- "adduct_only"
  writeLines(c("Unknown,S1", "F+H,-1.00"), path)
  expect_error(inspect_adduct_inputs(path, settings), "orientation")
  settings$orientation <- "lipids_in_rows"
  result <- strip_adduct_data(inspect_adduct_inputs(path, settings))
  expect_identical(result$data[[1]], "F")
  expect_identical(result$data[[2]], "-1.00")
  writeLines(c("Lipid,S1", "+H,0"), path)
  expect_error(inspect_adduct_inputs(path, settings), "empty lipid name")
  writeLines(c("Lipid,S1", ",0"), path)
  expect_error(inspect_adduct_inputs(path, settings), "missing feature identifiers")
  writeLines(c("Lipid,S1", "F+H,1,2"), path)
  expect_error(inspect_adduct_inputs(path, settings), "inconsistent field counts")
  writeLines(c("Lipid,Sample ID", "F+H,S1"), path)
  settings$orientation <- "auto"
  expect_error(inspect_adduct_inputs(path, settings), "orientation")
  writeLines(c("Custom ID,F+H", "S1,NA"), path)
  settings$sample_name_column <- "Custom ID"
  result <- strip_adduct_data(inspect_adduct_inputs(path, settings))
  expect_identical(names(result$data), c("Custom ID", "F"))
  expect_identical(result$data[[2]], "NA")
  writeLines(c("Sample ID,Metabolite,Value", "S1,F+H,1"), path)
  expect_error(inspect_adduct_inputs(path, settings), "long format")
})

test_that("adduct-only Shiny flow needs no metadata or downstream analysis", {
  fixture <- adduct_fixture()
  on.exit(unlink(fixture$path))
  upload <- function(path) data.frame(name = basename(path), size = file.info(path)$size,
    type = "text/csv", datapath = path)
  forbidden <- function(...) stop("Unexpected analysis call")
  local_mocked_bindings(inspect_inputs = forbidden, process_data = forbidden,
    run_comparison = forbidden, prepared_selection = forbidden, fit_lipid_pca = forbidden)
  visibility <- new.env(parent = emptyenv())
  visibility$tabs <- list()
  visibility$selected <- NULL
  mock <- shiny::MockShinySession$new()
  mock$sendChangeTabVisibility <- function(inputId, target, type) visibility$tabs[[target]] <- type
  mock$sendInputMessage <- function(inputId, message) {
    if (grepl("(^|-)tabs$", inputId)) visibility$selected <- message$value
  }
  shiny::testServer(metlip_processing_server, session = mock, {
    session$setInputs(processing_mode = "adduct_only", data_type = "metabolomics",
      peak_file = upload(fixture$path), orientation = "auto", data_delim = "auto")
    session$setInputs(run = 1)
    expect_match(notice()$text, "Review inputs")
    session$setInputs(inspect = 1)
    expect_identical(current_adduct_review()$data, fixture$data)
    expect_null(reviewed())
    session$setInputs(run = 2)
    expect_match(notice()$text, "cleanup complete")
    expect_equal(nrow(current_adduct_result()$data), nrow(fixture$data))
    expect_identical(visibility$selected, "results")
    expect_identical(visibility$tabs$compare, "hide")
    expect_identical(visibility$tabs$plots, "hide")
    expect_identical(visibility$tabs$pca, "hide")
    expect_false(pca_ready())
    expect_error(base_result(), class = "shiny.silent.error")
    expect_null(result())
    expect_error(comparison$comparison(), class = "shiny.silent.error")
    expect_null(output$report_setup_status)
    expect_match(output$results_panel$html, "Raw data without adducts")
    expect_false(grepl("Complete archive|Quarto|Normalized", output$results_panel$html))
    saved <- utils::read.csv(output$download_adduct_csv, colClasses = "character",
      check.names = FALSE, na.strings = character())
    expect_identical(saved, current_adduct_result()$data)

    before <- adduct_result()
    sig <- signature()
    session$setInputs(threshold = NA, presence = 0, impute = 1, include_blanks = TRUE,
      blank_pattern = "[", qc_pattern = "[", meta_file = upload("/missing/metadata.csv"),
      metadata_column = "missing", meta_sheet = "missing", meta_delim = "bad",
      direct_method = "tsn", direct_transform = "log2", direct_scale = "unit",
      project_title = "Ignored report", author = "Ignored author", metlip_id = "ML123")
    expect_identical(signature(), sig)
    expect_identical(adduct_result(), before)
    session$setInputs(sample_column = "Lipid")
    expect_null(adduct_result())
    expect_null(adduct_review())
    session$setInputs(orientation = "lipids_in_rows", inspect = 2, run = 3)
    expect_false(is.null(adduct_result()))
    session$setInputs(data_delim = ",")
    expect_null(adduct_result())
    session$setInputs(inspect = 3, run = 4)
    expect_false(is.null(adduct_result()))
    session$setInputs(processing_mode = "skip")
    session$flushReact()
    expect_null(adduct_result())
    expect_error(current_adduct_result(), class = "shiny.silent.error")
    expect_identical(visibility$tabs$compare, "show")
    expect_identical(visibility$tabs$plots, "show")
    session$setInputs(processing_mode = "process")
    expect_null(result())
    session$setInputs(processing_mode = "adduct_only")
    expect_null(adduct_review())
    expect_null(adduct_result())
  })
})
