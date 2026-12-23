test_that("Stitching standardizes the acquired-ID metadata header without changing IDs", {
  paths <- vapply(seq_len(3), function(i) tempfile(fileext = c(".csv", ".txt", ".xlsx")[i]), character(1))
  on.exit(unlink(paths))
  d <- data.frame(`Acquired Sample Name` = c("Method A sample", "Method B sample"),
    `Acquired Sample ID (blank if new)` = c("0001", "0002"),
    `Submitted Sample ID` = c("S1", "S1"), check.names = FALSE)
  utils::write.csv(d, paths[1], row.names = FALSE)
  utils::write.table(d, paths[2], sep = "\t", row.names = FALSE)
  writexl::write_xlsx(list(Metadata = d), paths[3])
  for (path in paths) {
    actual <- stitch_read_metadata_table(path, basename(path))
    expect_identical(names(actual), c("Acquired Sample Name", "Acquired Sample ID", "Submitted Sample ID"))
    expect_identical(actual[["Acquired Sample ID"]], c("0001", "0002"))
  }
  # A second acquired-ID column must not be silently overwritten.
  d[["Acquired Sample ID"]] <- c("other1", "other2")
  utils::write.csv(d, paths[1], row.names = FALSE)
  expect_error(stitch_read_metadata_table(paths[1], basename(paths[1])), "unique after standardizing")
})

test_that("CSV, TXT and Excel peak imports preserve occurrences and annotations", {
  directory <- tempfile(); dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  d <- data.frame(Compound = c("Sample Type", "batch", "PC(34:1)+H", "Chol-H20+H"),
    c("Study", "01", "25000", "NA"), c("QC", "02", "30000", "-2.5"),
    check.names = FALSE)
  names(d) <- c("Compound", "0001", "0001")
  utils::write.csv(d, file.path(directory, "peak.csv"), row.names = FALSE, na = "")
  utils::write.table(d, file.path(directory, "peak.txt"), sep = "\t", row.names = FALSE, quote = TRUE)
  # Different sheet contents prove selection is honored, not just accepted.
  writexl::write_xlsx(list(Other = data.frame(Compound = "Wrong", S1 = 1), Raw = d),
    file.path(directory, "peak.xlsx"))
  reference <- stitch_read_peak(file.path(directory, "peak.csv"), "auto")
  for (extension in c("txt", "xlsx")) {
    path <- file.path(directory, paste0("peak.", extension))
    # Shiny stores uploads under an extensionless temporary filename.
    uploaded <- tempfile(tmpdir = directory)
    file.copy(path, uploaded)
    actual <- stitch_read_peak(uploaded, "auto", name = paste0("PEAK.", toupper(extension)), sheet = "Raw")
    expect_identical(actual$x, reference$x)
    expect_identical(actual$features, c("PC(34:1)+H", "Chol-H20+H"))
    expect_identical(actual$samples$Input_ID, c("0001", "0001"))
    expect_identical(actual$samples$Data_batch, c("01", "02"))
    expect_identical(actual$import$Orientation, "features")
  }
})

test_that("sample-row uploads auto-detect or explicitly select the sample-ID column", {
  directory <- tempfile(); dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  d <- data.frame(batch = c("01", "02"), `Acquired Sample ID` = c("0001", "0002"),
    `F+H` = c("10", "20"), `Sample Type` = c("Study", "Study"), check.names = FALSE)
  for (extension in c("csv", "txt", "xlsx")) {
    path <- file.path(directory, paste0("peak.", extension))
    if (extension == "xlsx") writexl::write_xlsx(d, path) else
      utils::write.table(d, path, sep = if (extension == "txt") "\t" else ",", row.names = FALSE)
    peak <- stitch_read_peak(path, "auto")
    expect_identical(peak$samples$Input_ID, c("0001", "0002"))
    expect_identical(peak$samples$Data_batch, c("01", "02"))
    expect_identical(peak$features, "F+H")
    expect_equal(unname(peak$x), matrix(c(10, 20), 1))
  }
  names(d)[2] <- "Custom ID"
  path <- file.path(directory, "custom.csv"); utils::write.csv(d, path, row.names = FALSE)
  peak <- stitch_read_peak(path, "auto", sample_column = "Custom ID")
  expect_identical(peak$samples$Input_ID, c("0001", "0002"))
  expect_identical(peak$import$Sample_ID_column, "Custom ID")
  expect_error(stitch_read_peak(path, "samples", sample_column = "Unknown"), "exactly one")
})

test_that("SciexOS feature-row orientation tolerates optional Sample Type annotation rows", {
  directory <- tempfile(); dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  d <- data.frame(`Sample Name` = c("Sample Type", "F1", "F2"),
    A1 = c("Unknown", "10000", "20000"), A2 = c("QC", "30000", "40000"), check.names = FALSE)
  for (has_type in c(TRUE, FALSE)) {
    actual <- if (has_type) d else d[-1, , drop = FALSE]
    for (extension in c("csv", "txt", "xlsx")) {
      path <- file.path(directory, paste0("peak.", extension))
      if (extension == "xlsx") writexl::write_xlsx(actual, path) else
        utils::write.table(actual, path, sep = if (extension == "txt") "\t" else ",", row.names = FALSE)
      peak <- stitch_read_peak(path, "auto", metadata_ids = c("A1", "A2"))
      expect_identical(peak$import$Orientation, "features")
      expect_identical(peak$features, c("F1", "F2"))
      expect_identical(peak$samples$Input_ID, c("A1", "A2"))
      expect_equal(unname(peak$x), matrix(c(10000, 20000, 30000, 40000), 2))
    }
  }
  # An annotation row is useful evidence even before metadata IDs match.
  expect_identical(stitch_peak_layout(d, "auto")$orientation, "features")
  samples <- data.frame(`Sample Name` = c("A1", "A2"), `Sample Type` = c("Unknown", "QC"),
    F1 = c(10000, 30000), check.names = FALSE)
  expect_identical(stitch_peak_layout(samples, "auto", c("A1", "A2"))$orientation, "samples")
})

test_that("ambiguous, malformed and long uploads require correction", {
  path <- tempfile(fileext = ".txt"); on.exit(unlink(path))
  writeLines(c("Unknown,A,B", "X,10,20"), path)
  expect_error(stitch_read_peak(path, "auto"), "orientation")
  # Metadata IDs can identify either orientation without relying on dimensions.
  expect_equal(stitch_read_peak(path, "auto", metadata_ids = c("A", "B"))$features, "X")
  expect_error(stitch_read_peak(path, "auto", metadata_ids = c("X", "A")), "orientation")
  writeLines(c("Compound,S1", "F,not detected"), path)
  expect_error(stitch_read_peak(path), "Invalid peak-area")
  writeLines(c("Compound,S1", "F,1,2"), path)
  expect_error(stitch_read_peak(path), "inconsistent field counts")
  writeLines(c("Sample ID,Compound,Peak Area", "S1,F,12"), path)
  expect_error(stitch_read_peak(path, "auto"), "long format")
  expect_error(stitch_read_peak(path, name = "unsupported.pdf"), "must be a CSV")
})

test_that("TBL adduct cleanup and TCM annotation cleanup are independent of file format", {
  directory <- tempfile(); dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  ids <- c("A1", "A2", "A3")
  metadata <- data.frame(MLA = ids, MLS = paste0("S", 1:3))
  features <- list(TBL = c("PC(34:1)+H", "Chol-H20+H", "F+Na", "F+H", "d7_SPLASH+H"),
    TCMU = c("Lactate_1", "Lactate_2", "Succinate_pos", "Rejected", "d7_SPLASH"))
  notes <- file.path(directory, "notes.csv")
  utils::write.csv(data.frame(Metabolite = features$TCMU, Present = c("Y", "Y", "Y", "N", "Y")), notes, row.names = FALSE)
  for (method in names(features)) for (extension in c("csv", "txt", "xlsx")) {
    d <- data.frame(Compound = features[[method]], A1 = c(20000, 40000, 30000, 35000, 50000),
      A2 = c(21000, 41000, 31000, 36000, 51000), A3 = c(22000, 42000, 32000, 37000, 52000))
    path <- file.path(directory, paste0(method, ".", extension))
    if (extension == "xlsx") writexl::write_xlsx(d, path) else
      utils::write.table(d, path, sep = if (extension == "txt") "\t" else ",", row.names = FALSE)
    review <- stitch_review_dataset(stitch_read_peak(path, "auto"), metadata, "MLA", "MLS", method)
    review <- stitch_resolve_acquisitions(review, review$samples)
    prepared <- stitch_preprocess(review, metadata$MLS, list(annotation = method == "TCMU"),
      if (method == "TCMU") notes else NULL)
    expect_identical(rownames(prepared$x), if (method == "TBL") c("PC(34:1)", "Chol", "F_1", "F_2") else c("Lactate", "Succinate"))
    if (method == "TCMU") expect_equal(unname(prepared$x["Lactate", ]), c(40000, 41000, 42000))
    # Prepared-data mode bypasses all name cleanup and standard removal.
    unchanged <- stitch_preprocess(review, metadata$MLS, list(prepared = TRUE))
    expect_identical(rownames(unchanged$x), features[[method]])
    expect_equal(unname(unchanged$x), unname(as.matrix(d[-1])))
  }
})

test_that("Excel peak-sheet controls are independent of metadata and invalidate review", {
  directory <- tempfile(); dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  path <- file.path(directory, "peak.xlsx"); meta <- file.path(directory, "metadata.csv")
  d <- data.frame(Compound = c("F1", "F2"), A1 = c(20000, 30000), A2 = c(40000, 50000), A3 = c(60000, 70000))
  writexl::write_xlsx(list(First = transform(d, A1 = A1 * 2), Raw = d), path)
  utils::write.csv(data.frame(MLA = paste0("A", 1:3), MLS = paste0("S", 1:3)), meta, row.names = FALSE)
  shiny::testServer(stitching_server, {
    session$setInputs(shared_metadata = list(name = "metadata.csv", datapath = meta),
      `a-peak` = list(name = "peak.xlsx", datapath = path), `b-peak` = list(name = "peak.xlsx", datapath = path),
      `a-peak_sheet` = "Raw", `b-peak_sheet` = "First", `a-method` = "TBL", `b-method` = "LM",
      `a-id_column` = "MLA", `a-mls_column` = "MLS", `b-id_column` = "MLA", `b-mls_column` = "MLS",
      blank = "^Blank", qc = "^QC")
    session$setInputs(confirm_metadata = 1)
    session$setInputs(review_a = 1)
    session$setInputs(apply_review = 1)
    session$setInputs(review_b = 1)
    expect_length(state$review, 2)
    expect_equal(unname(state$review[[1]]$peak$x[1, 1]), 20000)
    expect_equal(unname(state$review[[2]]$peak$x[1, 1]), 40000)
    expect_identical(state$review[[1]]$provenance$Sheet, c("Raw", ""))
    session$setInputs(`a-peak_sheet` = "First")
    expect_null(state$review[[1]])
    expect_false(any(state$confirmed))
    session$setInputs(review_a = 2)
    expect_equal(unname(state$review[[1]]$peak$x[1, 1]), 40000)
  })
})

test_that("text uploads render acquisition review with repeated submitted IDs", {
  peak <- tempfile(fileext = ".txt"); meta <- tempfile(fileext = ".csv")
  on.exit(unlink(c(peak, meta)))
  writeLines(c("Compound\tA1\tA2\tA3", "F1\t20000\t30000\t40000"), peak)
  utils::write.csv(data.frame(MLA = paste0("A", 1:3), MLS = c("S1", "S1", "S2")),
    meta, row.names = FALSE)
  shiny::testServer(stitching_server, {
    session$setInputs(shared_metadata = list(name = "metadata.csv", datapath = meta),
      `a-peak` = list(name = "peak.txt", datapath = peak),
      `b-peak` = list(name = "peak.txt", datapath = peak),
      `a-method` = "TBL", `b-method` = "LM",
      `a-id_column` = "MLA", `a-mls_column` = "MLS",
      `b-id_column` = "MLA", `b-mls_column` = "MLS",
      blank = "^Blank", qc = "^QC")
    session$setInputs(confirm_metadata = 1)
    session$setInputs(review_a = 1)
    expect_length(state$review, 2)
    # Force the UI output: reviewing state alone does not exercise rendering.
    html <- output$acquisition_review$html
    expect_match(html, "TBL acquisitions", fixed = TRUE)
    expect_false(grepl("LM acquisitions", html, fixed = TRUE))
    expect_match(html, "Multiple-acquisition MLS groups", fixed = TRUE)
    expect_match(html, "Multiple acquisitions for MLS", fixed = TRUE)
    session$setInputs(decision_1_1_1 = "keep", decision_1_1_2 = "exclude")
    session$setInputs(apply_review = 1)
    session$setInputs(review_b = 1)
    expect_match(output$acquisition_review$html, "LM acquisitions", fixed = TRUE)
  })
})

test_that("SciexOS LM text exports automatically drop the leading UNKNOWN record and transpose", {
  path <- tempfile(fileext = ".txt"); on.exit(unlink(path))
  header <- "Sample Name\tSample Type\tbatch\tPGE2-H\tLTB4+H\tAll_missing"
  for (marker in c("UNKNOWN", "UNKOWN")) {
    writeLines(c(header, paste(rep(marker, 6), collapse = "\t"),
      "0001\tUnknown\t01\t12345.678901\tN/A\tN/A",
      "0002\tUnknown\t01\t-2.5\t1.2e5\tN/A (not found)",
      "0002\tUnknown\t02\t0\tN/A (not detected)\tN/A",
      "QC_1\tQuality Control\t02\t50000\t60000\tN/A",
      "Blank_1\tBlank\t02\t1\t2\tN/A"), path)
    peak <- stitch_read_peak(path, "auto")
    expect_identical(peak$samples$Input_ID, c("0001", "0002", "0002", "QC_1", "Blank_1"))
    expect_identical(peak$samples$Position, 2:6)
    expect_identical(peak$samples$Data_batch, c("01", "01", "02", "02", "02"))
    expect_identical(peak$features, c("PGE2-H", "LTB4+H", "All_missing"))
    expect_equal(unname(peak$x[1, 1:3]), c(12345.678901, -2.5, 0))
    expect_true(is.na(peak$x[2, 1]))
    expect_true(is.na(peak$x[2, 3]))
    expect_true(all(is.na(peak$x[3, ])))
    expect_identical(peak$import$Removed_data_rows, 1L)
    expect_equal(peak$import$Missing_measurements, 7)
    expect_identical(peak$import$Orientation, "samples")
    # A duplicate acquisition remains a separate occurrence for review.
    review <- stitch_review_dataset(peak, data.frame(MLA = c("0001", "0002"), MLS = c("S1", "S2")), "MLA", "MLS", "LM")
    expect_identical(review$samples$Role, c("Study", "Study", "Study", "QC", "Blank"))
    expect_identical(review$samples$Decision, c("keep", "review", "review", "exclude", "exclude"))
  }
})

test_that("SciexOS detection never blindly discards the first genuine acquisition", {
  path <- tempfile(fileext = ".txt"); on.exit(unlink(path))
  writeLines(c("Sample Name\tSample Type\tPGE2-H\tLTB4+H",
    "Unknown\tUnknown\t20000\t30000", "A2\tUnknown\tN/A\tN/A"), path)
  peak <- stitch_read_peak(path, "auto")
  expect_identical(peak$samples$Input_ID, c("Unknown", "A2"))
  expect_identical(peak$samples$Position, 1:2)
  expect_length(peak$import$Removed_data_rows, 0)
  expect_equal(unname(peak$x[, 1]), c(20000, 30000))
  expect_true(all(is.na(peak$x[, 2])))
  # An UNKNOWN cell inside a real sample record is an error, not a dropped row.
  writeLines(c("Sample Name\tSample Type\tPGE2-H", "A1\tUnknown\tUNKNOWN"), path)
  expect_error(stitch_read_peak(path, "auto"), "Invalid peak-area")
})

test_that("Stitching embeds supplied all-missing and adduct cleanup without changing Processing", {
  path <- tempfile(fileext = ".txt"); on.exit(unlink(path))
  writeLines(c("Sample Name\tSample Type\tF+H\tF+Na\tChol-H20+H\td7_SPLASH+H\tZeros+H",
    paste(rep("UNKNOWN", 7), collapse = "\t"),
    "A1\tUnknown\tN/A\t20000\t30000\t40000\t0",
    "A2\tUnknown\tN/A\t21000\t31000\t41000\t0",
    "A3\tUnknown\tN/A\t22000\t32000\t42000\t0"), path)
  peak <- stitch_read_peak(path, "auto")
  metadata <- data.frame(MLA = paste0("A", 1:3), MLS = paste0("S", 1:3))
  review <- stitch_review_dataset(peak, metadata, "MLA", "MLS", "LM")
  review <- stitch_resolve_acquisitions(review, review$samples)
  result <- stitch_preprocess(review, metadata$MLS,
    list(intensity = FALSE, missing_filter = FALSE, impute = FALSE))
  expect_identical(rownames(result$x), c("F", "Chol"))
  expect_equal(unname(result$x["F", ]), c(20000, 21000, 22000))
  expect_identical(result$removed_na$Compound, "F+H")
  expect_true(all(is.na(result$removed_na[-1])))
  expect_identical(result$cleanup_exclusions$Compound, c("d7_SPLASH+H", "F+H"))
  expect_false("Zeros+H" %in% result$cleanup_exclusions$Compound)
  expect_true("Zeros" %in% result$feature_audit$Feature)
  expect_equal(result$audit$Features[result$audit$Stage == "All-missing features removed"], 3)
  tables <- stitch_export_tables(list(final = stitch_bind(result, result, rep(1, 3)),
    overrides = character(), preprocessing = list(result), final_pca = list(error = "Not requested")))
  expect_identical(tables$method_1_removed_NA_metab_list, result$removed_na)
  expect_identical(tables$method_1_cleanup_exclusions, result$cleanup_exclusions)
  # Structural import coercion still applies, while prepared-mode feature values
  # and names (including standards and all-missing rows) remain untouched.
  supplied <- stitch_preprocess(review, metadata$MLS, list(prepared = TRUE))
  expect_identical(rownames(supplied$x), peak$features)
  expect_length(supplied$cleanup_exclusions$Compound, 0)
  expect_equal(unname(supplied$x), unname(peak$x))
})
