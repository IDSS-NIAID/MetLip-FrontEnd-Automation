test_that("Processing recognizes QC prefixes and delimited QC labels during input review", {
  qc <- c("QC", "QC_1", "QC_001", "qc_2_batch_0003", "QC_batch_0001",
    "QC1", "QC-1", "Pooled_QC", "QC_pool", "Sample_QC_1", "QC-01-Chloroform",
    "QCChloroform", "qcPoolA", "Pooled_qc")
  study <- c("S1", "StudyQC1", "Sample_QControl", "SEQUENCEQCX")
  blanks <- c("Blank_1", "blank_0_batch_0001")
  ids <- c(study, blanks, qc)
  peak_path <- tempfile(fileext = ".csv")
  meta_path <- tempfile(fileext = ".csv")
  on.exit(unlink(c(peak_path, meta_path)))
  utils::write.csv(data.frame(Acquired_Sample_ID = study), meta_path, row.names = FALSE)

  for (type in c("lipidomics", "metabolomics")) {
    settings <- default_settings()
    settings$data_type <- type
    if (type == "lipidomics") {
      peak <- data.frame(Lipid = "F1", matrix(20000, 1, length(ids)))
      names(peak)[-1] <- ids
    } else {
      peak <- data.frame(Acquired_Sample_ID = ids, F1 = 20000)
    }
    utils::write.csv(peak, peak_path, row.names = FALSE)
    review <- inspect_inputs(peak_path, meta_path, settings)
    expect_identical(review$qc_sample_ids, qc)
    expect_identical(review$study_sample_ids, study)
    expect_identical(review$blank_sample_ids, blanks)
    expect_length(review$unmatched_study_samples, 0)
  }
})

test_that("the dashboard uses the shared default and custom QC patterns replace it", {
  ui <- htmltools::tagQuery(metlip_processing_ui("process"))
  field <- ui$find("#process-qc_pattern")$selectedTags()[[1]]
  expect_identical(field$attribs$value, default_settings()$qc_pattern)

  settings <- default_settings()
  settings$qc_pattern <- "^Pool_[0-9]+$"
  review <- suppressMessages(finalize_input_review(list(settings = settings,
    data = data.frame(Lipid = "F1", QC1 = 20000, pool_1 = 20000, Blank_1 = 20000),
    metadata = data.frame(Acquired_Sample_ID = "QC1"))))
  expect_identical(review$qc_sample_ids, "pool_1")
  expect_identical(review$study_sample_ids, "QC1")
  expect_identical(review$blank_sample_ids, "Blank_1")
})
