processing_report_helpers <- function() {
  helpers <- new.env(parent = globalenv())
  sys.source(metlip_processing_resource("reports", "report_helpers.R"), envir = helpers)
  helpers
}

test_that("workflow decisions use the committed choices and preserve the rationale as text", {
  helpers <- processing_report_helpers()
  settings <- default_settings()
  settings$include_blanks <- TRUE
  settings$min_presence <- 0.65
  r <- list(settings = report_setting_values(settings), excluded_samples = c("A", "B"),
    selection = settings_table(list(method = "pqn", transform = "log2", scaling = "pareto",
      rationale = "RSD < 25%\nCheck A & B <script>")),
    comparison_view = list(settings = data.frame(Field = "left_method", Value = "tsn")),
    evaluation_context = comparison_config(rsd_limit = 25, detection = 0.9, min_qc = 4L),
    pca = list(settings = report_setting_values(list(qc_mode = "exclude"))))
  table <- helpers$report_workflow_choices(r)
  choices <- setNames(table[[2]], table[[1]])
  expect_identical(choices[["Include blanks"]], "Yes")
  expect_identical(choices[["Unmatched samples excluded"]], "A; B")
  expect_identical(choices[["Minimum detection"]], "65%")
  expect_identical(choices[["Imputation fraction of feature minimum"]], "20%")
  expect_identical(choices[["Sample normalization"]], "PQN")
  expect_identical(choices[["PQN reference population"]], "Study samples and included blanks")
  expect_identical(choices[["Minimum QC detection"]], "90%")
  expect_identical(choices[["Minimum observed QCs per feature"]], "4")
  expect_identical(choices[["QC RSD threshold"]], "25%")
  expect_identical(choices[["PCA transformation"]], "Log2")
  expect_identical(choices[["PCA centering and scaling"]], "Pareto")
  expect_identical(choices[["PCA QC handling"]], "Exclude QCs")
  html <- paste(capture.output(helpers$report_workflow(r)), collapse = "\n")
  expect_match(html, "RSD &lt; 25%\nCheck A &amp; B &lt;script&gt;", fixed = TRUE)
})

test_that("prepared reports omit inactive settings and preserve the QC choice after failed PCA", {
  helpers <- processing_report_helpers()
  r <- list(processing_skipped = TRUE, settings = report_setting_values(list(processing_mode = "skip")),
    selection = settings_table(list(method = "none", transform = "none", scaling = "as_is")),
    pca = report_pca_snapshot(list(selected_pca = simpleError("Incomplete data"),
      pca_snapshot = list(qc_mode = "include"))))
  expect_false(r$pca$available)
  choices <- helpers$report_workflow_choices(r)
  expect_false(any(grepl("detection|threshold|imputation|PQN", choices[[1]], ignore.case = TRUE)))
  expect_true("Include eligible QCs" %in% choices[[2]])
  expect_true("None — no centering or scaling" %in% choices[[2]])
})

test_that("older report snapshots retain projection mode without inferring missing choices", {
  helpers <- processing_report_helpers()
  r <- list(pca = list(settings = report_setting_values(list(qc_mode = "project"))),
    evaluation_settings = settings_table(list(detection = 0.72)))
  table <- helpers$report_workflow_choices(r)
  choices <- setNames(table[[2]], table[[1]])
  expect_identical(choices[["Include blanks"]], "Not recorded")
  expect_identical(choices[["Minimum QC detection"]], "72%")
  expect_identical(choices[["PCA QC handling"]], "Project eligible QCs onto the study fit")
  expect_identical(choices[["Sample normalization"]], "Not recorded")
})
