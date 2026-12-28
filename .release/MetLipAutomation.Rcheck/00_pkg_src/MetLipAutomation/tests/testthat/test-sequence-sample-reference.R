test_that("matrix references collapse methods and retain submitted sample order", {
  acquired <- data.frame(
    SubmittedSampleId = c("S03", "S03", "S01", "S01", "S02", "S02"),
    `Acquired Sample ID` = paste0("A", 1:6),
    `Acquired Sample Name` = paste0(rep(c("S03", "S01", "S02"), each = 2), c("_RP", "_HILIC")),
    MS_method = rep(c("RP", "HILIC"), 3),
    Subject = rep(c("Mouse3", "Mouse1", "Mouse2"), each = 2),
    Age = rep(c(12L, 10L, 11L), each = 2),
    check.names = FALSE
  )
  original <- acquired
  reference <- sequence_sample_reference(acquired)

  expect_identical(names(reference), c("SubmittedSampleId", "Subject", "Age"))
  expect_identical(reference$SubmittedSampleId, c("S03", "S01", "S02"))
  expect_identical(reference$Subject, c("Mouse3", "Mouse1", "Mouse2"))
  expect_identical(reference$Age, c(12L, 10L, 11L))
  expect_identical(acquired, original)
})

test_that("reference metadata retains available and differing values", {
  acquired <- data.frame(
    SampleId = c("S01", "S02", "S01", "S02"),
    Notes = c(NA, "First note", "Available note", "Second note"),
    Condition = c("Control", "Treated", "Control", "Treated"),
    Weight = c(NA_real_, 2, 1, 2),
    check.names = FALSE
  )
  reference <- sequence_sample_reference(acquired)
  expect_identical(reference$Notes, c("Available note", "First note | Second note"))
  expect_identical(reference$Condition, c("Control", "Treated"))
  expect_identical(reference$Weight, c(1, 2))
})

test_that("reference handles supported headers, minimal data and empty data", {
  for (id_col in c("Submitted Sample Ids", "SubmittedSampleIds", "SubmittedSampleId", "SampleId")) {
    acquired <- data.frame(id = c("S01", "S01"), check.names = FALSE)
    names(acquired) <- id_col
    acquired[["Acquired Sample ID (blank if new)"]] <- c("A1", "A2")
    acquired[["Acquired_Sample_Name"]] <- c("S01_RP", "S01_HILIC")
    acquired[["MS Method"]] <- c("RP", "HILIC")
    reference <- sequence_sample_reference(acquired)
    expect_identical(names(reference), id_col)
    expect_equal(nrow(reference), 1L)
    expect_equal(nrow(sequence_sample_reference(acquired[FALSE, ])), 0L)
  }
  expect_error(sequence_sample_reference(data.frame(Other = "S01")), "Submitted Sample ID")
})

test_that("matrix selection maps reference rows to all acquisition records", {
  skip_if_not_installed("DT")
  skip_if_not_installed("shinyjs")
  acquired <- data.frame(
    SubmittedSampleId = c("S03", "S03", "S01", "S01", "S02", "S02"),
    `Acquired Sample ID` = paste0("A", 1:6),
    `Acquired Sample Name` = paste0(rep(c("S03", "S01", "S02"), each = 2), c("_RP", "_HILIC")),
    Notes = "", check.names = FALSE
  )
  state <- shiny::reactiveValues(request_id = "project", df_confirmed = acquired)
  mock_session <- shiny::MockShinySession$new()
  messages <- new.env(parent = emptyenv())
  mock_session$sendInputMessage <- function(inputId, message) messages[[inputId]] <- message

  shiny::testServer(sequence_generator_server, args = list(app_state = state), session = mock_session, {
    session$setInputs(data_source = "tas", multi_matrix = TRUE, load_source_btn = 1)
    expect_identical(sample_reference()$SubmittedSampleId, c("S03", "S01", "S02"))
    session$setInputs(reset_selection_btn = 1)
    session$setInputs(reference_table_rows_selected = 2L)
    expect_identical(messages[["new_first_id"]]$value, "S01")
    session$setInputs(reference_table_rows_selected = 3L)
    expect_identical(messages[["new_last_id"]]$value, "S02")
    session$setInputs(new_matrix = "Plasma", new_first_id = "S01", new_last_id = "S02", add_matrix_btn = 1)
    session$setInputs(new_matrix = "Liver", new_first_id = "S03", new_last_id = "S03", add_matrix_btn = 2)
    session$setInputs(validate_btn = 1)
    expect_identical(rv$df_validated$Matrix, c("Liver", "Liver", "Plasma", "Plasma", "Plasma", "Plasma"))
    expect_identical(rv$df_validated$`Acquired Sample ID`, acquired$`Acquired Sample ID`)
    expect_identical(rv$df_validated$MS_method, rep(c("RP", "HILIC"), 3))
    expect_identical(rv$df_source, acquired)
  })
})
