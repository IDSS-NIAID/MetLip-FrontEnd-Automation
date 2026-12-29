test_that("lipidomics starts with Pareto on the left and Z-scaling on the right", {
  ui <- htmltools::tagQuery(comparison_ui("compare"))
  choices <- c("Z-scaling (unit variance)" = "unit", "Pareto" = "pareto",
    "Center only" = "none", "None — no centering or scaling" = "as_is")
  selections <- c("compare-left_scale" = "pareto", "compare-right_scale" = "unit")
  for (id in names(selections)) {
    actual <- ui$find(paste0("#", id))$selectedTags()
    expected <- shiny::selectInput(id, NULL, choices, selected = selections[[id]])
    expect_identical(as.character(actual),
      as.character(htmltools::tagQuery(expected)$find("select")$selectedTags()))
  }
})

test_that("data-type defaults require confirmation and commit the matching PCA workflow", {
  ids <- c(paste0("S", 1:9), paste0("QC_", 1:3))
  values <- outer(1:16, seq_along(ids), function(feature, sample)
    1e5 + 1000 * feature^2 + 500 * sample^2 + 2e4 * sin(feature * sample))
  peak <- data.frame(Lipid = paste0("F", 1:16), values)
  names(peak)[-1] <- ids
  peak_path <- tempfile(fileext = ".csv")
  meta_path <- tempfile(fileext = ".csv")
  on.exit(unlink(c(peak_path, meta_path)))
  utils::write.csv(peak, peak_path, row.names = FALSE)
  utils::write.csv(data.frame(Acquired_Sample_ID = ids[1:9]), meta_path, row.names = FALSE)
  settings <- default_settings()
  settings$orientation <- "lipids_in_rows"
  result <- process_data(inspect_inputs(peak_path, meta_path, settings))

  for (data_type in c("metabolomics", "lipidomics")) {
    result$data_type <- result$settings$data_type <- data_type
    expected_scale <- if (data_type == "metabolomics") "unit" else "pareto"
    defaults <- comparison_defaults(data_type)
    expect_identical(defaults$left_method, "tsn")
    expect_identical(defaults$left_scale, expected_scale)
    expect_identical(defaults$right_method, if (data_type == "lipidomics") "pqn" else "tsn")
    expect_identical(defaults$right_scale, "unit")
    expect_identical(defaults$selected_method, "tsn")
    expect_identical(defaults$selected_scale, expected_scale)
    base <- shiny::reactiveVal(result)
    modal <- NULL
    updates <- new.env(parent = emptyenv())
    updates$ids <- character()
    mock <- shiny::MockShinySession$new()
    mock$sendInputMessage <- function(inputId, message) updates$ids <- c(updates$ids, inputId)
    mock$sendModal <- function(type, message) {
      if (type == "show") modal <<- message$html else modal <<- NULL
    }
    shiny::testServer(comparison_server, args = list(base_result = base), session = mock, {
      session$setInputs(selected_method = "tsn", selected_scale = expected_scale,
        left_method = defaults$left_method, left_scale = defaults$left_scale,
        right_method = defaults$right_method, right_scale = defaults$right_scale,
        transform = "none", color = ".Role", color_mode = "auto", scope = "all", plot = "scores",
        sample = "", feature = "F1", observed = FALSE, rationale = "")
      session$setInputs(compare = 1)
      session$setInputs(commit = 1)
      expect_null(committed())
      expect_null(pending_commit())
      expect_null(modal)

      session$setInputs(rationale = "Reviewed QC evidence and preprocessing assumptions.", commit = 2)
      expect_null(committed())
      expect_identical(pending_commit()$method, "tsn")
      expect_identical(pending_commit()$scaling, expected_scale)
      expect_match(modal, data_type, fixed = TRUE)
      expect_match(modal, "Total sum", fixed = TRUE)
      expect_match(modal, scaling_labels[[expected_scale]], fixed = TRUE)
      session$setInputs(cancel_commit = 1)
      expect_null(modal)
      expect_null(pending_commit())
      expect_null(committed())

      # The confirmation is shown only once during this processing run.
      session$setInputs(commit = 3)
      expect_null(modal)
      expect_identical(selected()$selection$method, "tsn")
      expect_identical(selected()$selection$scaling, expected_scale)
      expect_identical(selected()$selected_pca$settings$normalization, "tsn")
      expect_identical(selected()$selected_pca$settings$scaling, expected_scale)

      # A new processing run restores confirmation; Proceed commits the pair.
      next_result <- result
      next_result$completed_at <- "Second processing run"
      base(next_result)
      session$flushReact()
      session$setInputs(compare = 2, commit = 4)
      expect_null(committed())
      expect_false(is.null(modal))
      session$setInputs(confirm_commit = 1)
      expect_null(modal)
      expect_identical(selected()$selection$method, "tsn")
      expect_identical(selected()$selection$scaling, expected_scale)

      # Explicit alternative choices survive recalculation, including None/None.
      next_result$completed_at <- "Third processing run"
      base(next_result)
      session$flushReact()
      updates$ids <- character()
      session$setInputs(selected_method = "none", selected_scale = "as_is", compare = 3)
      expect_false(any(grepl("(^|-)(selected_method|selected_scale)$", updates$ids)))
      expect_identical(input$selected_method, "none")
      expect_identical(input$selected_scale, "as_is")
      session$setInputs(commit = 5)
      expect_null(modal)
      expect_false(defaults_warning_shown())
      expect_identical(selected()$selection$method, "none")
      expect_identical(selected()$selection$scaling, "as_is")
    })
  }
})
