pca_commit_fixture <- function() {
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
  processed <- process_data(inspect_inputs(peak_path, meta_path, settings))
  settings$processing_mode <- "skip"
  prepared <- process_data(inspect_inputs(peak_path, meta_path, settings))
  list(processed = processed, prepared = prepared)
}

test_that("final PCA excludes QCs by default and exports only the chosen fitted samples", {
  expect_identical(pca_qc_choices, c("Exclude QCs" = "exclude", "Include QCs" = "include"))
  fixture <- pca_commit_fixture()
  chosen <- candidate_result(run_comparison(fixture$processed), "tsn", "none", "pareto", "Reviewed.")
  expect_identical(selected_diagnostics(chosen)$selected_pca$settings$qc_mode, "exclude")
  shiny::testServer(pca_server, args = list(current_result = function() chosen), {
    expect_identical(fit()$settings$qc_mode, "exclude")
    for (mode in c("include", "exclude")) {
      session$setInputs(qc_mode = mode)
      ids <- c(paste0("S", 1:9), if (mode == "include") paste0("QC_", 1:3))
      tables <- result_table_catalog(apply_pca_snapshot(chosen, pca_snapshot()))
      settings <- tables$pca_settings$data
      expect_identical(settings$Value[settings$Setting == "qc_mode"], mode)
      expect_setequal(tables$analysis_matrix$data$Acquired_Sample_ID, ids)
      expect_setequal(tables$pca_scores$data$Acquired_Sample_ID, ids)
      expect_equal(nrow(tables$qc_analysis_matrix$data), 0L)
    }
  })
  chosen$qc_normalized[1, 1] <- NA_real_
  shiny::testServer(pca_server, args = list(current_result = function() chosen), {
    session$setInputs(qc_mode = "include")
    expect_s3_class(pca_snapshot()$fit, "error")
    expect_identical(pca_snapshot()$qc_mode, "include")
  })
  shiny::testServer(comparison_server, args = list(base_result = function() fixture$processed), {
    session$setInputs(left_method = "tsn", left_scale = "pareto", right_method = "pqn", right_scale = "unit",
      transform = "none", color = ".Role", color_mode = "categorical", scope = "all", plot = "scores",
      sample = "", feature = "F1", observed = FALSE, compare = 1)
    expect_identical(left_fit()$settings$projected_qcs, 3L)
    expect_identical(right_fit()$settings$projected_qcs, 3L)
  })
})

test_that("PCA tab requires a current committed rationale and re-locks on changes", {
  fixture <- pca_commit_fixture()
  messages <- new.env(parent = emptyenv())
  messages$visibility <- character()
  messages$tab <- NULL
  messages$pathways <- 0L
  mock <- shiny::MockShinySession$new()
  mock$sendChangeTabVisibility <- function(inputId, target, type) {
    if (target == "pca") messages$visibility <- c(messages$visibility, type)
  }
  mock$sendInputMessage <- function(inputId, message) {
    if (grepl("(^|-)tabs$", inputId)) messages$tab <- message$value
  }
  mock$sendCustomMessage <- function(type, message) {
    if (type == "metlip-processing-pathways") messages$pathways <- messages$pathways + 1L
  }
  shiny::testServer(metlip_processing_server, session = mock, {
    session$setInputs(data_type = "lipidomics", processing_mode = "process", tabs = "pca",
      `compare-selected_method` = "tsn", `compare-selected_scale` = "pareto",
      `compare-left_method` = "tsn", `compare-left_scale` = "pareto",
      `compare-right_method` = "pqn", `compare-right_scale` = "pareto",
      `compare-transform` = "none", `compare-color` = ".Role", `compare-color_mode` = "auto",
      `compare-scope` = "all", `compare-plot` = "scores", `compare-sample` = "",
      `compare-feature` = "F1", `compare-observed` = FALSE, `compare-rationale` = "")
    session$flushReact()
    expect_false(pca_ready())
    expect_identical(tail(messages$visibility, 1), "hide")
    expect_identical(messages$tab, "review")

    r <- fixture$processed
    r$signature <- signature()
    r$review_revision <- review_revision()
    result(r)
    session$setInputs(tabs = "compare", `compare-compare` = 1)
    expect_false(pca_ready())
    expect_false(is.null(comparison$comparison()))
    session$setInputs(`compare-rationale` = "   ", `compare-commit` = 1)
    expect_false(pca_ready())
    session$setInputs(`compare-rationale` = "QC evidence reviewed.")
    expect_false(pca_ready())
    session$setInputs(`compare-commit` = 2)
    expect_false(pca_ready()) # Default confirmation is still pending.
    session$setInputs(`compare-cancel_commit` = 1)
    expect_false(pca_ready())
    session$setInputs(open_pathways = 1)
    expect_identical(messages$pathways, 0L)
    session$setInputs(`compare-commit` = 3)
    session$flushReact()
    expect_true(pca_ready())
    expect_identical(tail(messages$visibility, 1), "show")
    session$setInputs(open_pathways = 2)
    expect_identical(messages$pathways, 1L)

    session$setInputs(tabs = "pca", `compare-rationale` = "")
    session$flushReact()
    expect_false(pca_ready())
    expect_identical(tail(messages$visibility, 1), "hide")
    expect_identical(messages$tab, "compare")
    expect_null(attr(export_current_pca, "snapshot")())
    session$setInputs(`compare-rationale` = "Updated QC interpretation.", `compare-commit` = 4)
    expect_true(pca_ready())
    session$setInputs(`compare-selected_scale` = "unit")
    expect_false(pca_ready())
    session$setInputs(`compare-commit` = 5)
    expect_true(pca_ready())
    session$setInputs(`compare-compare` = 2)
    expect_false(pca_ready())
    session$setInputs(data_type = "metabolomics")
    expect_false(pca_ready())
    expect_identical(messages$tab, "review")

    # Prepared data bypasses comparison and unlocks only after valid loading.
    session$setInputs(processing_mode = "skip")
    expect_false(pca_ready())
    r <- fixture$prepared
    r$signature <- signature()
    r$review_revision <- review_revision()
    result(r)
    session$flushReact()
    expect_true(pca_ready())
  })
})

test_that("PCA never fits the uncommitted baseline and clears revoked results", {
  fixture <- pca_commit_fixture()
  selection <- shiny::reactiveVal(NULL)
  shiny::testServer(pca_server, args = list(current_result = selection,
    base_result = function() fixture$processed), {
    session$flushReact()
    expect_null(fit_state()$fit)
    expect_match(fit_state()$error, "rationale")
    expect_null(output$downloads)
    selection(candidate_result(run_comparison(fixture$processed), "tsn", "none", "pareto", "QC evidence reviewed."))
    session$flushReact()
    expect_null(fit_state()$error)
    expect_identical(fit_state()$fit$settings$normalization, "tsn")
    expect_identical(fit_state()$fit$settings$scaling, "pareto")
    selection(NULL)
    session$flushReact()
    expect_null(fit_state()$fit)
    expect_null(output$downloads)
    selection(prepared_selection(fixture$prepared))
    session$flushReact()
    expect_null(fit_state()$error)
    expect_identical(fit_state()$fit$settings$processing_mode, "skip")
    expect_identical(fit_state()$fit$settings$normalization, "none")
    expect_identical(fit_state()$fit$settings$scaling, "as_is")
  })
})

test_that("the PCA summary follows the displayed axes, pairs and QC membership", {
  fixture <- pca_commit_fixture()
  chosen <- candidate_result(run_comparison(fixture$processed), "tsn", "none", "pareto", "Reviewed.")
  selected <- shiny::reactiveVal(chosen)
  shiny::testServer(pca_server, args = list(current_result = selected), {
    session$setInputs(plot_tab = "scores", qc_mode = "exclude")
    expect_match(output$status$html, "Total sum", fixed = TRUE)
    expect_match(output$status$html, "3 QCs excluded", fixed = TRUE)
    expect_match(output$contribution, "PC1 + PC2 explain", fixed = TRUE)
    session$setInputs(qc_mode = "include")
    expect_match(output$status$html, "3 QCs fitted", fixed = TRUE)
    expected <- sum(fit()$variance$Variance_percent[1:2])
    expect_identical(output$contribution, sprintf("PC1 + PC2 explain %.1f%% of variance", expected))
    session$setInputs(plot_tab = "tables")
    expect_identical(output$contribution, "")
    session$setInputs(plot_tab = "scores")
    selected(prepared_selection(fixture$prepared))
    session$flushReact()
    expect_match(output$status$html, "Prepared data", fixed = TRUE)
    expect_match(output$contribution, "PC1 accounts for", fixed = TRUE)
    expect_match(output$contribution, "uncentered sum of squares", fixed = TRUE)
    expect_match(output$status$html, "Only one PC", fixed = TRUE)
    session$setInputs(plot_tab = "biplot")
    expect_identical(output$contribution, "")
    selected(NULL)
    session$flushReact()
    expect_identical(output$contribution, "")
    expect_match(output$status$html, "rationale")
  })
})

test_that("contributions sum unrounded, distinct displayed components only", {
  p <- list(settings = list(center = TRUE), variance = data.frame(
    PC = paste0("PC", 1:4), Variance_percent = c(55.96, 17.04, 8.86, 5.16)))
  view <- list(x = "PC3", y = "PC1", pairs = c("PC1", "PC3", "PC4"))
  for (tab in c("scores", "loadings", "biplot"))
    expect_identical(pca_contribution_label(p, tab, view), "PC3 + PC1 explain 64.8% of variance")
  expect_identical(pca_contribution_label(p, "pairs", view), "PC1 + PC3 + PC4 explain 70.0% of variance")
  expect_identical(pca_contribution_label(p, "pairs", view, list(.column = "PC3", .row = "PC4")),
    "PC3 + PC4 explain 14.0% of variance")
  expect_identical(pca_contribution_label(p, "pairs", list(pairs = "PC1")), "")
  expect_identical(pca_contribution_label(p, "scores", list(x = "", y = "")), "")
})

test_that("a fit with no selectable PCs keeps the warning and contributions table", {
  values <- rbind(diag(21), -diag(21))
  dimnames(values) <- list(paste0("S", 1:42), paste0("F", 1:21))
  result <- list(normalized_long = matrix_long(values), settings = default_settings(),
    selection = list(method = "none", transform = "none", scaling = "none"))
  shiny::testServer(pca_server, args = list(current_result = function() result), {
    session$setInputs(plot_tab = "scores")
    expect_identical(component_count(), 0L)
    expect_match(output$status$html, "No PCs meet the 5% cutoff", fixed = TRUE)
    expect_identical(output$contribution, "")
    session$setInputs(plot_tab = "scree")
    expect_match(output$variance, "PC21", fixed = TRUE)
  })
})

test_that("PCA keeps one set of controls, short guides and collapsed optional panels", {
  skip_if_not_installed("xml2")
  ui <- xml2::read_html(as.character(pca_ui("pca")))
  expect_length(xml2::xml_find_all(ui, "//details[@open]"), 0L)
  expect_length(xml2::xml_find_all(ui, "//details[@id='pca-pathways-panel']"), 1L)
  expect_length(xml2::xml_find_all(ui, "//div[@class='pca-plot-guide']"), 5L)
  for (id in c("qc_mode", "x", "y", "pairs", "color", "color_mode", "shape")) {
    xpath <- sprintf("//div[contains(@class,'shiny-panel-conditional')]//select[@id='pca-%s']", id)
    expect_length(xml2::xml_find_all(ui, xpath), 1L)
  }
})
