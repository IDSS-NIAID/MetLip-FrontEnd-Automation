# Export functions consume only a committed, ordinary R snapshot.
stitch_wide_table <- function(data) {
  out <- data.frame(data$features, data$x, check.names = FALSE, row.names = NULL)
  out
}

stitch_export_tables <- function(r) {
  tables <- list(stitched_data = stitch_wide_table(r$final), sample_metadata = r$metadata,
    acquisition_review = r$acquisitions, metadata_decisions = r$metadata_audit,
    excluded_unmatched_samples = r$unmatched, input_files = r$provenance,
    scaling_factors = r$final$factors, handle_ranking = r$ranking, handle_agreement = r$evidence,
    overlap_decisions = data.frame(Compound = names(r$overrides), Preference = unname(r$overrides)))
  for (i in seq_along(r$preprocessing)) {
    z <- r$preprocessing[[i]]; prefix <- paste0("method_", i, "_")
    tables[[paste0(prefix, "processing_audit")]] <- z$audit
    tables[[paste0(prefix, "feature_selection")]] <- z$feature_audit
    tables[[paste0(prefix, "cleanup_exclusions")]] <- z$cleanup_exclusions %||% data.frame(Compound = character(), Reason = character())
    tables[[paste0(prefix, "removed_NA_metab_list")]] <- z$removed_na %||% data.frame(Compound = character())
    tables[[paste0(prefix, "settings")]] <- report_setting_values(z$settings)
    tables[[paste0(prefix, "within_method_factors")]] <- z$factors
    tables[[paste0(prefix, "prepared_data")]] <- data.frame(Compound = rownames(z$x), z$x, check.names = FALSE)
    tables[[paste0(prefix, "imputation_mask")]] <- data.frame(Compound = rownames(z$imputed), z$imputed, check.names = FALSE)
  }
  p <- r$final_pca
  if (is.null(p$error)) {
    tables$pca_scores <- data.frame(MLS = rownames(p$model$x), p$model$x, check.names = FALSE)
    tables$pca_loadings <- data.frame(p$features, p$model$rotation, check.names = FALSE)
    tables$pca_analysis_matrix <- data.frame(MLS = rownames(p$analysis_matrix), p$analysis_matrix, check.names = FALSE)
    tables$pca_excluded_constant_features <- p$excluded
    tables$pca_variance <- data.frame(PC = paste0("PC", seq_along(p$variance)), Percent = p$variance)
  }
  tables
}

stitch_report_snapshot <- function(r) {
  figures <- lapply(r$plots, function(p) {
    path <- tempfile(fileext = ".png"); on.exit(unlink(path), add = TRUE)
    ggplot2::ggsave(path, p, width = 9, height = 6, dpi = 130, bg = "white", limitsize = TRUE)
    jsonlite::base64_enc(readBin(path, "raw", n = file.info(path)$size))
  })
  summary <- list(Project = r$title, Author = r$author, Committed = r$committed_at,
    Route = r$route, Reference_method = r$reference, Second_method = r$second,
    Selected_handle = if (nzchar(r$handle)) r$handle else "Not applicable",
    Handle_selection = r$selection_mode %||% "Not recorded",
    Optimal_handles = paste(r$optimal, collapse = "; "),
    Handle_scope = if (length(r$classes)) paste(r$classes, collapse = "; ") else "All classes",
    PCA_transform = r$transform, PCA_scaling = r$scaling,
    PCA_color = if (nzchar(r$color %||% "")) r$color else "None (one color)",
    PCA_shape = if (nzchar(r$shape %||% "")) r$shape else "None",
    PCA_scores_palette = r$palette %||% "Legacy defaults",
    PCA_loadings_colors = "Reference: dodgerblue; second set: goldenrod",
    PCA_axes = paste(r$axes, collapse = ", "),
    Overlap_policy = r$overlap, Notes = r$rationale,
    Final_PCA = if (is.null(r$final_pca$error)) "Available" else r$final_pca$error)
  list(summary = report_setting_values(summary), tables = stitch_export_tables(r), figures = figures)
}

stitch_write_qmd <- function(r, file, snapshot = NULL) {
  if (is.null(snapshot)) snapshot <- stitch_report_snapshot(r)
  payload <- jsonlite::base64_enc(serialize(snapshot, NULL, version = 3))
  payload <- gsub("[\r\n]", "", payload)
  starts <- seq.int(1L, nchar(payload), by = 1000L)
  chunks <- substring(payload, starts, pmin(starts + 999L, nchar(payload)))
  template <- metlip_stitching_resource("reports", "stitching_report.qmd")
  lines <- readLines(template, warn = FALSE)
  marker <- which(lines == "# EMBEDDED_STITCHING_SNAPSHOT")
  if (length(marker) != 1L) stop("Invalid stitching report template.")
  setup <- c("payload <- paste0(c(", paste0('  "', chunks, '"', ifelse(seq_along(chunks) < length(chunks), ",", "")),
    "), collapse = \"\")", "snapshot <- unserialize(jsonlite::base64_dec(payload))", "rm(payload)")
  lines <- append(lines[-marker], setup, after = marker - 1L)
  writeLines(lines, file, useBytes = TRUE)
  invisible(file)
}

stitch_write_report_bundle <- function(r, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  tables <- stitch_export_tables(r)
  table_dir <- file.path(directory, "tables"); dir.create(table_dir, showWarnings = FALSE)
  for (name in names(tables)) utils::write.csv(tables[[name]], file.path(table_dir, paste0(name, ".csv")), row.names = FALSE, na = "")
  snapshot <- stitch_report_snapshot(r)
  saveRDS(snapshot, file.path(directory, "report_data.rds"), version = 3)
  saveRDS(r, file.path(directory, "committed_result.rds"), version = 3)
  stitch_write_qmd(r, file.path(directory, "report.qmd"), snapshot)
  figures <- file.path(directory, "figures"); dir.create(figures, showWarnings = FALSE)
  for (name in names(r$plots)) ggplot2::ggsave(file.path(figures, paste0(name, ".pdf")), r$plots[[name]], width = 9, height = 6)
  helpers <- c("stitch_feature_class", "stitch_bind", "stitch_fit_pca", "stitch_agreement", "stitch_assess", "stitch_reference_total", "stitch_finalize")
  dump(helpers, file = file.path(directory, "stitching_functions.R"), envir = environment(stitch_write_report_bundle))
  writeLines(c(
    '# Run from this bundle directory: Rscript replay.R',
    'source("stitching_functions.R")',
    'r <- readRDS("committed_result.rds")',
    'a <- r$preprocessing[[1]]; b <- r$preprocessing[[2]]',
    'if (r$route == "handle") {',
    '  assessment <- stitch_assess(a, b, r$classes, r$transform, r$scaling)',
    '  data <- assessment$candidates[[r$handle]]$data',
    '} else {',
    '  assessment <- stitch_reference_total(a, b, r$transform, r$scaling)',
    '  data <- assessment$data',
    '}',
    'final <- stitch_finalize(data, assessment$shared, r$overlap, r$overrides)',
    'stopifnot(isTRUE(all.equal(final$x, r$final$x)))',
    'saveRDS(list(assessment = assessment, final = final), "replayed_result.rds")',
    'message("Stitching reproduced from the committed prepared matrices.")'
  ), file.path(directory, "replay.R"))
  writeLines(c("Omics stitching report bundle", "",
    "report.qmd is standalone: its report tables and figures are embedded.",
    "Render with: quarto render report.qmd (requires jsonlite, htmltools, knitr, rmarkdown).",
    "committed_result.rds retains prepared matrices, masks, settings, factors, PCA and decisions.",
    "tables/ contains full numerical exports. figures/ contains PDF figures.",
    "Run Rscript replay.R from this folder to reproduce stitching from the prepared matrices.",
    "The original uploaded files are identified by filename and checksum, and are not copied into this bundle.",
    "The report and final PCA reflect overlap resolution; handle ranking uses the full candidate matrices.",
    "Reference total-sum factors use reviewed matched study samples and retained reference features only."),
    file.path(directory, "README.txt"))
  invisible(directory)
}
