# Export functions consume only a committed, ordinary R snapshot.
stitch_wide_table <- function(data) {
  features <- data$features[, setdiff(names(data$features), c("Feature_ID", "Dataset")), drop = FALSE]
  out <- data.frame(features, data$x, check.names = FALSE, row.names = NULL)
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

stitch_report_view <- function(pca, r, label) {
  if (!is.null(pca$error)) return(list(label = label, error = pca$error))
  pcs <- stitch_visual_pcs(pca)
  scores <- stitch_pca_scores(pca, r$metadata, r$color %||% "", r$shape %||% "")
  colors <- if (is.numeric(scores$Color)) stitch_palette_colors(r$palette %||% "Dark 2", as.character(seq_len(8))) else
    stitch_palette_colors(r$palette %||% "Dark 2", sort(unique(as.character(scores$Color[!is.na(scores$Color)]))))
  list(label = label, pcs = pcs, variance = stats::setNames(pca$variance[match(pcs, colnames(pca$model$x))], pcs),
    scores = scores[, c("MLS", pcs, "Color", "Shape"), drop = FALSE],
    loadings = data.frame(pca$features[, c("Compound", "Method"), drop = FALSE], pca$model$rotation[, pcs, drop = FALSE], check.names = FALSE),
    scores_colors = colors, loadings_colors = stitch_loading_palette(pca),
    color = r$color %||% "", shape = r$shape %||% "",
    axes = stitch_pca_axes(pca, r$axes))
}

stitch_report_timestamp <- function(time = Sys.time()) {
  if (is.character(time)) {
    if (grepl(" MST", time, fixed = TRUE)) return(time)
    parsed <- as.POSIXct(time, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
    if (is.na(parsed)) return(time)
    time <- parsed
  }
  paste(format(time, tz = "Etc/GMT+7", format = "%Y-%m-%d %H:%M:%S"), "MST (UTC-07:00)")
}

stitch_report_methods <- function(r) {
  number <- function(x) format(x, scientific = FALSE, trim = TRUE, big.mark = ",")
  settings <- data.frame(Parameter = c("Input", "Annotation filtering", "Intensity cutoff", "Minimum detection",
    "Imputation", "Within-method normalization"), check.names = FALSE)
  for (i in seq_along(r$preprocessing)) {
    z <- r$preprocessing[[i]]; s <- z$settings
    values <- c(if (isTRUE(s$prepared)) "Prepared" else "Raw",
      if (isTRUE(s$annotation)) "Exact Y; suffix cleanup; strongest approved signal" else "Off",
      if (isTRUE(s$intensity)) paste0(number(s$threshold), " (inclusive)") else "Off",
      if (isTRUE(s$missing_filter)) paste0(number(100 * s$presence), "%") else "Off",
      if (isTRUE(s$impute)) paste0(number(100 * s$fraction), "% of feature minimum") else "Off",
      if (s$normalization == "tsn") "Total-sum normalization (TSN)" else "None")
    if (isTRUE(s$prepared)) values[2:5] <- "Bypassed (prepared input)"
    settings[[paste0(z$method, if (i == 1L) " (reference)" else " (second set)")]] <- values
  }
  overlap <- c(A = "Prefer reference", B = "Prefer second set", both = "Keep both", custom = "Per-metabolite choices")
  analysis <- data.frame(Parameter = c("Stitching route", "Selected handle", "Reference set", "Second set", "Overlapping metabolites",
      "PCA transformation", "PCA scaling", "Scores colored by", "Scores palette", "Scores shaped by", "Minimum PC contribution"),
    Value = c(if (r$route == "handle") "Handle ratio" else "Reference-total scaling",
      if (nzchar(r$handle)) r$handle else "Not applicable", r$reference, r$second, overlap[[r$overlap]],
      r$transform, r$scaling, if (nzchar(r$color %||% "")) r$color else "None",
      r$palette %||% "Dark 2", if (nzchar(r$shape %||% "")) r$shape else "None", "5%"))
  if (r$route == "handle") analysis <- rbind(analysis, data.frame(Parameter = "Handle scope",
    Value = if (length(r$classes)) paste(r$classes, collapse = ", ") else "All shared metabolites"))
  list(overview = paste(ncol(r$final$x), "study samples aligned by submitted sample ID; blanks, QCs and unpaired samples excluded."),
    cleanup = "Raw inputs: negative values become zero; d7_SPLASH standards and all-missing features are removed. Prepared inputs bypass cleanup.",
    preprocessing = settings, analysis = analysis)
}

stitch_report_snapshot <- function(r) {
  # Handle plots use the assessed matrices, retaining both methods' measurements.
  # Manual selection can choose a handle outside the top three ranked views.
  ranked <- r$route == "handle" && identical(r$selection_mode, "auto") && length(r$pca_views) > 0L
  views <- if (ranked) {
    lapply(r$pca_views, function(candidate) {
      stitch_report_view(candidate$pca, r, paste0("Rank ", candidate$rank, ": ", candidate$handle))
    })
  } else {
    pca <- if (r$route == "handle") r$diagnostic_pca else r$final_pca
    if (is.null(pca)) pca <- list(error = "The selected handle assessment PCA is unavailable. Reassess and commit the result again.")
    list(stitch_report_view(pca, r, "Final selected result"))
  }
  view_note <- if (ranked) "Plots show the top-ranked handle assessments, which retain both method measurements." else if (r$route == "handle")
    "Plots show the selected handle assessment, retaining both method measurements before overlap resolution." else
    "Plots show the final selected result, using the selected overlap policy."
  list(header = list(Project = r$title, Author = r$author, Committed = stitch_report_timestamp(r$committed_at),
      Selected_handle = if (nzchar(r$handle)) r$handle else "Reference-total scaling",
      Features = nrow(r$final$x), Samples = ncol(r$final$x)),
    methods = stitch_report_methods(r), review_notes = r$rationale %||% "", views = views, view_note = view_note,
    diagnostics = list(route = r$route, ranking = r$ranking, evidence = r$evidence,
      optimal = r$optimal %||% character(), selected = r$handle))
}

stitch_write_qmd <- function(r, file, snapshot = NULL) {
  if (is.null(snapshot)) snapshot <- stitch_report_snapshot(r)
  payload <- jsonlite::base64_enc(memCompress(serialize(snapshot, NULL, version = 3), "gzip"))
  payload <- gsub("[\r\n]", "", payload)
  starts <- seq.int(1L, nchar(payload), by = 1000L)
  chunks <- substring(payload, starts, pmin(starts + 999L, nchar(payload)))
  template <- metlip_stitching_resource("reports", "stitching_report.qmd")
  lines <- readLines(template, warn = FALSE)
  marker <- which(lines == "# EMBEDDED_STITCHING_SNAPSHOT")
  if (length(marker) != 1L) stop("Invalid stitching report template.")
  setup <- c(readLines(metlip_stitching_resource("reports", "stitching_visuals.R"), warn = FALSE),
    "stitch_agreement_points <-", deparse(stitch_agreement_points),
    "stitch_diagnostic_plots <-", deparse(stitch_diagnostic_plots),
    "payload <- paste0(c(", paste0('  "', chunks, '"', ifelse(seq_along(chunks) < length(chunks), ",", "")),
    "), collapse = \"\")", "snapshot <- unserialize(memDecompress(jsonlite::base64_dec(payload), 'gzip'))", "rm(payload)")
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
    "report.qmd is standalone: compact PCA plotting data, selected parameters and plotting helpers are embedded; measurement and audit tables are not displayed.",
    "Render with: quarto render report.qmd (requires jsonlite, htmltools, knitr, rmarkdown, ggplot2, GGally, plotly and rlang).",
    "committed_result.rds retains prepared matrices, masks, settings, factors, PCA and decisions.",
    "tables/ contains full numerical exports. figures/ contains PDF figures.",
    "Run Rscript replay.R from this folder to reproduce stitching from the prepared matrices.",
    "The original uploaded files are identified by filename and checksum, and are not copied into this bundle.",
    "Handle PCA plots and ranking retain both method measurements before overlap resolution; final numerical exports reflect the selected overlap policy.",
    "Reference total-sum factors use reviewed matched study samples and retained reference features only."),
    file.path(directory, "README.txt"))
  invisible(directory)
}
