# Export functions consume only a committed, ordinary R snapshot.
stitch_wide_table <- function(data) {
  features <- data$features[, setdiff(names(data$features), c("Feature_ID", "Dataset")), drop = FALSE]
  out <- data.frame(features, data$x, check.names = FALSE, row.names = NULL)
  out
}

stitch_export_tables <- function(r) {
  tables <- list(stitched_data = stitch_wide_table(r$final), sample_metadata = r$metadata,
    input_files = r$provenance, scaling_factors = r$final$factors)
  p <- r$final_pca
  if (is.null(p$error)) {
    tables$pca_scores <- data.frame(MLS = rownames(p$model$x), p$model$x, check.names = FALSE)
    tables$pca_loadings <- data.frame(p$features, p$model$rotation, check.names = FALSE)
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

stitch_write_report_images <- function(snapshot, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  helpers <- new.env(parent = environment(stitch_write_report_images))
  sys.source(metlip_stitching_resource("reports", "stitching_visuals.R"), envir = helpers)
  notes <- character()
  for (i in seq_along(snapshot$views)) {
    view <- snapshot$views[[i]]
    if (!is.null(view$error) || length(view$pcs) < 2L) {
      notes <- c(notes, paste0(view$label, ": images unavailable - ",
        view$error %||% "At least two PCs contributing 5% each are required."))
      next
    }
    label <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(view$label)))
    prefix <- sprintf("%02d_%s", i, substr(label, 1L, 80L))
    size <- max(7, length(view$pcs) * 1.7)
    save_image <- function(plot, suffix, width, height) {
      ggplot2::ggsave(file.path(directory, paste0(prefix, "_", suffix, ".jpg")), plot,
        # Preserve JPEG resolution metadata even when ragg is installed.
        device = grDevices::jpeg, width = width, height = height, units = "in", dpi = 300,
        quality = 95, bg = "white")
    }
    for (type in c("scores", "loadings")) {
      save_image(helpers$report_pairs(view, type), paste0("pairs_", type), size, size)
      save_image(helpers$report_two(view, type), paste0("2d_", type), 9, 6)
    }
    notes <- c(notes, paste0(prefix, "_*: ", view$label))
  }
  notes
}

stitch_write_report_bundle <- function(r, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  data_dir <- file.path(directory, "data"); dir.create(data_dir, showWarnings = FALSE)
  tables <- stitch_export_tables(r)
  for (name in names(tables)) utils::write.csv(tables[[name]], file.path(data_dir, paste0(name, ".csv")), row.names = FALSE, na = "")
  snapshot <- stitch_report_snapshot(r)
  stitch_write_qmd(r, file.path(directory, "report.qmd"), snapshot)
  image_notes <- stitch_write_report_images(snapshot, file.path(directory, "images"))
  writeLines(c("Omics stitching report bundle", "",
    "Folder guide",
    "data/ contains the CSV results and supporting data described below.",
    "images/ contains 300 dpi JPEG images of all available report-view pairs and 2D PCA plots, with separate scores and loadings images.",
    "report.qmd and README.txt are at the bundle root.", "",
    "CSV results (data/)",
    "stitched_data.csv - final stitched measurements after the selected overlap decisions; rows are metabolites, sample columns are submitted sample IDs (MLS). Compound and Method identify each row.",
    "pca_scores.csv - sample coordinates for every fitted principal component, identified by MLS.",
    "pca_loadings.csv - feature coefficients for every fitted principal component; Compound and Method identify the measurements.",
    "pca_variance.csv - percentage of variance explained by each fitted principal component.",
    "The three PCA CSVs describe the final stitched data after overlap resolution, using the saved PCA transformation and scaling. Constant features are omitted from the PCA fit.",
    if (!is.null(r$final_pca$error)) paste("PCA CSVs are unavailable:", r$final_pca$error), "",
    "Supporting CSVs (data/)",
    "sample_metadata.csv - reviewed sample attributes, linked to stitched-data columns and PCA scores by MLS.",
    "scaling_factors.csv - per-sample stitching multipliers. Handle-ratio stitching scales the second method; reference-total stitching applies the same multiplier to both methods. Prior within-method normalization is separate.",
    "input_files.csv - source filenames and checksums identifying the inputs. Original uploaded files are not included.", "",
    "JPEG images (images/)",
    "Each available report view has four images: pairs_scores, pairs_loadings, 2d_scores and 2d_loadings. Filenames identify the view and plot type.",
    "Images use the report's PC selection, colors and sample shapes where applicable. Pairs include all PCs explaining at least 5% each; 2D plots use the saved report axes.",
    "Pairs images are at least 7 x 7 inches, growing with the number of PCs. 2D images are 9 x 6 inches. All are JPEG at 300 dpi with a white background.",
    image_notes, "",
    "report.qmd - editable, standalone report",
    "Render with: quarto render report.qmd",
    "Requires Quarto, R, and the R packages jsonlite, htmltools, knitr, rmarkdown, ggplot2, GGally, plotly and rlang.",
    "The QMD recreates the HTML report and its plots from embedded PCA plotting data, selected settings and plotting helpers.",
    "It does not rerun preprocessing or stitching, refit PCA, or check that the stitched matrix can be reproduced.",
    "The QMD does not read any other bundle file and needs no replay script or RDS snapshot.",
    "You can edit the QMD text, styling or plotting code and render it again. Full measurement and audit tables are not displayed in the report.", "",
    "This compact bundle contains results and the report source. Replay scripts, RDS snapshots, intermediate matrices, detailed audit exports and separate PDF figures are not included.", "",
    "Interpretation notes",
    "Handle PCA plots and ranking retain both method measurements before overlap resolution; final numerical exports reflect the selected overlap policy.",
    "Reference total-sum factors use reviewed matched study samples and retained reference features only."),
    file.path(directory, "README.txt"))
  invisible(directory)
}
