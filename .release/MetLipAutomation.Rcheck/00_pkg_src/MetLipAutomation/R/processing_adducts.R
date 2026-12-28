# Shared legacy label cleanup. Never combine signals or touch measurements.
clean_feature_names <- function(original, settings = default_settings()) {
  base <- gsub("\\)[^)]*$", ")", original)
  base <- gsub("^(Chol)[[:space:]]*-[[:space:]]*H2[O0][[:space:]]*[+][[:space:]]*H[[:space:]]*$",
    "\\1", base, ignore.case = TRUE)
  base <- gsub("([+][0-9]*[A-Z][A-Za-z0-9]*|-[0-9]*H)$", "", base)
  if (anyNA(base) || any(trimws(base) == ""))
    stop(analysis_text("Name cleaning produced an empty lipid name.", settings))
  cleaned <- base
  for (name in unique(base[duplicated(base)])) {
    suffix <- 1L
    for (row in which(base %in% name)) {
      candidate <- paste0(name, "_", suffix)
      while (candidate %in% cleaned) {
        suffix <- suffix + 1L
        candidate <- paste0(name, "_", suffix)
      }
      cleaned[row] <- candidate
      suffix <- suffix + 1L
    }
  }
  list(original = original, base = base, cleaned = cleaned)
}

# This path keeps the uploaded table intact; positions, not names, identify cells.
# In particular, duplicate sample headers/IDs must not cause subsetting or repair.
inspect_adduct_inputs <- function(data_path, settings, data_name = basename(data_path)) {
  settings <- validate_settings(settings)
  if (!identical(settings$processing_mode, "adduct_only")) stop("Choose adduct-only processing.")
  if (length(data_path) != 1L || !file.exists(data_path) || dir.exists(data_path) ||
      file.access(data_path, 4L) != 0L || file.info(data_path)$size == 0)
    stop("The uploaded peak-area file is missing, empty or unreadable.")
  if (!tolower(tools::file_ext(data_name)) %in% c("csv", "txt", "tsv"))
    stop("Peak-area data must be a CSV, TXT, or TSV wide table.")
  dat <- read_checked_table(data_path, settings$input_delimiter, preserve_original_headers = TRUE)
  names(dat) <- attr(dat, "original_headers")
  attr(dat, "original_headers") <- NULL
  labels <- normalize_label(names(dat))
  sample_headers <- c("samplename", "sampleid", "acquiredsampleid", "mlasampleid")
  feature_headers <- c("lipid", "lipids", "compound", "compoundname", "metabolite", "metabolitename")
  if (any(labels %in% feature_headers) && any(labels %in% sample_headers) &&
      any(labels %in% c("value", "peakarea", "intensity")))
    stop("The input appears to be long format. Supply a wide matrix.")
  orientation <- settings$orientation
  sample_columns <- which(labels %in% sample_headers)
  if (!is.null(settings$sample_name_column) && orientation != "lipids_in_rows") {
    sample_columns <- which(trimws(names(dat)) == trimws(settings$sample_name_column))
    if (length(sample_columns) != 1L) stop("The selected data sample-ID column must match exactly one column.")
  }
  if (orientation == "auto") {
    sample_evidence <- length(sample_columns) > 0L
    feature_evidence <- labels[1L] %in% feature_headers
    if (sample_evidence == feature_evidence)
      stop("Cannot determine one orientation from the headers. Select lipids/metabolites in rows or samples in rows explicitly.")
    orientation <- if (sample_evidence) "samples_in_rows" else "lipids_in_rows"
  }
  if (orientation == "samples_in_rows") {
    if (length(sample_columns) > 1L) stop("Several sample-ID columns were found. Select the intended data sample-ID column.")
    sample_column <- if (length(sample_columns)) sample_columns else 1L
    positions <- setdiff(seq_len(ncol(dat)), c(sample_column, which(labels %in% c("sampletype", "batch"))))
    original <- names(dat)[positions]
    sample_count <- nrow(dat)
  } else {
    positions <- which(!normalize_label(dat[[1L]]) %in% c("sampletype", "batch"))
    original <- dat[[1L]][positions]
    sample_count <- ncol(dat) - 1L
  }
  if (!length(positions)) stop("No feature identifiers were found in the selected orientation.")
  if (anyNA(original) || any(trimws(original) %in% c("", "NA", "N/A")))
    stop("The input contains missing feature identifiers. Correct them before stripping adducts.")
  names_key <- clean_feature_names(original, settings)
  list(data = dat, settings = settings, data_name = data_name, orientation = orientation,
    feature_positions = positions, sample_count = sample_count,
    name_changes = data.frame(Position = positions, Original = original,
      Cleaned = names_key$cleaned, check.names = FALSE, stringsAsFactors = FALSE))
}

strip_adduct_data <- function(inspected) {
  if (!identical(inspected$settings$processing_mode, "adduct_only")) stop("Choose adduct-only processing.")
  result <- inspected
  if (inspected$orientation == "samples_in_rows") {
    names(result$data)[inspected$feature_positions] <- inspected$name_changes$Cleaned
  } else {
    result$data[[1L]][inspected$feature_positions] <- inspected$name_changes$Cleaned
  }
  result
}

adduct_download_name <- function(result, format, metlip_id = NULL) {
  metlip_download_name(paste0(tools::file_path_sans_ext(basename(result$data_name)),
    "_no_adducts.", format), metlip_id)
}

write_adduct_table <- function(result, file, format = c("csv", "tsv")) {
  format <- match.arg(format)
  utils::write.table(result$data, file, sep = if (format == "csv") "," else "\t",
    row.names = FALSE, col.names = TRUE, quote = TRUE, qmethod = "double", na = "")
}
