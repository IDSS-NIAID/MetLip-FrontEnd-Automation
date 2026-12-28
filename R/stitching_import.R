# Stitching adapters reuse Processing's checked text reader and cleanup helpers.
# File format selects the reader; it does not select biological cleanup rules.
stitch_upload_delimiter <- function(name) {
  if (tolower(tools::file_ext(name)) %in% c("txt", "tsv")) "\t" else ","
}

stitch_read_metadata_table <- function(path, name, sheet = 1) {
  d <- read_metadata_table(path, name, stitch_upload_delimiter(name), sheet)
  rename <- normalize_label(names(d)) == "acquiredsampleidblankifnew"
  names(d)[rename] <- "Acquired Sample ID"
  if (anyDuplicated(names(d)))
    stop("Metadata headers must be unique after standardizing Acquired Sample ID. Keep only one acquired-ID column.")
  d
}

stitch_peak_is_excel <- function(name) {
  tolower(tools::file_ext(name)) %in% c("xlsx", "xls")
}

stitch_coerce_sciexos <- function(d) {
  labels <- normalize_label(names(d))
  sample <- which(labels == "samplename")
  type <- which(labels == "sampletype")
  source_positions <- seq_len(nrow(d))
  removed <- integer()
  missing_cells <- 0L
  is_sciexos <- length(sample) == 1L && length(type) == 1L
  if (is_sciexos) {
    measurement <- setdiff(seq_len(ncol(d)), c(sample, type, which(labels == "batch")))
    if (!length(measurement)) stop("No peak-area measurements remain after SciexOS sample annotations.")
    unknown <- function(x) !is.na(x) & toupper(trimws(x)) %in% c("UNKNOWN", "UNKOWN")
    if (nrow(d)) {
      first <- as.character(unlist(d[1L, measurement, drop = FALSE], use.names = FALSE))
      # SciexOS can put an UNKNOWN record immediately below the headers.
      # A real sample (including one named Unknown) with numeric areas stays.
      placeholder <- is.na(first) | trimws(first) %in% c("", "NA", "N/A") | unknown(first)
      first_id <- d[[sample]][1L]
      if ((is.na(first_id) || !nzchar(trimws(first_id)) || unknown(first_id)) &&
          any(unknown(first)) && all(placeholder)) {
        removed <- source_positions[1L]
        d <- d[-1L, , drop = FALSE]
        source_positions <- source_positions[-1L]
      }
    }
    if (!nrow(d)) stop("The SciexOS file contains no acquisitions after the leading UNKNOWN record.")
    for (column in measurement) {
      missing <- !is.na(d[[column]]) & grepl("N/A", d[[column]], fixed = TRUE)
      missing_cells <- missing_cells + sum(missing)
      # Match the supplied long-format filter without discarding sample slots.
      # The numeric matrix represents absent measurements as NA, not zero.
      d[[column]][missing] <- "N/A"
    }
  }
  attr(d, "stitch_source_positions") <- source_positions
  attr(d, "stitch_coercion") <- list(
    Layout = if (is_sciexos) "SciexOS sample-row export" else "Wide table",
    Removed_data_rows = removed, Missing_measurements = missing_cells)
  d
}

stitch_read_peak_table <- function(path, name = basename(path), delimiter = "auto", sheet = 1) {
  if (length(path) != 1L || !file.exists(path) || dir.exists(path) ||
      file.access(path, 4L) != 0L || file.info(path)$size == 0)
    stop("The uploaded peak-area file is missing, empty or unreadable.")
  extension <- tolower(tools::file_ext(name))
  if (!extension %in% c("csv", "tsv", "txt", "xlsx", "xls"))
    stop("Peak-area data must be a CSV, TSV, TXT, XLSX, or XLS wide table.")
  sheet_name <- ""
  if (stitch_peak_is_excel(name)) {
    # Shiny datapaths may have no extension: dispatch using the original name.
    reader <- if (extension == "xlsx") readxl::read_xlsx else readxl::read_xls
    d <- as.data.frame(reader(path, sheet = sheet, col_types = "text",
      trim_ws = FALSE, .name_repair = "minimal"), check.names = FALSE,
      stringsAsFactors = FALSE)
    if (!nrow(d) || ncol(d) < 2L)
      stop("The peak-area sheet needs headers, an identifier column and at least one measurement column.")
    attr(d, "original_headers") <- names(d)
    sheet_name <- if (is.numeric(sheet)) readxl::excel_sheets(path)[sheet] else as.character(sheet)
  } else {
    d <- read_checked_table(path, delimiter, preserve_original_headers = TRUE)
  }
  original_headers <- attr(d, "original_headers")
  d <- stitch_coerce_sciexos(d)
  attr(d, "original_headers") <- original_headers
  coercion <- attr(d, "stitch_coercion")
  attr(d, "stitch_import") <- c(list(Filename = name, Format = toupper(extension), Sheet = sheet_name), coercion)
  d
}

stitch_peak_layout <- function(d, orientation, metadata_ids = NULL, sample_column = NULL) {
  orientation <- match.arg(orientation, c("auto", "features", "samples"))
  labels <- normalize_label(names(d))
  sample_headers <- c("samplename", "sampleid", "acquiredsampleid", "mlasampleid")
  feature_headers <- c("lipid", "lipids", "compound", "compoundname", "metabolite", "metabolitename")
  if (any(labels %in% sample_headers) && any(labels %in% feature_headers) &&
      any(labels %in% c("value", "peakarea", "intensity")))
    stop("The input appears to be long format. Supply a wide peak-area matrix.")
  sample_columns <- which(labels %in% sample_headers)
  if (!is.null(sample_column) && nzchar(sample_column)) {
    sample_columns <- which(names(d) == sample_column)
    if (length(sample_columns) != 1L)
      stop("The selected peak-area sample-ID column must match exactly one column.")
  }
  if (orientation != "features" && length(sample_columns) > 1L)
    stop("Several sample-ID columns were found. Select the intended peak-area sample-ID column.")
  sample_index <- if (length(sample_columns) == 1L) sample_columns else 1L
  ids <- trimws(as.character(metadata_ids))
  ids <- ids[!is.na(ids) & !ids %in% c("", "NA", "N/A")]
  if (orientation == "auto") {
    row_ids <- any(trimws(d[[sample_index]]) %in% ids)
    column_ids <- any(trimws(names(d)[-1L]) %in% ids)
    annotation_rows <- any(normalize_label(d[[1L]]) %in% c("sampletype", "batch"))
    annotation_columns <- any(labels[-1L] %in% c("sampletype", "batch"))
    # SciexOS can label a feature axis "Sample Name". Prefer actual sample-ID
    # matches, then annotation placement, over that ambiguous header label.
    if (xor(row_ids, column_ids))
      return(list(orientation = if (row_ids) "samples" else "features", sample_index = sample_index))
    if (xor(annotation_rows, annotation_columns))
      return(list(orientation = if (annotation_rows) "features" else "samples", sample_index = sample_index))
    row_evidence <- length(sample_columns) == 1L || row_ids
    column_evidence <- labels[1L] %in% feature_headers || column_ids
    if (row_evidence == column_evidence)
      stop("Cannot determine one peak-area orientation. Select Features in rows or Samples in rows explicitly; check the sample-ID column and metadata IDs.")
    orientation <- if (row_evidence) "samples" else "features"
  }
  list(orientation = orientation, sample_index = sample_index)
}
