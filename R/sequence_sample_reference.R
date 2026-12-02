# Build the matrix-selection view without changing acquisition-level data.
# Keep first-appearance order so ranges follow the original workbook.
sequence_sample_reference <- function(data, id_col = detect_submitted_sample_id_column(data)) {
  if (length(id_col) != 1L || is.na(id_col) || !id_col %in% names(data)) {
    stop("Cannot find Submitted Sample ID column.", call. = FALSE)
  }

  column_keys <- tolower(sub("\\s*\\(blank if new\\)\\s*$", "", names(data), ignore.case = TRUE))
  column_keys <- gsub("[^a-z0-9]", "", column_keys)
  acquisition_columns <- column_keys %in% c(
    "acquiredsampleid", "acquiredsampleids", "acquiredsamplename", "acquiredsamplenames",
    "msmethod", "msmethods"
  )
  metadata_cols <- setdiff(names(data)[!acquisition_columns], id_col)
  sample_ids <- unique(data[[id_col]])
  sample_groups <- match(data[[id_col]], sample_ids)
  reference <- as.data.frame(data[match(sample_ids, data[[id_col]]), c(id_col, metadata_cols), drop = FALSE])

  for (column in metadata_cols) {
    values <- lapply(seq_along(sample_ids), function(i) {
      values <- data[[column]][sample_groups == i]
      unique(values[!is.na(values) & trimws(as.character(values)) != ""])
    })
    # Preserve column types when metadata agrees across methods. If values differ,
    # show every distinct value rather than silently discarding information.
    if (any(lengths(values) > 1L)) {
      reference[[column]] <- vapply(values, function(x) {
        if (length(x) == 0L) NA_character_ else paste(as.character(x), collapse = " | ")
      }, character(1))
    } else {
      for (i in seq_along(values)) {
        if (length(values[[i]]) == 1L) reference[[column]][i] <- values[[i]]
      }
    }
  }
  rownames(reference) <- NULL
  reference
}
