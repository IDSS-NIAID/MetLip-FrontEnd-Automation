# Build the companion export from the exact rows sent to the instrument file.
sequence_injection_order <- function(full_sequence, instrument_sequence, sequence_file,
                                     sample_metadata = NULL) {
  is_sample <- full_sequence$.sequence_injection_type == "Sample"
  order <- data.frame(
    Sequence_File = sequence_file,
    IO = seq_len(nrow(full_sequence)),
    Sample_Name = instrument_sequence[["Sample Name"]],
    Injection_Type = full_sequence$.sequence_injection_type,
    Injection_Counter = full_sequence$.sequence_injection_counter,
    Project_ID = full_sequence$Project_ID,
    Acquired_Sample_ID = as.character(full_sequence$Acquired_Sample_ID),
    Submitted_Sample_ID = as.character(full_sequence$Submitted_Sample_ID),
    MS_method = full_sequence$MS_method,
    Matrix = full_sequence$Matrix,
    Batch = full_sequence$Batch,
    check.names = FALSE
  )
  # Control names are generated sequence labels, not TAS-issued sample IDs.
  order$Acquired_Sample_ID[!is_sample] <- NA_character_
  order$Submitted_Sample_ID[!is_sample] <- NA_character_
  order <- cbind(order, instrument_sequence[setdiff(names(instrument_sequence), "Sample Name")])

  if (is.null(sample_metadata)) {
    metadata <- as.data.frame(full_sequence)
    matched <- which(is_sample)
  } else {
    metadata <- unique(as.data.frame(sample_metadata))
    id_columns <- intersect(c("Acquired_Sample_ID", "Acquired Sample ID"), names(metadata))
    if (length(id_columns) == 0L) stop("Injection-order metadata requires an acquired sample ID column.", call. = FALSE)
    metadata_ids <- as.character(metadata[[id_columns[1]]])
    if (anyDuplicated(metadata_ids)) {
      stop("Injection-order metadata has conflicting rows for an acquired sample ID.", call. = FALSE)
    }
    matched <- match(order$Acquired_Sample_ID[is_sample], metadata_ids)
    if (anyNA(matched)) stop("Cannot match all injections to acquired sample metadata.", call. = FALSE)
    for (column in intersect(c("Project_ID", "MS_method", "Matrix"), names(metadata))) {
      expected <- as.character(order[[column]][is_sample])
      actual <- as.character(metadata[[column]][matched])
      if (anyNA(actual) || !identical(expected, actual)) {
        stop(paste("Injection-order metadata does not match sequence", column), call. = FALSE)
      }
    }
  }

  internal <- c(".sequence_injection_type", ".sequence_injection_counter")
  for (column in setdiff(names(metadata), internal)) {
    values <- metadata[[column]][matched]
    # Shared identity fields need only one column. Preserve other collisions
    # (for example an uploaded IO column) under a distinct Metadata_ name.
    if (column %in% names(order) && identical(as.character(order[[column]][is_sample]), as.character(values))) next
    target <- column
    if (target %in% names(order)) {
      target <- utils::tail(make.unique(c(names(order), paste0("Metadata_", column))), 1L)
    }
    order[[target]] <- metadata[[column]][rep(NA_integer_, nrow(order))]
    order[[target]][is_sample] <- values
  }
  order
}

# Add the already-generated companion export to the root of the download ZIP.
copy_sequence_injection_order <- function(sequence_dir, download_dir) {
  source <- file.path(sequence_dir, "injection_order.csv")
  if (!file.exists(source) || !file.copy(source, file.path(download_dir, "injection_order.csv"), overwrite = TRUE)) {
    stop("Injection-order export is unavailable. Generate sequences again before downloading.", call. = FALSE)
  }
  invisible(NULL)
}
