pkgload::load_all(".", quiet = TRUE)
directory <- "inst/stitching/example_data"
preset <- jsonlite::read_json(file.path(directory, "example.json"), simplifyVector = TRUE)
metadata <- stitch_read_metadata_table(file.path(directory, preset$metadata$file), preset$metadata$file, preset$metadata$sheet)
peak_path <- file.path(directory, preset$dataset_a$peak_file)
notes_path <- file.path(directory, preset$dataset_a$notes_file)
peak <- stitch_read_peak(peak_path, preset$dataset_a$orientation, delimiter = ",",
  metadata_ids = metadata[[preset$metadata$acquired_id_column]])
review <- stitch_review_dataset(peak, metadata, preset$metadata$acquired_id_column,
  preset$metadata$submitted_id_column, preset$dataset_a$method)
cat("INPUT_FEATURES:", length(peak$features), "INPUT_ACQUISITIONS:", nrow(peak$samples), "\n")
cat("ORIENTATION:", peak$import$Orientation, "\n")
print(table(review$samples$Role, review$samples$Mapping))
cat("DECISIONS:\n"); print(table(review$samples$Decision))
review <- stitch_resolve_acquisitions(review, review$samples)
ids <- review$samples$MLS[review$samples$Decision == "keep"]
settings <- stitch_validate_settings(preset$dataset_a$settings)
prepared <- stitch_preprocess(review, ids, settings, notes_path)
cat("REFERENCE_STUDY_SAMPLES:", length(ids), "RETAINED_FEATURES:", nrow(prepared$x), "\n")
cat("ANNOTATION_DECISIONS:\n"); print(table(prepared$feature_audit$Decision))
print(prepared$audit, row.names = FALSE)
cat("FINITE_POSITIVE:", all(is.finite(prepared$x) & prepared$x > 0), "\n")
cat("TSN_EQUAL_TOTALS:", isTRUE(all.equal(unname(colSums(prepared$x)), rep(mean(colSums(prepared$x)), ncol(prepared$x)))), "\n")
saveRDS(list(review = review, prepared = prepared, ids = ids), ".release/example-reference-validation.rds")
