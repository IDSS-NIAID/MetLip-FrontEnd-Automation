# Bundled inputs follow the same review, pairing and preprocessing functions as
# manual uploads. Keep raw reviews so changing stitching routes can preprocess
# again rather than normalizing a prepared matrix twice.
stitch_load_example <- function(directory = metlip_stitching_resource("example_data")) {
  preset <- jsonlite::read_json(file.path(directory, "example.json"), simplifyVector = TRUE)
  if (!identical(preset$status, "ready") || is.null(preset$dataset_b))
    stop("The bundled Stitching example is incomplete.")
  resource <- function(name) {
    if (length(name) != 1L || is.na(name) || basename(name) != name)
      stop("Invalid bundled example filename.")
    path <- file.path(directory, name)
    if (!file.exists(path)) stop("Missing bundled example file: ", name)
    path
  }
  upload <- function(name) list(name = name, datapath = resource(name))
  metadata_upload <- upload(preset$metadata$file)
  metadata <- stitch_read_metadata_table(metadata_upload$datapath,
    metadata_upload$name, preset$metadata$sheet)
  reviews <- lapply(seq_len(2), function(i) {
    d <- preset[[c("dataset_a", "dataset_b")[i]]]
    settings <- stitch_validate_settings(d$settings)
    if (i == 2L && (settings$prepared || settings$normalization != "none"))
      stop("The second example dataset must be raw and unnormalized.")
    spec <- list(method = d$method, peak = upload(d$peak_file), notes = upload(d$notes_file),
      peak_sheet = 1, peak_id_column = "", metadata_upload = metadata_upload,
      sheet = preset$metadata$sheet, id_column = preset$metadata$acquired_id_column,
      mls_column = preset$metadata$submitted_id_column, orientation = d$orientation,
      delimiter = stitch_upload_delimiter(d$peak_file), id_type = d$id_type, settings = settings)
    key <- if (spec$id_type == "MLS") spec$mls_column else spec$id_column
    peak <- stitch_read_peak(spec$peak$datapath, spec$orientation, spec$delimiter,
      name = spec$peak$name, metadata_ids = metadata[[key]])
    review <- stitch_review_dataset(peak, metadata, key, spec$mls_column, spec$method, spec$id_type)
    review <- stitch_resolve_acquisitions(review, review$samples)
    review$spec <- spec
    review$provenance <- data.frame(File_role = c("Peak area", "Metadata", "Peak annotations"),
      Filename = c(spec$peak$name, metadata_upload$name, spec$notes$name),
      Sheet = c(peak$import$Sheet, as.character(spec$sheet), ""),
      Import_cleanup = c(paste0(peak$import$Layout, "; removed data rows: ",
        paste(peak$import$Removed_data_rows, collapse = ","), "; N/A measurements: ", peak$import$Missing_measurements), "", ""),
      MD5 = unname(tools::md5sum(c(spec$peak$datapath, metadata_upload$datapath, spec$notes$datapath))))
    review
  })
  ids <- lapply(reviews, function(r) r$samples$MLS[r$samples$Decision == "keep"])
  paired <- intersect(ids[[1]], ids[[2]])
  if (!length(paired)) stop("The bundled example has no paired submitted samples.")
  metadata_review <- stitch_metadata_review(reviews, paired)
  if (length(metadata_review$conflicts)) stop("The bundled example contains unresolved sample metadata conflicts.")
  matched <- list(reviews = reviews, ids = paired, only_a = setdiff(ids[[1]], ids[[2]]),
    only_b = setdiff(ids[[2]], ids[[1]]), metadata = metadata_review)
  prepared <- lapply(reviews, function(r) stitch_preprocess(r, paired, r$spec$settings, r$spec$notes$datapath))
  list(preset = preset, metadata_upload = metadata_upload, reviews = reviews,
    matched = matched, prepared = prepared)
}
