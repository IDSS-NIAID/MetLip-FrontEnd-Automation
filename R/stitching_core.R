# Stitching numerical core. Sample occurrences retain positional identities until
# the user has resolved acquisition -> submitted-sample mappings.
metlip_stitching_resource <- function(...) {
  path <- system.file("stitching", ..., package = "MetLipAutomation")
  if (nzchar(path)) return(path)
  # Supports source-level development without installing the entire dashboard.
  path <- file.path(getOption("metlip.stitching.resource_root", file.path("inst", "stitching")), ...)
  if (!file.exists(path)) stop("Stitching resources are unavailable; reinstall MetLipAutomation.")
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

stitch_settings <- function() list(prepared = FALSE, annotation = FALSE,
  intensity = TRUE, threshold = 1e4, missing_filter = TRUE, presence = .5,
  impute = TRUE, fraction = .2, normalization = "none")

stitch_validate_settings <- function(s) {
  s <- utils::modifyList(stitch_settings(), s)
  for (key in c("prepared", "annotation", "intensity", "missing_filter", "impute"))
    if (!is.logical(s[[key]]) || length(s[[key]]) != 1L || is.na(s[[key]])) stop("Invalid switch: ", key)
  for (key in c("threshold", "presence", "fraction"))
    if (!is.numeric(s[[key]]) || length(s[[key]]) != 1L || !is.finite(s[[key]])) stop("Invalid parameter: ", key)
  if (s$threshold <= 0 || s$presence < 0 || s$presence > 1 || s$fraction <= 0 || s$fraction > 1)
    stop("Threshold must be positive; detection must be 0-100%; imputation must be >0-100%.")
  s$normalization <- match.arg(s$normalization, c("none", "tsn"))
  s
}

stitch_read_peak <- function(path, orientation = "features", delimiter = "auto",
                            name = basename(path), sheet = 1, metadata_ids = NULL, sample_column = NULL) {
  stitch_parse_peak_table(stitch_read_peak_table(path, name, delimiter, sheet),
    orientation, metadata_ids, sample_column)
}

stitch_parse_peak_table <- function(d, orientation = "features", metadata_ids = NULL, sample_column = NULL) {
  original_headers <- attr(d, "original_headers")
  if (!is.null(original_headers)) names(d) <- original_headers
  layout <- stitch_peak_layout(d, orientation, metadata_ids, sample_column)
  orientation <- layout$orientation
  if (orientation == "features") {
    features <- as.character(d[[1L]]); ids <- names(d)[-1L]
    positions <- seq_along(ids)
    v <- as.matrix(d[-1L])
    labels <- normalize_label(features)
    annotation <- labels %in% c("sampletype", "batch")
    if (sum(labels %in% "batch") > 1L) stop("More than one batch annotation row was found.")
    batch <- if (any(labels == "batch")) as.character(v[which(labels == "batch")[1L], ]) else rep("", length(ids))
    v <- v[!annotation, , drop = FALSE]; features <- features[!annotation]
  } else {
    ids <- as.character(d[[layout$sample_index]])
    positions <- attr(d, "stitch_source_positions") %||% seq_along(ids)
    labels <- normalize_label(names(d))
    annotation <- labels %in% c("sampletype", "batch")
    batch <- if (any(labels == "batch")) as.character(d[[which(labels == "batch")[1L]]]) else rep("", length(ids))
    if (sum(labels %in% "batch") > 1L) stop("More than one batch annotation column was found.")
    columns <- setdiff(seq_len(ncol(d)), c(layout$sample_index, which(annotation)))
    features <- names(d)[columns]; v <- t(as.matrix(d[columns]))
  }
  if (!length(features) || !length(ids) || anyNA(features) || any(!nzchar(trimws(features))) ||
      anyNA(ids) || any(!nzchar(trimws(ids)))) stop("Feature and sample identifiers must be nonempty.")
  text <- trimws(as.vector(v)); missing <- is.na(text) | text %in% c("", "NA", "N/A")
  values <- suppressWarnings(as.numeric(text))
  bad <- !missing & (!grepl(measurement_number_pattern(), text) | !is.finite(values))
  if (any(bad)) stop("Invalid peak-area measurement(s); first value: ", text[which(bad)[1L]])
  values[missing] <- NA_real_
  x <- matrix(values, nrow(v), ncol(v), dimnames = list(NULL, paste0("occ_", seq_along(ids))))
  import <- attr(d, "stitch_import")
  import$Orientation <- orientation
  import$Sample_ID_column <- if (orientation == "features") "Column headers" else names(d)[layout$sample_index]
  list(x = x, features = features, import = import, samples = data.frame(Occurrence = colnames(x),
    Input_ID = trimws(ids), Position = positions, Data_batch = batch, stringsAsFactors = FALSE))
}

stitch_review_dataset <- function(peak, metadata, id_column, mls_column, method,
                                id_type = "MLA", blank = "Blank", qc = "QC") {
  if (!all(c(id_column, mls_column) %in% names(metadata))) stop("Select valid metadata ID columns.")
  if (anyDuplicated(names(metadata)) || any(!nzchar(names(metadata)))) stop("Metadata headers must be unique and nonempty.")
  m <- metadata
  m[[id_column]] <- trimws(as.character(m[[id_column]]))
  m[[mls_column]] <- trimws(as.character(m[[mls_column]]))
  valid <- function(z) !is.na(z) & !z %in% c("", "NA", "N/A")
  samples <- peak$samples
  samples$Method <- method
  samples$Input_ID_type <- id_type
  samples$Role <- ifelse(grepl(blank, samples$Input_ID, ignore.case = TRUE), "Blank",
    ifelse(grepl(qc, samples$Input_ID, ignore.case = TRUE), "QC", "Study"))
  choices <- lapply(samples$Input_ID, function(id) {
    out <- if (id_type == "MLS") id else m[[mls_column]][valid(m[[id_column]]) & m[[id_column]] == id]
    unique(out[valid(out)])
  })
  samples$MLS <- vapply(choices, function(z) if (length(z) == 1L) z else "", character(1))
  samples$Mapping <- vapply(choices, function(z) if (!length(z)) "Unmapped" else if (length(z) > 1L) "Conflicting MLA mapping" else "Matched", character(1))
  samples$Total_input_signal <- apply(peak$x, 2, function(v) sum(pmax(v, 0), na.rm = TRUE))
  samples$Missing_features <- colSums(is.na(peak$x))
  counts <- table(samples$MLS[samples$Role == "Study" & nzchar(samples$MLS)])
  repeated <- samples$Role == "Study" & samples$MLS %in% names(counts)[counts > 1L]
  samples$Review_issue <- ifelse(repeated, "Multiple acquisitions for MLS", samples$Mapping)
  samples$Decision <- ifelse(samples$Role != "Study" | samples$Mapping == "Unmapped", "exclude",
    ifelse(repeated | samples$Mapping == "Conflicting MLA mapping", "review", "keep"))
  list(peak = peak, metadata = m, id_column = id_column, mls_column = mls_column,
    id_type = id_type, method = method, samples = samples, mapping_choices = choices)
}

stitch_resolve_acquisitions <- function(review, decisions) {
  s <- review$samples
  required <- c("Occurrence", "MLS", "Decision")
  if (!all(required %in% names(decisions)) || anyNA(decisions[required]) ||
      anyDuplicated(decisions$Occurrence) || !setequal(s$Occurrence, decisions$Occurrence))
    stop("Every acquisition occurrence needs exactly one review decision.")
  d <- decisions[match(s$Occurrence, decisions$Occurrence), , drop = FALSE]
  if (any(!d$Decision %in% c("keep", "exclude"))) stop("Resolve every acquisition marked Review.")
  kept <- d$Decision == "keep"
  if (any(kept & s$Role != "Study")) stop("QC and blank acquisitions are excluded from the stitched study matrix.")
  for (i in which(kept)) if (!d$MLS[i] %in% review$mapping_choices[[i]])
    stop("Choose a valid submitted ID or exclude acquisition ", s$Input_ID[i], ".")
  if (anyDuplicated(d$MLS[kept])) stop("Keep at most one acquisition per MLS within ", review$method, ".")
  if (!any(kept)) stop("No study acquisitions retained for ", review$method, ".")
  s$MLS <- d$MLS; s$Decision <- d$Decision
  review$samples <- s
  review
}

# Shared sample attributes are checked across methods. Acquisition names belong
# to a method and are retained separately instead of being compared as attributes.
stitch_metadata_review <- function(reviews, ids) {
  keys <- unique(unlist(lapply(reviews, function(r) setdiff(names(r$metadata), c(r$id_column, r$mls_column)))))
  keys <- setdiff(keys, c("MLS", "Dataset", "Method", "Occurrence"))
  acquisition_names <- keys[normalize_label(keys) == "acquiredsamplename"]
  keys <- setdiff(keys, acquisition_names)
  metadata_values <- function(r, id, key) {
    if (!key %in% names(r$metadata)) return(character())
    retained <- r$samples[r$samples$Decision == "keep" & r$samples$MLS == id, , drop = FALSE]
    rows <- if (r$id_type == "MLS") r$metadata[[r$mls_column]] == id else
      r$metadata[[r$mls_column]] == id & r$metadata[[r$id_column]] %in% retained$Input_ID
    values <- as.character(r$metadata[[key]][which(rows)])
    unique(values[!is.na(values) & !trimws(values) %in% c("", "NA", "N/A")])
  }
  out <- data.frame(MLS = ids, stringsAsFactors = FALSE)
  conflicts <- list(); k <- 0L
  for (key in keys) {
    out[[key]] <- NA_character_
    for (i in seq_along(ids)) {
      values <- unique(unlist(lapply(reviews, metadata_values, id = ids[i], key = key), use.names = FALSE))
      if (length(values) == 1L) out[[key]][i] <- values
      if (length(values) > 1L) {
        k <- k + 1L
        conflicts[[k]] <- list(MLS = ids[i], Field = key, Choices = values)
      }
    }
  }
  for (r in reviews) for (key in intersect(acquisition_names, names(r$metadata))) {
    # Preserve uploaded fields even if they already use the generated label.
    column <- utils::tail(make.unique(c(names(out), paste0(r$method, "_", key))), 1L)
    out[[column]] <- vapply(ids, function(id) {
      values <- metadata_values(r, id, key)
      if (length(values)) paste(values, collapse = " | ") else NA_character_
    }, character(1))
  }
  list(metadata = out, conflicts = conflicts)
}

stitch_apply_metadata <- function(review, values = character()) {
  if (length(values) != length(review$conflicts)) stop("Resolve all metadata conflicts.")
  out <- review$metadata
  audit <- data.frame(MLS = character(), Field = character(), Selected = character())
  for (i in seq_along(review$conflicts)) {
    c <- review$conflicts[[i]]
    if (is.na(values[i]) || !values[i] %in% c$Choices) stop("Choose a value for metadata field ", c$Field, ".")
    out[[c$Field]][match(c$MLS, out$MLS)] <- values[i]
    audit <- rbind(audit, data.frame(MLS = c$MLS, Field = c$Field, Selected = values[i]))
  }
  list(metadata = out, audit = audit)
}

stitch_feature_class <- function(features) {
  # Read the complete class token; Cer must not also match GlcCer.
  trimws(sub("[[:space:](].*$", "", features))
}

stitch_metabolite_names <- function(identifiers) {
  # Approval still matches original identifiers; cleanup only groups approved
  # signals. Repeated trailing tokens cover names such as Acetyl-CoA_1_neg.
  sub("(_(1|2|3|pos|neg|1pos|1neg))+$", "", identifiers)
}

stitch_select_presence_signals <- function(dat, source, presence_filter) {
  audit <- source
  approved <- source$Lipid_original %in% presence_filter$approved_identifiers
  if (!any(approved)) stop("Peak-picking notes retain no nonstandard analysis features.")
  audit$Lipid <- NA_character_
  audit$Lipid[approved] <- stitch_metabolite_names(source$Lipid_original[approved])
  if (any(trimws(audit$Lipid[approved]) == "")) stop("Peak-picking suffix removal produced an empty metabolite name.")
  totals <- rowSums(as.matrix(dat[approved, -1L, drop = FALSE]), na.rm = TRUE)
  if (any(!is.finite(totals))) stop("A peak-picking signal total exceeds the finite numeric range.")
  audit$Signal_total <- NA_real_
  audit$Signal_total[approved] <- totals
  audit$Decision <- ifelse(approved, "duplicate_discarded", "not_approved")
  rows <- which(approved)
  ranked <- rows[order(-totals, source$Source_feature_index[rows])]
  winners <- sort(ranked[!duplicated(audit$Lipid[ranked])])
  audit$Decision[winners] <- "retained"
  kept <- dat[winners, , drop = FALSE]
  kept$Lipid <- audit$Lipid[winners]
  rownames(audit) <- NULL
  list(data = kept, audit = audit)
}

stitch_preprocess <- function(review, ids, settings, notes_path = NULL) {
  s <- stitch_validate_settings(settings)
  kept <- review$samples[review$samples$Decision == "keep", , drop = FALSE]
  at <- match(ids, kept$MLS)
  if (anyNA(at)) stop("Matched MLS samples are unavailable in ", review$method, ".")
  x <- review$peak$x[, match(kept$Occurrence[at], colnames(review$peak$x)), drop = FALSE]
  colnames(x) <- ids
  features <- review$peak$features
  audit <- data.frame(Stage = "Input", Features = nrow(x), Samples = ncol(x), Detail = "Reviewed matched study samples")
  note <- function(stage, detail = "") {
    audit <<- rbind(audit, data.frame(Stage = stage, Features = nrow(x), Samples = ncol(x), Detail = detail))
  }
  feature_audit <- data.frame()
  cleanup_exclusions <- data.frame(Compound = character(), Reason = character())
  removed_na <- data.frame(Compound = character(), x[FALSE, , drop = FALSE], check.names = FALSE)
  if (!s$prepared) {
    negative <- sum(x < 0, na.rm = TRUE); x[!is.na(x) & x < 0] <- 0
    note("Negative values set to zero", as.character(negative))
    retained <- !grepl("d7_SPLASH", features, fixed = TRUE)
    cleanup_exclusions <- rbind(cleanup_exclusions,
      data.frame(Compound = features[!retained], Reason = rep("d7_SPLASH standard", sum(!retained))))
    x <- x[retained, , drop = FALSE]; features <- features[retained]
    note("Standards removed", paste(sum(!retained), "d7_SPLASH features"))
    if (s$annotation) {
      if (is.null(notes_path)) stop("Upload peak-picking annotations for ", review$method, ".")
      source <- data.frame(Source_feature_index = seq_along(features), Source_axis = "Imported feature",
        Source_position = seq_along(features), Lipid_original = features, stringsAsFactors = FALSE)
      opts <- default_settings(); opts$data_type <- "metabolomics"
      filter <- inspect_presence_notes(notes_path, basename(notes_path), source, opts)
      # Stitching excludes controls throughout preprocessing; Processing keeps
      # its own control-sample scope unchanged.
      dat <- data.frame(Lipid = features, x, check.names = FALSE)
      selected <- stitch_select_presence_signals(dat, source, filter)
      features <- selected$data$Lipid
      x <- as.matrix(selected$data[, seq_len(length(ids)) + 1L, drop = FALSE]); storage.mode(x) <- "double"
      feature_audit <- selected$audit
      note("TCM annotation approval and signal selection", "Exact Y approval; trailing signal/polarity suffixes removed; largest total across matched study acquisitions only; ties keep the first input signal")
    }
    # Like the supplied cleanup function and Processing, remove all-missing
    # rows before shared adduct cleanup. Zero remains a measured value here.
    all_missing <- rowSums(!is.na(x)) == 0L
    removed_na <- data.frame(Compound = features[all_missing], x[all_missing, , drop = FALSE], check.names = FALSE)
    cleanup_exclusions <- rbind(cleanup_exclusions,
      data.frame(Compound = features[all_missing], Reason = rep("All matched-study measurements missing", sum(all_missing))))
    x <- x[!all_missing, , drop = FALSE]; features <- features[!all_missing]
    note("All-missing features removed", as.character(sum(all_missing)))
    if (!s$annotation) {
      opts <- default_settings()
      opts$data_type <- if (review$method %in% c("TCMU", "TCM", "SCFA")) "metabolomics" else "lipidomics"
      names <- clean_feature_names(features, opts)
      feature_audit <- data.frame(Original = features, Feature = names$cleaned)
      features <- names$cleaned
      note("Feature name cleanup")
    }
    if (!nrow(x)) stop("No features remain in ", review$method, ".")
    x[is.na(x)] <- 0
    if (s$intensity) x[x < s$threshold] <- 0
    note("Intensity filtering", if (s$intensity) paste("Inclusive cutoff", s$threshold) else "Disabled; zero and missing remain nondetections")
    retain <- rowSums(x > 0) > 0
    if (s$missing_filter) retain <- retain & rowMeans(x > 0) >= s$presence
    x <- x[retain, , drop = FALSE]; features <- features[retain]
    note("Detection filtering", if (s$missing_filter) paste("Minimum proportion", s$presence) else "Disabled; all-undetected features removed")
    if (!nrow(x)) stop("No features pass preprocessing in ", review$method, ".")
    imputed <- x == 0
    if (s$impute) {
      minimum <- apply(x, 1, function(v) min(v[v > 0]))
      replacements <- matrix(minimum * s$fraction, nrow(x), ncol(x))
      x[imputed] <- replacements[imputed]
    } else {
      x[imputed] <- NA_real_; imputed[,] <- FALSE
    }
    note("Imputation", if (s$impute) paste(sum(imputed), "cells; fraction of feature minimum", s$fraction) else "Disabled; nondetections remain missing")
  } else {
    if (anyDuplicated(features)) stop("Prepared feature identifiers must be unique in ", review$method, ".")
    imputed <- matrix(FALSE, nrow(x), ncol(x), dimnames = dimnames(x))
    note("Prepared data", "Measurements and feature identifiers retained")
  }
  rownames(x) <- rownames(imputed) <- features
  before <- x
  factors <- rep(1, ncol(x)); names(factors) <- colnames(x)
  if (s$normalization == "tsn") {
    totals <- colSums(x)
    if (any(!is.finite(totals) | totals <= 0)) stop("TSN requires complete data and positive sample totals.")
    factors <- mean(totals) / totals
    x <- sweep(x, 2, factors, "*")
  }
  note("Within-method normalization", s$normalization)
  list(x = x, before_normalization = before, imputed = imputed, settings = s,
    method = review$method, audit = audit, feature_audit = feature_audit,
    cleanup_exclusions = cleanup_exclusions, removed_na = removed_na,
    factors = data.frame(MLS = ids, Multiplier = unname(factors)),
    features = data.frame(Feature = features, Class = stitch_feature_class(features)))
}

stitch_bind <- function(a, b, factors) {
  if (!identical(colnames(a$x), colnames(b$x))) stop("MLS sample order must match before stitching.")
  if (length(factors) != ncol(a$x) || any(!is.finite(factors) | factors <= 0)) stop("Invalid stitching multipliers.")
  x <- rbind(a$x, sweep(b$x, 2, factors, "*"))
  if (any(is.infinite(x))) stop("Scaling exceeds the finite numeric range. Review measurements and factors.")
  features <- data.frame(Feature_ID = paste0("feature_", seq_len(nrow(x))),
    Compound = c(rownames(a$x), rownames(b$x)), Dataset = rep(c("A", "B"), c(nrow(a$x), nrow(b$x))),
    Method = rep(c(a$method, b$method), c(nrow(a$x), nrow(b$x))), stringsAsFactors = FALSE)
  rownames(x) <- features$Feature_ID
  list(x = x, features = features, factors = data.frame(MLS = colnames(x), Multiplier = unname(factors)))
}

stitch_fit_pca <- function(data, transform = "none", scaling = "unit") {
  transform <- match.arg(transform, c("none", "log2"))
  scaling <- match.arg(scaling, c("unit", "pareto", "center", "none"))
  x <- t(data$x)
  if (nrow(x) < 3L || any(!is.finite(x))) stop("PCA needs at least three matched samples and complete finite values.")
  if (transform == "log2") {
    if (any(x <= 0)) stop("Log2 PCA requires strictly positive values.")
    x <- log2(x)
  }
  sd <- apply(x, 2, stats::sd)
  keep <- is.finite(sd) & sd > sqrt(.Machine$double.eps)
  if (sum(keep) < 2L) stop("PCA needs at least two varying features.")
  x <- x[, keep, drop = FALSE]
  if (scaling != "none") x <- sweep(x, 2, colMeans(x), "-")
  divisor <- switch(scaling, unit = sd[keep], pareto = sqrt(sd[keep]), rep(1, sum(keep)))
  x <- sweep(x, 2, divisor, "/")
  fit <- stats::prcomp(x, center = FALSE, scale. = FALSE)
  if (ncol(fit$x) < 2L || fit$sdev[2L] <= max(fit$sdev) * sqrt(.Machine$double.eps))
    stop("PCA needs at least two nondegenerate components for stitching diagnostics.")
  list(model = fit, analysis_matrix = x, features = data$features[keep, , drop = FALSE],
    excluded = data$features[!keep, , drop = FALSE], transform = transform, scaling = scaling,
    variance = 100 * fit$sdev^2 / sum(fit$sdev^2))
}

stitch_agreement <- function(pca, handle, shared) {
  f <- pca$features; r <- pca$model$rotation
  records <- lapply(setdiff(shared, handle), function(compound) {
    ia <- which(f$Compound == compound & f$Dataset == "A")
    ib <- which(f$Compound == compound & f$Dataset == "B")
    if (length(ia) != 1L || length(ib) != 1L || ncol(r) < 2L) return(NULL)
    a <- r[ia, 1:2]; b <- r[ib, 1:2]
    da <- sqrt(sum(a^2)); db <- sqrt(sum(b^2))
    if (da <= .Machine$double.eps || db <= .Machine$double.eps) return(NULL)
    cosine <- max(-1, min(1, sum(a * b) / da / db))
    # Avoid amplifying machine rounding into a nonzero acos error for identical
    # paired loadings (and consequently breaking a genuine handle-score tie).
    if (abs(1 - abs(cosine)) < 16 * .Machine$double.eps) cosine <- sign(cosine)
    angle <- acos(cosine) / (pi / 2)
    distance <- abs(log(da / db))
    data.frame(Handle = handle, Compound = compound, Angle_error = angle,
      Distance_error = distance, Agreement_score = sqrt(angle^2 + distance^2))
  })
  records <- Filter(Negate(is.null), records)
  if (!length(records)) return(data.frame(Handle = character(), Compound = character(),
    Angle_error = numeric(), Distance_error = numeric(), Agreement_score = numeric()))
  do.call(rbind, records)
}

stitch_assess <- function(a, b, classes = character(), transform = "none", scaling = "unit",
                          progress = function(...) NULL) {
  shared <- intersect(rownames(a$x), rownames(b$x))
  handles <- if (length(classes)) shared[stitch_feature_class(shared) %in% classes] else shared
  if (!length(handles)) stop("No common handles exist in the selected class scope.")
  candidates <- list(); summaries <- list(); evidence <- list()
  for (i in seq_along(handles)) {
    h <- handles[i]; progress(i / length(handles), h)
    ans <- tryCatch({
      numerator <- a$x[h, ]; denominator <- b$x[h, ]
      if (any(!is.finite(numerator) | numerator <= 0 | !is.finite(denominator) | denominator <= 0))
        stop("Handle values must be finite and positive for every matched sample.")
      data <- stitch_bind(a, b, numerator / denominator)
      pca <- stitch_fit_pca(data, transform, scaling)
      ev <- stitch_agreement(pca, h, shared)
      score <- if (nrow(ev) >= 2L) mean(ev$Agreement_score) + 1.5 * stats::sd(ev$Agreement_score) else NA_real_
      list(data = data, pca = pca, evidence = ev, score = score)
    }, error = function(e) e)
    if (inherits(ans, "error")) {
      summaries[[i]] <- data.frame(Handle = h, Overall_score = NA_real_, Evaluation_metabolites = 0L,
        Imputed_handle_cells = sum(a$imputed[h, ]) + sum(b$imputed[h, ]), Status = conditionMessage(ans))
    } else {
      candidates[[h]] <- ans; evidence[[h]] <- ans$evidence
      summaries[[i]] <- data.frame(Handle = h, Overall_score = ans$score, Evaluation_metabolites = nrow(ans$evidence),
        Imputed_handle_cells = sum(a$imputed[h, ]) + sum(b$imputed[h, ]),
        Status = if (is.finite(ans$score)) "Assessed" else "Insufficient paired loadings for ranking")
    }
  }
  ranking <- do.call(rbind, summaries)
  ranking <- ranking[order(ranking$Overall_score, ranking$Handle, na.last = TRUE), , drop = FALSE]
  rownames(ranking) <- NULL
  finite <- is.finite(ranking$Overall_score)
  optimal <- if (any(finite)) ranking$Handle[finite & abs(ranking$Overall_score - min(ranking$Overall_score[finite])) < 1e-10] else character()
  ev <- Filter(function(x) nrow(x) > 0L, evidence)
  list(route = "handle", candidates = candidates, ranking = ranking,
    evidence = if (length(ev)) do.call(rbind, ev) else stitch_agreement(list(features = data.frame()), "", character()),
    optimal = optimal, shared = shared, classes = classes, transform = transform, scaling = scaling)
}

stitch_reference_total <- function(a, b, transform = "none", scaling = "unit") {
  if (a$settings$normalization != "none" || b$settings$normalization != "none")
    stop("Reference-total stitching requires inputs before within-method normalization.")
  totals <- colSums(a$x)
  if (any(!is.finite(totals) | totals <= 0)) stop("Reference totals must be finite and positive.")
  factor <- mean(totals) / totals
  an <- a; an$x <- sweep(a$x, 2, factor, "*")
  data <- stitch_bind(an, b, factor)
  data$factors$Reference_total <- unname(totals)
  data$factors$Target_total <- mean(totals)
  data$pca <- tryCatch(stitch_fit_pca(data, transform, scaling), error = function(e) list(error = conditionMessage(e)))
  list(route = "total", data = data, shared = intersect(rownames(a$x), rownames(b$x)),
    transform = transform, scaling = scaling)
}

stitch_finalize <- function(data, shared, overlap = "B", overrides = NULL) {
  overlap <- match.arg(overlap, c("A", "B", "both", "custom"))
  keep <- rep(TRUE, nrow(data$x))
  for (compound in shared) {
    preference <- if (overlap == "custom") overrides[[compound]] else overlap
    if (is.null(preference) || !preference %in% c("A", "B", "both")) stop("Choose a source for every overlapping compound.")
    if (preference != "both") keep[data$features$Compound == compound & data$features$Dataset != preference] <- FALSE
  }
  out <- data; out$x <- data$x[keep, , drop = FALSE]; out$features <- data$features[keep, , drop = FALSE]
  out
}

stitch_agreement_points <- function(assessment) {
  ev <- assessment$evidence
  handles <- rev(assessment$ranking$Handle[assessment$ranking$Handle %in% ev$Handle])
  ev$Handle_axis <- match(ev$Handle, handles)
  ev$Plot_x <- ev$Agreement_score
  # Deterministic display-only jitter keeps native hover hit-testing aligned
  # with both the on-screen plot and static report figures, without RNG changes.
  ev$Plot_y <- ev$Handle_axis + ((seq_len(nrow(ev)) * .61803398875) %% 1 - .5) * .26
  ev[is.finite(ev$Plot_x) & is.finite(ev$Plot_y), , drop = FALSE]
}

stitch_diagnostic_plots <- function(assessment, selected = "") {
  if (assessment$route != "handle") return(list())
  r <- assessment$ranking; ev <- assessment$evidence
  plots <- list()
  if (nrow(ev)) {
    points <- stitch_agreement_points(assessment)
    handles <- rev(r$Handle[r$Handle %in% points$Handle])
    plots$agreement <- ggplot2::ggplot(points, ggplot2::aes(x = .data$Plot_x, y = .data$Handle_axis, group = .data$Handle)) +
      ggplot2::geom_boxplot(orientation = "y", width = .6, outlier.shape = NA, fill = "#edf6f8", colour = "#176d80") +
      ggplot2::geom_point(ggplot2::aes(y = .data$Plot_y), size = 3.4, alpha = .72, colour = "#176d80") +
      ggplot2::scale_y_continuous(breaks = seq_along(handles), labels = handles) + ggplot2::theme_minimal() +
      ggplot2::labs(y = NULL, x = "Agreement score", title = "Agreement across shared metabolites")
  }
  r <- r[is.finite(r$Overall_score), , drop = FALSE]
  if (nrow(r)) {
    r$Choice <- ifelse(r$Handle == selected & !r$Handle %in% assessment$optimal, "Manual selection",
      ifelse(r$Handle %in% assessment$optimal, "Optimal", "Other"))
    r$Handle <- factor(r$Handle, levels = rev(r$Handle))
    plots$ranking <- ggplot2::ggplot(r, ggplot2::aes(x = .data$Overall_score, y = .data$Handle, colour = .data$Choice)) +
      ggplot2::geom_point(size = 3) + ggplot2::theme_minimal() +
      ggplot2::scale_colour_manual(values = c(Optimal = "#176d80", `Manual selection` = "#b07a16", Other = "#9aa9b6")) +
      ggplot2::labs(x = "Overall score", y = NULL, colour = NULL, title = "Handle ranking")
  }
  plots
}

stitch_pca_scree <- function(pca) {
  pcs <- stitch_visual_pcs(pca)
  d <- data.frame(PC = factor(pcs, levels = pcs), Percent = pca$variance[match(pcs, colnames(pca$model$x))])
  ggplot2::ggplot(d, ggplot2::aes(x = .data$PC, y = .data$Percent)) +
    ggplot2::geom_col(fill = "#176d80", width = 0.45) + ggplot2::theme_minimal() +
    ggplot2::labs(title = "PCA components explaining at least 5%", y = "Contribution (%)")
}

stitch_pca_plots <- function(pca, metadata, color = "", shape = "", axes = NULL) {
  if (!is.null(pca$error)) return(list())
  axes <- stitch_pca_axes(pca, axes)
  if (length(axes) < 2L) return(list(scree = stitch_pca_scree(pca)))
  pcs <- colnames(pca$model$x)
  if (length(axes) != 2L || !all(axes %in% pcs) || axes[1] == axes[2]) stop("Choose two different available PCs.")
  if (!all(c(color, shape)[nzchar(c(color, shape))] %in% names(metadata))) stop("Choose available metadata fields.")
  if (nzchar(shape) && length(unique(metadata[[shape]][!is.na(metadata[[shape]])])) > 6L)
    stop("Shape supports at most six metadata categories. Choose another field or None.")
  d <- data.frame(MLS = rownames(pca$model$x), pca$model$x, check.names = FALSE)
  at <- match(d$MLS, metadata$MLS)
  d$Color <- if (nzchar(color)) metadata[[color]][at] else "All samples"
  d$Shape <- if (nzchar(shape)) metadata[[shape]][at] else "All samples"
  if (nzchar(color)) {
    numeric <- suppressWarnings(as.numeric(d$Color))
    if (any(!is.na(d$Color)) && all(is.finite(numeric[!is.na(d$Color)]))) d$Color <- numeric
  }
  label <- function(pc) paste0(pc, " (", round(pca$variance[match(pc, pcs)], 1), "%)")
  scores <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[axes[1]]], y = .data[[axes[2]]]))
  if (nzchar(color) && nzchar(shape)) scores <- scores + ggplot2::geom_point(ggplot2::aes(colour = .data$Color, shape = .data$Shape), size = 3)
  else if (nzchar(color)) scores <- scores + ggplot2::geom_point(ggplot2::aes(colour = .data$Color), size = 3)
  else if (nzchar(shape)) scores <- scores + ggplot2::geom_point(ggplot2::aes(shape = .data$Shape), colour = "#176d80", size = 3)
  else scores <- scores + ggplot2::geom_point(colour = "#176d80", size = 3)
  scores <- scores + ggplot2::theme_minimal() + ggplot2::labs(x = label(axes[1]), y = label(axes[2]), title = "PCA scores")
  if (nzchar(color)) scores <- scores + ggplot2::labs(colour = color)
  if (nzchar(shape)) scores <- scores + ggplot2::labs(shape = shape)
  l <- data.frame(pca$features, pca$model$rotation, check.names = FALSE)
  loadings <- ggplot2::ggplot(l, ggplot2::aes(x = .data[[axes[1]]], y = .data[[axes[2]]], colour = .data$Method)) +
    ggplot2::geom_point(alpha = .8, size = 2.3) + ggplot2::theme_minimal() +
    ggplot2::scale_colour_manual(values = stitch_loading_palette(pca)) +
    ggplot2::labs(x = label(axes[1]), y = label(axes[2]), title = "PCA loadings")
  list(scores = scores, loadings = loadings, scree = stitch_pca_scree(pca))
}
