stitch_feature_class <-
function(features) {
  # Read the complete class token; Cer must not also match GlcCer.
  trimws(sub("[[:space:](].*$", "", features))
}
stitch_bind <-
function(a, b, factors) {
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
stitch_fit_pca <-
function(data, transform = "none", scaling = "unit") {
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
stitch_agreement <-
function(pca, handle, shared) {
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
stitch_assess <-
function(a, b, classes = character(), transform = "none", scaling = "unit",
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
stitch_reference_total <-
function(a, b, transform = "none", scaling = "unit") {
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
stitch_finalize <-
function(data, shared, overlap = "B", overrides = NULL) {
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
