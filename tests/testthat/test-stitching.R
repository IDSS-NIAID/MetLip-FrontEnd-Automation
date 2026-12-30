stitch_test_review <- function(method = "TCMU", multiplier = 1, duplicate = FALSE) {
  ids <- paste0("MLA_", seq_len(if (duplicate) 7 else 6))
  mls <- paste0("MLS_", c(1:6, if (duplicate) 1))
  values <- outer(1:8, seq_along(ids), function(i, j) 20000 + 500 * i^2 + 800 * j^2 + 3000 * sin(i * j)) * multiplier
  features <- c("Cer(1)", "Cer(2)", "GlcCer(1)", "GlcCer(2)", "F5", "F6", "F7", "F8")
  peak <- list(x = values, features = features, samples = data.frame(Occurrence = paste0("occ_", seq_along(ids)),
    Input_ID = ids, Position = seq_along(ids), Data_batch = "one"))
  colnames(peak$x) <- peak$samples$Occurrence
  meta <- data.frame(MLA = ids, MLS = mls, Condition = rep(c("C", "T"), length.out = length(ids)))
  stitch_review_dataset(peak, meta, "MLA", "MLS", method)
}

stitch_test_prepared <- function(method = "TCMU", multiplier = 1) {
  r <- stitch_test_review(method, multiplier)
  r <- stitch_resolve_acquisitions(r, r$samples)
  stitch_preprocess(r, paste0("MLS_", 1:6), list(prepared = TRUE))
}

test_that("duplicate acquisitions require a decision before submitted-ID grouping", {
  r <- stitch_test_review(duplicate = TRUE)
  expect_equal(sum(r$samples$Decision == "review"), 2)
  expect_error(stitch_resolve_acquisitions(r, r$samples), "Resolve every")
  d <- r$samples; d$Decision <- "keep"
  expect_error(stitch_resolve_acquisitions(r, d), "at most one")
  d$Decision[7] <- "exclude"
  r <- stitch_resolve_acquisitions(r, d)
  p <- stitch_preprocess(r, paste0("MLS_", 1:6), list(prepared = TRUE))
  expect_equal(unname(p$x[, 1]), unname(r$peak$x[, 1]))
  expect_equal(ncol(p$x), 6)
})

test_that("conflicting acquired-ID mappings and metadata are resolved explicitly", {
  r <- stitch_test_review()
  m <- r$metadata
  m <- rbind(m, transform(m[1, ], MLS = "MLS_2"))
  z <- stitch_review_dataset(r$peak, m, "MLA", "MLS", "TCMU")
  expect_equal(z$samples$Mapping[1], "Conflicting MLA mapping")
  expect_error(stitch_resolve_acquisitions(z, z$samples), "Resolve every")
  d <- z$samples; d$MLS[1] <- "MLS_1"; d$Decision[1] <- "keep"
  z <- stitch_resolve_acquisitions(z, d)
  z2 <- stitch_test_review("SCFA"); z2$metadata$Condition[1] <- "different"
  meta <- stitch_metadata_review(list(z, z2), paste0("MLS_", 1:6))
  expect_length(meta$conflicts, 1)
  expect_error(stitch_apply_metadata(meta), "Resolve all")
  expect_equal(stitch_apply_metadata(meta, "different")$metadata$Condition[1], "different")
})

test_that("method-specific acquisition names preserve selected rows and uploaded columns", {
  a <- stitch_test_review("TBL"); b <- stitch_test_review("LM")
  a$metadata[["Acquired Sample Name"]] <- paste0("A", 1:6)
  b$metadata[["acquired_sample_name"]] <- paste0("B", 1:6)
  a$metadata[["TBL_Acquired Sample Name"]] <- "Existing attribute"
  a$samples$Decision[1] <- "exclude"
  a$metadata[["Acquired Sample Name"]][2] <- NA_character_
  extra <- a$metadata[3, ]; extra[["Acquired Sample Name"]] <- "Alternative A3"
  a$metadata <- rbind(a$metadata, extra)
  review <- stitch_metadata_review(list(a, b), paste0("MLS_", c(3, 1, 2)))
  expect_length(review$conflicts, 0)
  meta <- stitch_apply_metadata(review)$metadata
  expect_identical(meta$MLS, paste0("MLS_", c(3, 1, 2)))
  expect_identical(meta[["TBL_Acquired Sample Name"]], c("Existing attribute", NA_character_, "Existing attribute"))
  expect_identical(meta[["TBL_Acquired Sample Name.1"]], c("A3 | Alternative A3", NA_character_, NA_character_))
  expect_identical(meta[["LM_acquired_sample_name"]], c("B3", "B1", "B2"))
})

test_that("wide import preserves duplicate occurrences and both orientations", {
  file <- tempfile(fileext = ".csv"); on.exit(unlink(file))
  writeLines(c("Compound,MLA1,MLA1", "F1,10,20", "F2,30,40"), file)
  r <- stitch_read_peak(file)
  expect_equal(r$samples$Input_ID, c("MLA1", "MLA1"))
  expect_false(anyDuplicated(colnames(r$x)) > 0)
  writeLines(c("ID,F1,F2,batch", "MLA1,10,30,01", "MLA2,20,40,02"), file)
  z <- stitch_read_peak(file, "samples")
  expect_equal(unname(z$x), matrix(c(10, 30, 20, 40), 2))
  expect_equal(z$samples$Data_batch, c("01", "02"))
})

test_that("TCM annotation approval and signal selection precede filtering", {
  r <- stitch_test_review()
  r$peak$features <- c("Lactate_1", "Lactate_2", "Succinate", "Rejected", "F5", "F6", "F7", "F8")
  r$peak$x[1, ] <- c(10000, 10000, 10000, 1, NA, 1)
  r$peak$x[2, ] <- rep(40000, 6)
  path <- tempfile(fileext = ".csv"); on.exit(unlink(path))
  utils::write.csv(data.frame(Metabolite = r$peak$features, Present = c("Y", "Y", "Y", "N", rep("Y", 4))), path, row.names = FALSE)
  p <- stitch_preprocess(r, paste0("MLS_", 1:6), list(annotation = TRUE), path)
  expect_true("Lactate" %in% rownames(p$x))
  expect_false(any(c("Rejected", "Lactate_1", "Lactate_2") %in% rownames(p$x)))
  expect_equal(unname(p$x["Lactate", ]), rep(40000, 6))
  expect_equal(p$feature_audit$Decision[2], "retained")
  r$peak$features[1:2] <- c("A", "B")
  r$peak$x[1, ] <- c(10000, 10000, 10000, 9999, 0, NA)
  p <- stitch_preprocess(r, paste0("MLS_", 1:6), list())
  expect_equal(unname(p$x["A", ]), c(10000, 10000, 10000, 2000, 2000, 2000))
  expect_equal(sum(p$imputed["A", ]), 3)
})

test_that("annotation names lose stacked suffixes before highest-total signal selection", {
  r <- stitch_test_review()
  r$peak$features <- c("Malate_2", "Malate_1_neg", "5-Oxoproline_neg", "Acetyl-CoA_1_neg",
    "Acetyl-CoA_2_pos", "Rejected_1_neg", "Tie_1_neg", "Tie_2_pos")
  for (i in seq_len(8)) r$peak$x[i, ] <- c(20000, 30000, 22000, 40000, 35000, 1e6, 25000, 25000)[i]
  path <- tempfile(fileext = ".csv"); on.exit(unlink(path))
  utils::write.csv(data.frame(Metabolite = r$peak$features,
    Present = c(rep("Y", 5), "y", "Y", "Y")), path, row.names = FALSE)
  p <- stitch_preprocess(r, paste0("MLS_", 1:6),
    list(annotation = TRUE, intensity = FALSE, missing_filter = FALSE, impute = FALSE), path)
  expect_identical(rownames(p$x), c("Malate", "5-Oxoproline", "Acetyl-CoA", "Tie"))
  expect_equal(unname(p$x[, 1]), c(30000, 22000, 40000, 25000))
  expect_identical(p$feature_audit$Lipid_original, r$peak$features)
  expect_identical(p$feature_audit$Decision,
    c("duplicate_discarded", "retained", "retained", "retained", "duplicate_discarded",
      "not_approved", "retained", "duplicate_discarded"))
  expect_equal(p$feature_audit$Signal_total[c(2, 4)], c(180000, 240000))
  expect_identical(stitch_metabolite_names(c("Malate_2", "5-Oxoproline_neg", "Acetyl-CoA_1_neg",
    "X_1pos", "Y_1neg", "Glucose_6_phosphate")),
    c("Malate", "5-Oxoproline", "Acetyl-CoA", "X", "Y", "Glucose_6_phosphate"))
  # The shared Processing name cleaner keeps its existing behavior.
  expect_identical(tcm_metabolite_names("Acetyl-CoA_1_neg"), "Acetyl-CoA_1_neg")
  r$peak$features[1] <- "_neg"
  utils::write.csv(data.frame(Metabolite = "_neg", Present = "Y"), path, row.names = FALSE)
  expect_error(stitch_preprocess(r, paste0("MLS_", 1:6), list(annotation = TRUE), path), "empty metabolite name")
})

test_that("reference total factors are transferred once to BOTH methods", {
  a <- stitch_test_prepared("TBL"); b <- stitch_test_prepared("LM", .07)
  out <- stitch_reference_total(a, b)
  factors <- mean(colSums(a$x)) / colSums(a$x)
  expect_equal(unname(out$data$x[1:8, ]), unname(sweep(a$x, 2, factors, "*")))
  expect_equal(unname(out$data$x[9:16, ]), unname(sweep(b$x, 2, factors, "*")))
  expect_equal(colSums(out$data$x[9:16, ]) / colSums(out$data$x[1:8, ]), rep(.07, 6), ignore_attr = TRUE)
  a$settings$normalization <- "tsn"
  expect_error(stitch_reference_total(a, b), "before within-method")
  a$settings$normalization <- "none"; a$x[,] <- 0
  expect_error(stitch_reference_total(a, b), "positive")
})

test_that("Stitching signal selection excludes controls throughout preprocessing", {
  r <- stitch_test_review()
  r$peak$features[1:2] <- c("Lactate_1", "Lactate_2")
  r$peak$x[1, ] <- 20000; r$peak$x[2, ] <- 30000
  control <- rep(100, 8); control[1] <- 1e7
  r$peak$x <- cbind(r$peak$x, occ_7 = control)
  r$peak$samples <- rbind(r$peak$samples, data.frame(Occurrence = "occ_7", Input_ID = "QC_1", Position = 7L, Data_batch = "one"))
  r <- stitch_review_dataset(r$peak, r$metadata, "MLA", "MLS", "TCMU")
  notes <- tempfile(fileext = ".csv"); on.exit(unlink(notes))
  utils::write.csv(data.frame(Metabolite = r$peak$features, Present = "Y"), notes, row.names = FALSE)
  p <- stitch_preprocess(r, paste0("MLS_", 1:6), list(annotation = TRUE), notes)
  expect_equal(unname(p$x["Lactate", ]), rep(30000, 6))
  expect_equal(ncol(p$x), 6)
})

test_that("optional filters and imputation are independent", {
  r <- stitch_test_review()
  r$peak$x[1, ] <- c(100, 200, 0, NA, 0, 0)
  p <- stitch_preprocess(r, paste0("MLS_", 1:6), list(intensity = FALSE, missing_filter = FALSE, impute = FALSE))
  expect_equal(unname(p$x[1, 1:2]), c(100, 200))
  expect_true(all(is.na(p$x[1, 3:6])))
  expect_false(any(p$imputed))
  expect_error(stitch_preprocess(r, paste0("MLS_", 1:6), list(intensity = FALSE,
    missing_filter = FALSE, impute = FALSE, normalization = "tsn")), "complete data")
  p <- stitch_preprocess(r, paste0("MLS_", 1:6), list(intensity = FALSE, missing_filter = FALSE, normalization = "tsn"))
  expect_equal(max(colSums(p$x)) - min(colSums(p$x)), 0, tolerance = 1e-8)
})

test_that("every scoped handle is assessed and classes do not trim the data", {
  a <- stitch_test_prepared("TBL"); b <- stitch_test_prepared("GS", .1)
  b$x <- sweep(b$x, 2, c(.8, 1.1, 1.2, .9, 1.3, 1), "*")
  result <- stitch_assess(a, b, classes = "Cer")
  expect_setequal(result$ranking$Handle, c("Cer(1)", "Cer(2)"))
  expect_equal(length(result$shared), 8)
  expect_equal(nrow(result$candidates[[1]]$data$x), 16)
  expect_false(any(result$evidence$Handle == result$evidence$Compound))
  expect_true(all(result$ranking$Evaluation_metabolites == 7))
  expect_equal(nrow(stitch_assess(a, b)$ranking), 8)
  expect_gte(length(result$optimal), 1)
  tied <- stitch_assess(a, a, classes = "Cer")
  expect_equal(length(tied$optimal), 2)
  b$x["Cer(1)", 1] <- 0
  failed <- stitch_assess(a, b, classes = "Cer")
  expect_match(failed$ranking$Status[failed$ranking$Handle == "Cer(1)"], "positive")
  expect_equal(nrow(failed$ranking), 2)
})

test_that("overlap resolution uses all overlaps even with a class scope", {
  a <- stitch_test_prepared("TBL"); b <- stitch_test_prepared("GS", .1)
  assessment <- stitch_assess(a, b, "Cer")
  d <- assessment$candidates[[1]]$data
  final <- stitch_finalize(d, assessment$shared, "A")
  expect_equal(nrow(final$x), 8)
  expect_true(all(final$features$Dataset == "A"))
  final <- stitch_finalize(d, assessment$shared, "both")
  expect_equal(nrow(final$x), 16)
  choice <- stats::setNames(rep("B", 8), assessment$shared); choice[1] <- "A"
  final <- stitch_finalize(d, assessment$shared, "custom", choice)
  expect_equal(sum(final$features$Dataset == "A"), 1)
})

test_that("metadata-free PCA coloring stays uniform and constants remain exported", {
  a <- stitch_test_prepared(); b <- stitch_test_prepared("SCFA", .2)
  a$x <- a$x + outer(seq_len(nrow(a$x)), seq_len(ncol(a$x)), function(i, j) 1e5 * sin(i * j))
  a$x[1, ] <- 100
  d <- stitch_bind(a, b, rep(1, 6)); p <- stitch_fit_pca(d)
  expect_equal(nrow(p$excluded), 1)
  expect_equal(nrow(d$x), 16)
  plots <- stitch_pca_plots(p, data.frame(MLS = colnames(d$x)), color = "")
  expect_null(plots$scores$mapping$colour)
  expect_equal(plots$scores$layers[[1]]$aes_params$colour, unname(stitch_palette_colors("Dark 2", "All samples")))
  d$x[1, 1] <- NA
  expect_error(stitch_fit_pca(d), "complete finite")
})

test_that("compact report bundle preserves final numerical results and a standalone report", {
  skip_if_not_installed("jsonlite")
  expect_true(file.exists(metlip_stitching_resource("reports", "stitching_report.qmd")))
  a <- stitch_test_prepared("TBL"); b <- stitch_test_prepared("LM", .2)
  ans <- stitch_reference_total(a, b)
  r <- list(title = "Example <project>", author = "User", committed_at = "Recorded", route = "total",
    reference = "TBL", second = "LM", handle = "", optimal = character(), classes = character(),
    ranking = data.frame(), evidence = data.frame(), transform = "none", scaling = "unit", overlap = "B",
    overrides = stats::setNames(rep("B", 8), ans$shared), rationale = "Reviewed <handle> & overlap.\nKeep both method measurements.", color = "", shape = "", axes = c("PC1", "PC2"),
    final = stitch_finalize(ans$data, ans$shared, "B"), final_pca = ans$data$pca,
    metadata = data.frame(MLS = colnames(a$x), `TBL_Acquired Sample Name` = paste0("TBL_", 1:6),
      `LM_Acquired Sample Name` = paste0("LM_", 1:6), check.names = FALSE),
    metadata_audit = data.frame(), acquisitions = data.frame(),
    unmatched = data.frame(), provenance = data.frame(), preprocessing = list(a, b), plots = list())
  r$final_pca <- stitch_fit_pca(r$final)
  r$plots <- stitch_pca_plots(r$final_pca, r$metadata)
  folder <- tempfile(); dir.create(folder); on.exit(unlink(folder, recursive = TRUE))
  stitch_write_report_bundle(r, folder)
  snapshot <- stitch_report_snapshot(r)
  image_names <- if (length(snapshot$views[[1]]$pcs) >= 2L) paste0("images/01_final_selected_result_",
    c("pairs_scores", "pairs_loadings", "2d_scores", "2d_loadings"), ".jpg") else character()
  expect_setequal(list.files(folder, recursive = TRUE), c("README.txt", "report.qmd", image_names,
    paste0("data/", c("stitched_data.csv", "sample_metadata.csv", "input_files.csv", "scaling_factors.csv",
      "pca_scores.csv", "pca_loadings.csv", "pca_variance.csv"))))
  expect_identical(snapshot$review_notes, r$rationale)
  expect_false("tables" %in% names(snapshot))
  expect_false("figures" %in% names(snapshot))
  expect_false(any(c("Feature_ID", "Dataset") %in% names(stitch_wide_table(r$final))))
  expect_identical(snapshot$methods$preprocessing[[2]][2], "Bypassed (prepared input)")
  expect_identical(snapshot$header$Selected_handle, "Reference-total scaling")
  exported_metadata <- utils::read.csv(file.path(folder, "data", "sample_metadata.csv"), check.names = FALSE)
  expect_identical(exported_metadata, r$metadata)
  read_csv <- function(name) utils::read.csv(file.path(folder, "data", paste0(name, ".csv")), check.names = FALSE)
  expect_equal(read_csv("stitched_data"), stitch_wide_table(r$final))
  scores <- read_csv("pca_scores")
  expect_identical(scores$MLS, colnames(r$final$x))
  expect_equal(as.matrix(scores[-1]), unname(r$final_pca$model$x), ignore_attr = TRUE)
  loadings <- read_csv("pca_loadings")
  expect_identical(loadings$Compound, r$final_pca$features$Compound)
  expect_identical(loadings$Method, r$final_pca$features$Method)
  expect_equal(as.matrix(loadings[colnames(r$final_pca$model$rotation)]),
    unname(r$final_pca$model$rotation), ignore_attr = TRUE)
  expect_equal(read_csv("pca_variance")$Percent, r$final_pca$variance)
  expect_equal(sum(read_csv("pca_variance")$Percent), 100)
  expect_equal(read_csv("scaling_factors"), r$final$factors)
  source <- readLines(file.path(folder, "report.qmd"))
  expect_true(any(grepl("unserialize", source)))
  expect_false(any(grepl("# EMBEDDED_STITCHING_SNAPSHOT", source)))
  # The numerical exports remain available even when final PCA cannot be fitted.
  no_pca <- r; no_pca$final_pca <- list(error = "PCA needs at least two varying features.")
  no_pca_folder <- tempfile(); dir.create(no_pca_folder)
  on.exit(unlink(no_pca_folder, recursive = TRUE), add = TRUE)
  stitch_write_report_bundle(no_pca, no_pca_folder)
  expect_setequal(list.files(no_pca_folder, recursive = TRUE), c("README.txt", "report.qmd",
    paste0("data/", c("stitched_data.csv", "sample_metadata.csv", "input_files.csv", "scaling_factors.csv"))))
  expect_true(dir.exists(file.path(no_pca_folder, "images")))
  expect_match(paste(readLines(file.path(no_pca_folder, "README.txt")), collapse = "\n"),
    "PCA CSVs are unavailable: PCA needs at least two varying features.", fixed = TRUE)
  destination <- Sys.getenv("METLIP_STITCHING_TEST_REPORT", unset = "")
  if (nzchar(destination)) {
    dir.create(destination, recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(folder, "report.qmd"), file.path(destination, "report.qmd"), overwrite = TRUE)
  }
  skip_if_not_installed("knitr")
  previous_format <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = previous_format), add = TRUE)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "html")
  md <- file.path(folder, "report.md")
  withr::with_dir(folder, knitr::knit(file.path(folder, "report.qmd"), output = md, quiet = TRUE, envir = new.env(parent = globalenv())))
  text <- paste(readLines(md), collapse = "\n")
  expect_match(text, "Example &lt;project&gt;", fixed = TRUE)
  expect_match(text, "Processing methods", fixed = TRUE)
  expect_match(text, "Selection / review notes", fixed = TRUE)
  expect_match(text, "Reviewed &lt;handle&gt; &amp; overlap.\nKeep both method measurements.", fixed = TRUE)
  expect_match(text, "PCA Pairs", fixed = TRUE)
  expect_match(text, "3D PCA", fixed = TRUE)
  expect_match(text, 'class="stitch-settings"', fixed = TRUE)
  expect_false(grepl("show_table|stitched_data", text))
  expect_false(grepl("Error in", text, fixed = TRUE))
})

test_that("parent stitching module gates review and invalidates committed snapshots", {
  skip_if_not_installed("DT")
  peak_a <- tempfile(fileext = ".csv"); peak_b <- tempfile(fileext = ".csv"); meta_file <- tempfile(fileext = ".csv")
  on.exit(unlink(c(peak_a, peak_b, meta_file)))
  a <- stitch_test_review("TCMU"); b <- stitch_test_review("SCFA", .2)
  utils::write.csv(data.frame(Compound = a$peak$features, a$peak$x), peak_a, row.names = FALSE)
  utils::write.csv(data.frame(Compound = b$peak$features, b$peak$x), peak_b, row.names = FALSE)
  utils::write.csv(data.frame(MLA = paste0("occ_", 1:6), MLS = paste0("MLS_", 1:6)), meta_file, row.names = FALSE)
  shiny::testServer(stitching_server, {
    session$setInputs(shared_metadata = list(name = "meta.csv", datapath = meta_file),
      `a-peak` = list(name = "a.csv", datapath = peak_a), `b-peak` = list(name = "b.csv", datapath = peak_b),
      `a-method` = "TCMU", `b-method` = "SCFA", `a-id_column` = "MLA", `a-mls_column` = "MLS",
      `b-id_column` = "MLA", `b-mls_column` = "MLS", `a-prepared` = TRUE, `b-prepared` = TRUE,
      `a-normalization` = "none", `b-normalization` = "none", blank = "^Blank", qc = "^QC",
      reference = "A", route = "total", pre_total_confirm = TRUE, transform = "none", scaling = "unit",
      overlap = "B", color = "", shape = "", pc_x = "PC1", pc_y = "PC2", title = "Test", author = "", rationale = "Reviewed")
    session$setInputs(confirm_metadata = 1)
    session$setInputs(review_a = 1)
    session$setInputs(apply_review = 1)
    session$setInputs(review_b = 1)
    expect_length(state$review, 2)
    expect_null(state$ready)
    session$setInputs(apply_review = 2)
    expect_length(state$matched$ids, 6)
    expect_false(is.null(state$ready))
    session$setInputs(prepare = 1)
    expect_length(state$prepared, 2)
    session$setInputs(assess = 1)
    expect_equal(state$assessment$route, "total")
    session$setInputs(commit = 1)
    expect_equal(ncol(state$committed$final$x), 6)
    expect_equal(nrow(state$committed$final$x), 8)
    session$setInputs(overlap = "both")
    expect_null(state$committed)
    expect_false(is.null(state$assessment))
    session$setInputs(edit_a = 1)
    expect_null(state$ready)
    expect_null(state$assessment)
  })
})

test_that("dataset Shiny module uses only shared metadata", {
  path <- tempfile(fileext = ".csv"); other <- tempfile(fileext = ".csv")
  on.exit(unlink(c(path, other)))
  utils::write.csv(data.frame(Acquired_ID = c("A1", "A2"), Submitted_ID = c("S1", "S2")), path, row.names = FALSE)
  utils::write.csv(data.frame(Acquired_ID = "B1", Submitted_ID = "S1"), other, row.names = FALSE)
  shared <- shiny::reactiveVal(list(name = "shared.csv", datapath = path))
  shiny::testServer(stitch_dataset_server, args = list(shared_metadata = shared,
    default_method = "SCFA", default_normalization = "none"), {
    session$flushReact()
    expect_equal(nrow(metadata()), 2)
    expect_equal(spec()$method, "SCFA")
    session$setInputs(metadata = list(name = "method.csv", datapath = other))
    expect_equal(nrow(metadata()), 2)
    shared(list(name = "other.csv", datapath = other))
    session$flushReact()
    expect_equal(metadata()$Acquired_ID, "B1")
    session$setInputs(id_column = "Acquired_ID", mls_column = "Submitted_ID", intensity = FALSE,
      missing_filter = FALSE, prepared = TRUE)
    expect_true(spec()$settings$prepared)
    expect_false(spec()$settings$intensity)
    expect_false(output$peak_uploaded)
    session$setInputs(peak = list(name = "peak.csv", datapath = other))
    expect_true(output$peak_uploaded)
    expect_null(output$import_error)
  })
})

test_that("Stitching timestamps use fixed MST in winter and summer", {
  winter <- as.POSIXct("2026-12-23 19:30:00", tz = "UTC")
  summer <- as.POSIXct("2026-07-23 19:30:00", tz = "UTC")
  expect_identical(stitch_report_timestamp(winter), "2026-12-23 12:30:00 MST (UTC-07:00)")
  expect_identical(stitch_report_timestamp(summer), "2026-07-23 12:30:00 MST (UTC-07:00)")
  expect_identical(stitch_report_timestamp("2026-12-23 19:30:00 UTC"), stitch_report_timestamp(winter))
  expect_identical(stitch_report_timestamp(stitch_report_timestamp(winter)), stitch_report_timestamp(winter))
})
