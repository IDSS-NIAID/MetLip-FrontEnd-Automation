pkgload::load_all(".", quiet = TRUE)
example <- stitch_load_example()
cat("PAIRED:", length(example$matched$ids), "A_ONLY:", length(example$matched$only_a),
  "B_ONLY:", length(example$matched$only_b), "\n")
for (i in seq_len(2)) {
  r <- example$reviews[[i]]; p <- example$prepared[[i]]
  cat("METHOD:", p$method, "INPUT_FEATURES:", length(r$peak$features), "ACQUISITIONS:", nrow(r$samples),
    "RETAINED_FEATURES:", nrow(p$x), "SAMPLES:", ncol(p$x), "\n")
  print(table(r$samples$Role)); print(p$settings)
  stopifnot(all(is.finite(p$x) & p$x > 0))
}
cat("SHARED_FEATURES:", length(intersect(rownames(example$prepared[[1]]$x), rownames(example$prepared[[2]]$x))), "\n")
saveRDS(example, ".release/example-pair-validation.rds")
