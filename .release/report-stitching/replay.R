# Run from this bundle directory: Rscript replay.R
source("stitching_functions.R")
r <- readRDS("committed_result.rds")
a <- r$preprocessing[[1]]; b <- r$preprocessing[[2]]
if (r$route == "handle") {
  assessment <- stitch_assess(a, b, r$classes, r$transform, r$scaling)
  data <- assessment$candidates[[r$handle]]$data
} else {
  assessment <- stitch_reference_total(a, b, r$transform, r$scaling)
  data <- assessment$data
}
final <- stitch_finalize(data, assessment$shared, r$overlap, r$overrides)
stopifnot(isTRUE(all.equal(final$x, r$final$x)))
saveRDS(list(assessment = assessment, final = final), "replayed_result.rds")
message("Stitching reproduced from the committed prepared matrices.")
