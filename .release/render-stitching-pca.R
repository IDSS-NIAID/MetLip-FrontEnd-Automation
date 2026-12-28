pkgload::load_all(".", quiet = TRUE)
example <- stitch_load_example()
assessment <- stitch_assess(example$prepared[[1]], example$prepared[[2]])
candidates <- stitch_top_pca(assessment)
metadata <- stitch_apply_metadata(example$matched$metadata)$metadata
for (x in candidates) cat("RANK", x$rank, x$handle, "PCS:", paste(stitch_visual_pcs(x$pca), collapse = ", "), "\n")
p <- candidates[[1]]$pca
grDevices::png(".release/pca-scores-pairs.png", width = 1200, height = 1200, res = 120)
print(stitch_pca_pairs(p, metadata, "scores")); grDevices::dev.off()
grDevices::png(".release/pca-loadings-pairs.png", width = 1200, height = 1200, res = 120)
print(stitch_pca_pairs(p, metadata, "loadings")); grDevices::dev.off()
plots <- stitch_pca_plots(p, metadata)
ggplot2::ggsave(".release/pca-2d-loadings.png", plots$loadings, width = 8, height = 6, dpi = 130)
if (length(stitch_visual_pcs(p)) >= 3L) {
  widget <- stitch_pca_3d(p, metadata, utils::head(stitch_visual_pcs(p), 3L), "loadings")
  htmlwidgets::saveWidget(widget, ".release/pca-3d-loadings.html", selfcontained = FALSE)
}
