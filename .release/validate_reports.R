pkgload::load_all(quiet = TRUE)
Sys.setenv(QUARTO_R = normalizePath(R.home("bin"), winslash = "/"))
cat(report_requirements()$message, "\n")
stopifnot(report_requirements()$ready)
for (f in c("tests/testthat/test-stitching.R", "tests/testthat/test-processing-plot-exports.R")) {
  for (expr in parse(f)) {
    if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.call(expr[[3]]) && identical(expr[[3]][[1]], as.name("function"))) eval(expr)
  }
}
root <- normalizePath(".release", winslash = "/")
for (kind in c("lipidomics", "metabolomics")) {
  fixture <- plot_export_fixture(kind)
  r <- fixture$selected
  r$app_version <- as.character(packageVersion("MetLipAutomation"))
  r$project_title <- paste("Release validation", kind)
  folder <- file.path(root, paste0("report-", kind))
  write_report_source(r, folder)
  html <- render_report(folder)
  stopifnot(file.info(html)$size > 10000)
  cat("Rendered:", html, "\n")
}
a <- stitch_test_prepared("TBL"); b <- stitch_test_prepared("LM", .2)
ans <- stitch_reference_total(a, b)
r <- list(title = "Release validation stitching", author = "Local validation", committed_at = "Recorded", route = "total",
  reference = "TBL", second = "LM", handle = "", optimal = character(), classes = character(),
  ranking = data.frame(), evidence = data.frame(), transform = "none", scaling = "unit", overlap = "B",
  overrides = stats::setNames(rep("B", 8), ans$shared), rationale = "Reviewed", color = "", shape = "", axes = c("PC1", "PC2"),
  final = stitch_finalize(ans$data, ans$shared, "B"), final_pca = ans$data$pca,
  metadata = data.frame(MLS = colnames(a$x)), metadata_audit = data.frame(), acquisitions = data.frame(),
  unmatched = data.frame(), provenance = data.frame(), preprocessing = list(a, b), plots = list())
r$final_pca <- stitch_fit_pca(r$final)
r$plots <- stitch_pca_plots(r$final_pca, r$metadata)
folder <- file.path(root, "report-stitching")
stitch_write_report_bundle(r, folder)
html <- render_report(folder, "stitching_report.html")
stopifnot(file.info(html)$size > 10000)
cat("Rendered:", html, "\n")
