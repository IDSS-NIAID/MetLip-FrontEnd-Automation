version <- read.dcf("DESCRIPTION")[1, "Version"]
archive <- pkgbuild::build(".", dest_path = ".release", binary = FALSE,
  vignettes = FALSE, manual = FALSE, quiet = TRUE)
entries <- utils::untar(archive, list = TRUE)
expected <- paste0("MetLipAutomation/inst/stitching/example_data/", c("shared_metadata.xlsx",
  "tcmu_peak_areas.csv", "tcmu_peak_picking_notes.csv", "scfa_peak_areas.csv",
  "scfa_peak_picking_notes.csv", "example.json", "README.md"))
stopifnot(all(expected %in% entries))
cat("All seven example input/configuration/documentation files are included in the source package.\n")
lib <- file.path(normalizePath(".release", winslash = "/"), paste0("example-library-", version))
dir.create(lib, showWarnings = FALSE)
utils::install.packages(archive, repos = NULL, type = "source", lib = lib, quiet = TRUE)
.libPaths(c(lib, .libPaths()))
namespace <- loadNamespace("MetLipAutomation", lib.loc = lib)
stopifnot(as.character(utils::packageVersion("MetLipAutomation", lib.loc = lib)) == version)
installed_directory <- system.file("stitching", "example_data", package = "MetLipAutomation", lib.loc = lib, mustWork = TRUE)
stopifnot(startsWith(normalizePath(installed_directory, winslash = "/"), normalizePath(lib, winslash = "/")))
example <- get("stitch_load_example", envir = namespace)()
stopifnot(length(example$matched$ids) == 81L,
  identical(vapply(example$prepared, function(z) nrow(z$x), integer(1)), c(191L, 37L)),
  !example$prepared[[2]]$settings$intensity,
  all(vapply(example$prepared, function(z) all(is.finite(z$x) & z$x > 0), logical(1))))
assessment <- get("stitch_assess", namespace)(example$prepared[[1]], example$prepared[[2]])
ranked <- get("stitch_top_pca", namespace)(assessment)
stopifnot(length(ranked) == 3L)
metadata <- get("stitch_apply_metadata", namespace)(example$matched$metadata)$metadata
pair_plot <- get("stitch_pca_pairs", namespace)(ranked[[1]]$pca, metadata, "loadings")
stopifnot(inherits(pair_plot, "ggmatrix"))
axes <- get("stitch_pca_axes", namespace)(ranked[[1]]$pca, dimensions = 3L)
widget <- get("stitch_pca_3d", namespace)(ranked[[1]]$pca, metadata, axes, "loadings")
stopifnot(inherits(widget, "plotly"), length(plotly::plotly_build(widget)$x$data) == 2L)
cat("Installed", version, "loads the example and renders ranked GGally/Plotly PCA views.\n")
