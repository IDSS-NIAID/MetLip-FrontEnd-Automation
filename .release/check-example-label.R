pkgload::load_all(".", quiet = TRUE)
html <- as.character(stitching_ui("stitch"))
stopifnot(grepl("Charge with example data", html, fixed = TRUE), !grepl("Use example data", html, fixed = TRUE),
  grepl("v2.12.5", html, fixed = TRUE))
cat("Rendered button label and version verified.\n")