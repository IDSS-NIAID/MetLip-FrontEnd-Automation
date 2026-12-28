pkgload::load_all(".", quiet = TRUE)
html <- htmltools::renderTags(stitching_ui("publication_check"))$html
stopifnot(grepl('href="https://www.tandfonline.com/doi/full/10.1080/19490976.2026.2778845"', html, fixed = TRUE),
  grepl('target="_blank" rel="noopener noreferrer" class="btn btn-default btn-block"', html, fixed = TRUE),
  grepl("See corresponding publication", html, fixed = TRUE))
cat("Publication button rendered with the exact supplied URL and new-tab attributes.\n")
testthat::test_file("tests/testthat/test-stitching-workflow.R", reporter = "summary", stop_on_failure = TRUE)
