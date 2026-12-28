invisible(parse("R/stitching_module.R"))
pkgload::load_all(".", quiet = TRUE)
testthat::test_file("tests/testthat/test-stitching-workflow.R", stop_on_failure = TRUE)