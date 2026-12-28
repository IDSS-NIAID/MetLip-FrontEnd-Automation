invisible(parse("R/stitching_module.R"))
pkgload::load_all(".", quiet = TRUE)
testthat::test_dir("tests/testthat", filter = "stitching", stop_on_failure = TRUE)
