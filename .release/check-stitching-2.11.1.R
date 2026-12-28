pkgload::load_all(".", quiet = TRUE)
testthat::test_dir("tests/testthat", filter = "stitching-(pca-views|workflow)|^stitching$", stop_on_failure = TRUE)