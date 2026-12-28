pkgload::load_all(".", quiet = TRUE)
testthat::test_dir("tests/testthat", filter = "stitching-(workflow|pca-views)", stop_on_failure = TRUE)