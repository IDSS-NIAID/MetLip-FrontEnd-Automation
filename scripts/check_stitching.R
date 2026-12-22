# Source-level checks for machines unable to load the full package dependencies.
# Run from the repository root: Rscript scripts/check_stitching.R
library(testthat)
library(dplyr)
options(metlip.stitching.resource_root = normalizePath("inst/stitching", winslash = "/"))
for (file in list.files("R", pattern = "[.]R$", full.names = TRUE)) sys.source(file, envir = globalenv())
testthat::test_file("tests/testthat/test-stitching.R", reporter = "summary", stop_on_failure = TRUE)
