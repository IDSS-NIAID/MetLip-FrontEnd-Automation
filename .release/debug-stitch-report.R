folder <- normalizePath(".release/report-2.12.0", winslash = "/")
withr::with_dir(folder, knitr::knit("report.qmd", output = "debug.md", quiet = TRUE, envir = new.env(parent = globalenv())))