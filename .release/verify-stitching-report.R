pkgload::load_all(".", quiet = TRUE)
example <- stitch_load_example()
a <- example$prepared[[1]]; b <- example$prepared[[2]]
assessment <- stitch_assess(a, b)
handle <- assessment$optimal[[1]]
final <- stitch_finalize(assessment$candidates[[handle]]$data, assessment$shared, "B")
metadata <- stitch_apply_metadata(example$matched$metadata)$metadata
r <- list(title = "Example Stitching", author = "Report validation", committed_at = "2026-12-23 19:30:00 UTC",
  route = "handle", reference = a$method, second = b$method, handle = handle,
  transform = "none", scaling = "unit", color = "", shape = "", palette = "Dark 2", axes = c("PC1", "PC2"),
  overlap = "B", final = final, final_pca = stitch_fit_pca(final), metadata = metadata,
  preprocessing = list(a, b), pca_views = stitch_top_pca(assessment), ranking = assessment$ranking, evidence = assessment$evidence, optimal = assessment$optimal)
folder <- file.path(normalizePath(".release", winslash = "/"), "report-2.12.3")
dir.create(folder, showWarnings = FALSE)
snapshot <- stitch_report_snapshot(r)
saveRDS(snapshot, file.path(folder, "report_data.rds"))
timing <- system.time(stitch_write_qmd(r, file.path(folder, "report.qmd"), snapshot))
cat("QMD_SECONDS", timing[["elapsed"]], "QMD_BYTES", file.info(file.path(folder, "report.qmd"))$size, "\n")
cat("METHODS\n", paste(snapshot$methods, collapse = "\n"), "\n")
stopifnot(!"tables" %in% names(snapshot), length(snapshot$views) == 4,
  identical(snapshot$header$Selected_handle, handle))
requirements <- report_requirements()
cat("QUARTO", requirements$message, "\n")
if (!requirements$ready) stop(requirements$message)
timing <- system.time(result <- render_report(folder, "report.html"))
doc <- xml2::read_html(result, options = c("RECOVER", "HUGE", "NOERROR", "NOWARNING"))
widgets <- xml2::xml_find_all(doc, ".//div[contains(concat(' ',normalize-space(@class),' '),' plotly ')]")
images <- xml2::xml_find_all(doc, ".//img[starts-with(@src,'data:image')]")
text <- xml2::xml_text(xml2::xml_find_first(doc, ".//main"))
stopifnot(length(xml2::xml_find_all(doc, ".//table[@class='stitch-settings']")) == 2L, length(xml2::xml_find_all(doc, ".//table")) == 2L,
  length(widgets) == 8L, length(images) == 22L,
  grepl("Stitch diagnostics", text, fixed = TRUE), grepl("Selected handle: Pyruvate", text, fixed = TRUE),
  !grepl("Feature_ID|>Dataset<|Error in", text))
cat("HTML_SECONDS", timing[["elapsed"]], "HTML_BYTES", file.info(result)$size, "\n")
cat("REPORT_OK", result, "STATIC_FIGURES", length(images), "PLOTLY_WIDGETS", length(widgets), "\n")
stopifnot(xml2::xml_text(xml2::xml_find_first(doc, ".//head/title")) == "Omics Stitching Report",
  grepl("2026-12-23 12:30:00 MST (UTC-07:00)", text, fixed = TRUE),
  grepl("10,000 (inclusive)", text, fixed = TRUE), grepl("50%", text, fixed = TRUE),
  grepl("20% of feature minimum", text, fixed = TRUE))
cat("TITLE_MST_SETTINGS_VERIFIED\n")