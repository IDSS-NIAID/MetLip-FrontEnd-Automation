path <- normalizePath(".release/report-2.12.0/report.html", winslash = "/")
doc <- xml2::read_html(path, options = c("RECOVER", "HUGE", "NOERROR", "NOWARNING"))
stopifnot(length(xml2::xml_find_all(doc, ".//table")) == 0L)
widgets <- xml2::xml_find_all(doc, ".//div[contains(concat(' ',normalize-space(@class),' '),' plotly ')]")
images <- xml2::xml_find_all(doc, ".//img[starts-with(@src,'data:image')]")
text <- xml2::xml_text(xml2::xml_find_first(doc, ".//main"))
stopifnot(length(widgets) == 8L, length(images) >= 20L,
  grepl("Selected handle: Pyruvate", text, fixed = TRUE),
  grepl("intensity cutoff: 10000", text, fixed = TRUE),
  !grepl("Feature_ID|>Dataset<|Error in", text))
cat("HTML verified:", length(widgets), "interactive plots;", length(images), "embedded figures; no data tables.\n")
cat("HTML_BYTES", file.info(path)$size, "\n")
tabsets <- xml2::xml_find_all(doc, ".//div[contains(concat(' ',normalize-space(@class),' '),' panel-tabset ')]")
cat("TABSETS", length(tabsets), "\n")
stopifnot(length(tabsets) == 15L)