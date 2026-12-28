folder <- normalizePath(".release/report-2.12.2", winslash = "/")
doc <- xml2::read_html(file.path(folder, "report.html"), options = c("RECOVER", "HUGE", "NOERROR", "NOWARNING"))
images <- xml2::xml_find_all(doc, ".//img[starts-with(@src,'data:image')]")
for (i in 1:2) {
  payload <- sub("^[^,]+,", "", xml2::xml_attr(images[[i]], "src"))
  writeBin(jsonlite::base64_dec(payload), file.path(folder, paste0("diagnostic-", i, ".png")))
}