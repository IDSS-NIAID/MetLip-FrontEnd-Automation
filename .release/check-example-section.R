pkgload::load_all(".", quiet = TRUE)
html <- htmltools::renderTags(stitching_ui("section_check"))$html
doc <- xml2::read_html(html)
link <- xml2::xml_find_first(doc, '//a[@href="https://www.tandfonline.com/doi/full/10.1080/19490976.2026.2778845"]')
stopifnot(length(xml2::xml_find_all(link, 'ancestor::*[@data-display-if="output.example_active"]')) == 1L,
  length(xml2::xml_find_all(link, 'ancestor::section[@class="stitch-example-section"]')) == 1L,
  regexpr('id="section_check-author"', html, fixed = TRUE)[1] < regexpr('class="stitch-example-section"', html, fixed = TRUE)[1])
shiny::testServer(stitching_server, {
  session$flushReact()
  count <- function(text, needle) sum(gregexpr(needle, text, fixed = TRUE)[[1]] > 0)
  stopifnot(count(output$file_progress$html, "stitch-empty-box") == 4L,
    count(output$file_progress$html, "fa-check") == 0L)
  state$metadata_confirmed <- TRUE
  state$confirmed <- c(TRUE, FALSE)
  session$flushReact()
  stopifnot(count(output$file_progress$html, "stitch-empty-box") == 2L,
    count(output$file_progress$html, "fa-check") == 2L)
})
cat("Verified example section ordering, conditional publication link and square-to-check progress markers.\n")
testthat::test_dir("tests/testthat", filter = "stitching-(example|workflow)", reporter = "summary", stop_on_failure = TRUE)
