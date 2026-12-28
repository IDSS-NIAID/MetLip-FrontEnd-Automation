pkgload::load_all(".", quiet = TRUE)
writeLines(deparse(shiny::nearPoints))
