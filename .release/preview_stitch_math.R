pkgload::load_all(quiet = TRUE)
shiny::runApp(shiny::shinyApp(ui = shiny::fluidPage(stitching_ui("preview")), server = function(input, output, session) {}), host = "127.0.0.1", port = 8769, launch.browser = FALSE)
