#' Where the Home tab gets its data
#'
#' `"sample"` uses invented, TAS-shaped records; `"live"` calls TAS. Set the
#' environment variable `TAS_HOME_DATA` to `live` to use the live endpoint.
#'
#' DEVELOPMENT DEFAULT: this is `"sample"` until the Home tab is ready for
#' production. Change the default to `"live"` at go-live.
#' @noRd
home_data_source <- function() {
  source <- tolower(Sys.getenv("TAS_HOME_DATA", unset = "sample"))
  if (identical(source, "live")) "live" else "sample"
}

#' home_ui
#' UI element for the Home tab
#'
#' @param id NS session id
#'
#' @return A shinydashboard tab item
#' @importFrom shiny NS
home_ui <- function(id) {
  ns <- shiny::NS(id)
  # Update manually when releasing a new Home version.
  version <- "0.2.0"
  htmltools::attachDependencies(
    shinydashboard::tabItem(tabName = "home_tab",
      shiny::div(class = "home",
        shiny::div(class = "home-header",
          shiny::h1("Home"),
          shiny::p("An overview of Technology Accessioning System (TAS) requests."),
          shiny::span(class = "home-version", paste0("v", version))),

        shiny::uiOutput(ns("source_banner")),

        shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("summary_heading"),
          shiny::h2(id = ns("summary_heading"), "Summary"),
          shiny::div(class = "home-controls",
            shiny::selectInput(ns("fiscal_year"), "Fiscal year",
              choices = c("Loading..." = ""), selected = ""),
            shiny::actionButton(ns("refresh"), "Refresh", icon = shiny::icon("sync"),
              class = "btn-primary")),
          shiny::p(class = "home-description", shiny::textOutput(ns("window_label"), inline = TRUE)),
          shiny::uiOutput(ns("cards"))),

        shiny::div(class = "home-row",
          shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("status_heading"),
            shiny::h2(id = ns("status_heading"), "Active requests by Status"),
            shiny::p(class = "home-description",
              "Requests that are not yet complete. Complete and cancelled requests are not shown. ",
              "This chart shows the current state of all requests and does not change with the fiscal year. ",
              "Hover over a bar to see the SubStatus breakdown."),
            plotly::plotlyOutput(ns("status_plot"), height = "420px")),
          shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("complete_heading"),
            shiny::h2(id = ns("complete_heading"), "Complete requests"),
            shiny::p(class = "home-description",
              "Complete requests approved in the selected fiscal year. ",
              "Ready to Bill means the work is done and billing is being finalized; Billed is final."),
            plotly::plotlyOutput(ns("complete_plot"), height = "420px")))
      )
    ),
    htmltools::htmlDependency(name = "home-tab", version = version,
      src = c(file = system.file("home", "www", package = "MetLipAutomation", mustWork = TRUE)),
      stylesheet = "home.css", all_files = FALSE)
  )
}

#' home_server
#' Server function for the Home tab
#'
#' @param id NS session id
#' @param tas_client TAS client connector (used only for live data)
#' @param source `"sample"` or `"live"`; see [home_data_source()]
#'
#' @importFrom shiny moduleServer
home_server <- function(id, tas_client = home_tas_client(), source = home_data_source()) {
  shiny::moduleServer(id, function(input, output, session) {
    data <- shiny::reactiveVal(NULL)
    load_error <- shiny::reactiveVal(NULL)

    # Runs once when the tab loads, and again whenever Refresh is clicked.
    shiny::observeEvent(input$refresh, {
      result <- shiny::withProgress(message = "Loading requests", value = 0.3, {
        tryCatch(
          if (identical(source, "live")) fetch_tas_requests(tas_client) else home_sample_requests(),
          error = function(e) e
        )
      })
      if (inherits(result, "error")) {
        load_error(conditionMessage(result))
      } else {
        load_error(NULL)
        data(result)
      }
    }, ignoreNULL = FALSE)

    requests <- shiny::reactive({
      d <- data()
      shiny::req(d)
      d$requests
    })

    shiny::observeEvent(data(), {
      choices <- home_fy_choices(requests())
      current <- as.character(tas_fiscal_year(Sys.Date()))
      selected <- if (current %in% choices) current else unname(choices[2])
      shiny::updateSelectInput(session, "fiscal_year", choices = choices, selected = selected)
    })

    window <- shiny::reactive({
      fy <- input$fiscal_year
      shiny::req(nzchar(fy))
      if (identical(fy, "all")) {
        list(from = as.Date("1900-01-01"), to = as.Date("2999-12-31"))
      } else {
        home_fy_window(fy)
      }
    })

    window_requests <- shiny::reactive({
      w <- window()
      requests_in_window(requests(), w$from, w$to)
    })

    output$source_banner <- shiny::renderUI({
      if (!is.null(load_error())) {
        shiny::div(class = "home-notice error", role = "alert",
          shiny::strong("Could not load requests from TAS."),
          shiny::p(load_error()),
          shiny::p("Other tabs are not affected. Click Refresh to try again."))
      } else if (!identical(source, "live")) {
        shiny::div(class = "home-notice warn",
          shiny::strong("Sample data."),
          " These requests are invented for development and are not from TAS.")
      }
    })

    output$window_label <- shiny::renderText({
      w <- window()
      if (identical(input$fiscal_year, "all")) {
        "Requests approved in any fiscal year."
      } else {
        paste0("Requests approved from ", format(w$from, "%b %d, %Y"),
               " to ", format(w$to, "%b %d, %Y"), ".")
      }
    })

    output$cards <- shiny::renderUI({
      w <- window()
      t <- summarise_window(requests(), w$from, w$to)
      card <- function(value, label, note = NULL) {
        shiny::div(class = "home-card",
          shiny::div(class = "home-card-value", format(value, big.mark = ",")),
          shiny::div(class = "home-card-label", label),
          if (!is.null(note)) shiny::div(class = "home-card-note", note))
      }
      shiny::div(class = "home-cards",
        card(t$requests, "Requests"),
        card(t$complete_requests, "Complete requests"),
        card(t$submitted_samples, "Submitted samples"),
        card(t$acquired_samples, "Total acquired samples",
          if (t$legacy_requests > 0) paste0(
            "Excludes ", t$legacy_requests, " older request(s) approved before ",
            format(HOME_METHOD_DATA_START, "%b %d, %Y"), " with limited method data.")))
    })

    output$status_plot <- plotly::renderPlotly({
      p <- home_status_plot(requests())
      shiny::validate(shiny::need(!is.null(p), "No active requests to show."))
      p
    })

    output$complete_plot <- plotly::renderPlotly({
      p <- home_complete_plot(window_requests())
      shiny::validate(shiny::need(!is.null(p), "No complete requests in this period."))
      p
    })
  })
}
