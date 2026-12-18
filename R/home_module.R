#' Where the Home tab gets its data
#'
#' `"live"` (the default) calls TAS, using the settings from the environment
#' (see [home_tas_client()]): the development server when `TAS_HOME_BASE_URL`
#' and `TAS_HOME_AUDIENCE` are set, otherwise production. Set the environment
#' variable `TAS_HOME_DATA` to `sample` to use invented, TAS-shaped records
#' instead.
#' @noRd
home_data_source <- function() {
  source <- tolower(Sys.getenv("TAS_HOME_DATA", unset = "live"))
  if (identical(source, "sample")) "sample" else "live"
}

# Lab photo section, shown at the bottom of the tab. The image file lives in
# inst/home/www/ (any of .jpg, .jpeg, .png, .webp). With no file there, the
# section is not shown.
HOME_LAB_PHOTO_NAME <- "MetLipGroupPhoto_Fall_2026"
HOME_LAB_PHOTO_TITLE <- "MetLip Group Fall '26"
HOME_LAB_PHOTO_ALT <- "MetLip group photo, Fall 2026, at Bitterroot Brewing"
HOME_LAB_PHOTO_CAPTION <- "Bitterroot Brewing"

#' File name of the lab photo, or `NULL` when it has not been added
#' @noRd
home_lab_photo_file <- function() {
  folder <- system.file("home", "www", package = "MetLipAutomation")
  pattern <- paste0("^", HOME_LAB_PHOTO_NAME, "\\.(jpe?g|png|webp)$")
  found <- list.files(folder, pattern = pattern, ignore.case = TRUE)
  if (length(found)) found[[1]] else NULL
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
  version <- "0.4.1"
  photo <- home_lab_photo_file()

  # Panel heading with a button that downloads that panel's plot.
  panel_head <- function(heading, title, download) {
    shiny::div(class = "home-panel-head",
      shiny::h2(id = ns(heading), title),
      shiny::downloadButton(ns(download), "Download plot", class = "btn-sm"))
  }

  htmltools::attachDependencies(
    shinydashboard::tabItem(tabName = "home_tab",
      shiny::div(class = "home",
        shiny::div(class = "home-header",
          shiny::h1("Project Analytics"),
          shiny::p("An overview of Technology Accessioning System (TAS) requests."),
          shiny::span(class = "home-version", paste0("v", version))),

        shiny::uiOutput(ns("source_banner")),

        shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("summary_heading"),
          shiny::h2(id = ns("summary_heading"), "Summary"),
          shiny::div(class = "home-controls",
            shiny::selectInput(ns("fiscal_year"), "Fiscal year",
              choices = c("Loading..." = ""), selected = ""),
            shiny::selectInput(ns("palette"), "Color palette",
              choices = home_palette_choices(), selected = HOME_DEFAULT_PALETTE),
            shiny::actionButton(ns("refresh"), "Refresh", icon = shiny::icon("sync"),
              class = "btn-primary"),
            shiny::actionButton(ns("export_open"), "Export plots...",
              icon = shiny::icon("download"))),
          shiny::uiOutput(ns("export_notice")),
          shiny::p(class = "home-description", shiny::textOutput(ns("window_label"), inline = TRUE)),
          shiny::uiOutput(ns("cards"))),

        shiny::div(class = "home-row",
          shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("status_heading"),
            panel_head("status_heading", "Active requests by stage", "download_status"),
            shiny::p(class = "home-description",
              "Requests that are not yet complete, as they stand now. Approved requests are split by SubStatus. ",
              "Complete and cancelled requests are not shown, and the fiscal year does not change this chart."),
            plotly::plotlyOutput(ns("status_plot"), height = "420px")),
          shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("complete_heading"),
            panel_head("complete_heading", "Complete requests", "download_complete"),
            shiny::p(class = "home-description",
              "Complete requests approved in the selected fiscal year. ",
              "Ready to Bill means the work is done and billing is being finalized; Billed is final."),
            plotly::plotlyOutput(ns("complete_plot"), height = "420px"))),

        shiny::div(class = "home-row home-row-even",
          shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("ic_heading"),
            panel_head("ic_heading", "Requests by Institute or Center", "download_ic"),
            shiny::p(class = "home-description",
              "Requests approved in the selected fiscal year, for the top 10 Institutes or Centers (ICs)."),
            shiny::div(class = "home-field",
              shiny::selectInput(ns("ic_measure"), "Measure",
                choices = c("Requests" = "requests",
                            "Submitted samples" = "submitted_samples",
                            "Total acquired samples" = "acquired_samples"))),
            plotly::plotlyOutput(ns("ic_plot"), height = "380px")),
          shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("requester_heading"),
            shiny::h2(id = ns("requester_heading"), "Search by Institute or Center"),
            shiny::p(class = "home-description",
              "Type to search for an Institute or Center (IC) and see its requests by requester, for the selected fiscal year."),
            shiny::div(class = "home-field",
              shiny::selectizeInput(ns("ic"), "Institute or Center",
                choices = c("Type to search or choose an Institute or Center" = ""), selected = "")),
            shiny::uiOutput(ns("requester_panel")))),

        shiny::tags$section(class = "home-panel", `aria-labelledby` = ns("github_heading"),
          panel_head("github_heading", "Repository activity", "download_github"),
          shiny::p(class = "home-description",
            paste0("Commits to ", HOME_GITHUB_OWNER, "/", HOME_GITHUB_REPO, " over the past year.")),
          shiny::actionButton(ns("github_reload"), "Update from GitHub", icon = shiny::icon("sync")),
          shiny::uiOutput(ns("github_notice")),
          plotly::plotlyOutput(ns("github_plot"), height = "380px")),

        if (!is.null(photo)) shiny::tags$section(class = "home-panel home-photo",
          `aria-labelledby` = ns("photo_heading"),
          shiny::h2(id = ns("photo_heading"), HOME_LAB_PHOTO_TITLE),
          shiny::tags$figure(
            shiny::tags$img(src = paste0("home-tab-", version, "/", photo),
              alt = HOME_LAB_PHOTO_ALT, loading = "lazy"),
            if (nzchar(HOME_LAB_PHOTO_CAPTION))
              shiny::tags$figcaption(HOME_LAB_PHOTO_CAPTION))))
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
    ns <- session$ns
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

    # Default to the current fiscal year when it has data.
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

    palette <- shiny::reactive(input$palette %||% HOME_DEFAULT_PALETTE)

    # The Institute or Center search offers only those with requests in the selected period.
    shiny::observeEvent(window_requests(), {
      ics <- window_requests()$ic
      ics <- sort(unique(ics[!home_blank(ics)]))
      current <- shiny::isolate(input$ic)
      selected <- if (!is.null(current) && current %in% ics) current else ""
      shiny::updateSelectizeInput(session, "ic", selected = selected,
        choices = c("Type to search or choose an Institute or Center" = "", ics))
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
      } else if (!grepl("^https://rtb\\.nih\\.gov/", tas_client$export_url)) {
        shiny::div(class = "home-notice warn",
          shiny::strong("Development data."),
          " These requests come from ", sub("^https://([^/]+)/.*$", "\\1", tas_client$export_url),
          ", not from the production TAS server.")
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

    # Each chart is built once here and used both on screen and for downloads.
    status_fig <- shiny::reactive(home_status_plot(requests(), palette = palette()))
    complete_fig <- shiny::reactive(home_complete_plot(window_requests(), palette = palette()))
    ic_fig <- shiny::reactive(
      home_ic_plot(window_requests(), input$ic_measure %||% "requests", palette = palette()))

    output$status_plot <- plotly::renderPlotly({
      p <- status_fig()
      shiny::validate(shiny::need(!is.null(p), "No active requests to show."))
      p
    })

    output$complete_plot <- plotly::renderPlotly({
      p <- complete_fig()
      shiny::validate(shiny::need(!is.null(p),
        "No complete requests among the requests approved in this period yet."))
      p
    })

    output$ic_plot <- plotly::renderPlotly({
      p <- ic_fig()
      shiny::validate(shiny::need(!is.null(p), "No data for this measure in this period."))
      p
    })

    output$requester_panel <- shiny::renderUI({
      ic <- input$ic
      if (is.null(ic) || !nzchar(ic)) {
        return(shiny::p(class = "home-description", "Choose an Institute or Center to see its requesters."))
      }
      tbl <- home_requester_table(window_requests(), ic)
      if (!nrow(tbl)) {
        return(shiny::p(class = "home-description", "No requests for this Institute or Center in this period."))
      }
      shiny::tagList(
        shiny::p(class = "home-description",
          sprintf("%s: %s request(s) from %d requester(s) in this period.",
                  ic, format(sum(tbl$Requests), big.mark = ","), nrow(tbl))),
        DT::DTOutput(ns("requester_table")))
    })

    output$requester_table <- DT::renderDT({
      ic <- input$ic
      shiny::req(!is.null(ic), nzchar(ic))
      DT::datatable(home_requester_table(window_requests(), ic), rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE, lengthChange = FALSE))
    })

    # GitHub activity loads after the page first appears, so a slow GitHub call
    # never delays the rest of the tab.
    commits <- shiny::reactiveVal(NULL)
    github_error <- shiny::reactiveVal(NULL)
    github_ready <- shiny::reactiveVal(FALSE)
    github_waiting <- shiny::reactiveVal(FALSE)
    session$onFlushed(function() github_ready(TRUE), once = TRUE)

    load_commits <- function(force) {
      github_waiting(FALSE)
      result <- shiny::withProgress(message = "Loading GitHub activity", value = 0.3, {
        tryCatch(home_github_commits(force = force), error = function(e) e)
      })
      if (inherits(result, "error")) {
        github_error(conditionMessage(result))
      } else {
        github_error(NULL)
        commits(result)
      }
    }
    # With commits already saved, only new ones are downloaded, which is quick,
    # so they load by themselves. The very first load downloads a year of
    # commits (about 15 seconds) and waits for the button instead.
    shiny::observeEvent(github_ready(), {
      shiny::req(github_ready())
      if (home_github_has_cache()) load_commits(FALSE) else github_waiting(TRUE)
    })
    shiny::observeEvent(input$github_reload, load_commits(TRUE))

    github_fig <- shiny::reactive({
      cm <- commits()
      if (is.null(cm)) NULL else home_github_plot(cm)
    })

    output$github_notice <- shiny::renderUI({
      if (!is.null(github_error())) {
        shiny::div(class = "home-notice warn", role = "alert",
          shiny::strong("Could not load commits from GitHub."),
          shiny::p(github_error()),
          shiny::p("Check the network connection and GitHub access. A token (GITHUB_PAT) may be needed."))
      }
    })

    output$github_plot <- plotly::renderPlotly({
      cm <- commits()
      message <- if (!is.null(github_error())) {
        "No GitHub activity to show."
      } else if (github_waiting()) {
        "GitHub activity has not been loaded yet. Click \"Update from GitHub\" (the first load takes about 15 seconds)."
      } else {
        "Loading GitHub activity..."
      }
      shiny::validate(shiny::need(!is.null(cm) && nrow(cm) > 0, message))
      github_fig()
    })

    # ---- Downloads --------------------------------------------------------
    output$export_notice <- shiny::renderUI({
      if (!home_export_available()) {
        shiny::div(class = "home-notice warn",
          shiny::strong("Plot downloads need pandoc."),
          " Pandoc is not available here, so plots cannot be saved as HTML files.")
      }
    })

    period <- shiny::reactive(home_period_label(input$fiscal_year))

    # A chart by its key, or NULL when it has nothing to show yet.
    figure_for <- function(key) {
      tryCatch(
        switch(key, status = status_fig(), complete = complete_fig(),
               ic = ic_fig(), github = github_fig(), NULL),
        error = function(e) NULL
      )
    }

    export_one <- function(key) {
      shiny::downloadHandler(
        filename = function() home_export_filename(key, period()),
        content = function(file) {
          p <- figure_for(key)
          if (is.null(p)) stop("There is nothing to export for this plot yet.", call. = FALSE)
          home_save_plot(p, file, home_plot_labels[[key]])
        },
        contentType = "text/html"
      )
    }
    output$download_status <- export_one("status")
    output$download_complete <- export_one("complete")
    output$download_ic <- export_one("ic")
    output$download_github <- export_one("github")

    shiny::observeEvent(input$export_open, {
      shiny::showModal(shiny::modalDialog(
        title = "Export plots",
        shiny::p("Choose the plots to save. They are downloaded in one ZIP file as interactive HTML files",
                 "that open in any browser and keep their hover details. In an opened plot, the camera icon",
                 "in the toolbar saves a PNG image."),
        shiny::checkboxGroupInput(ns("export_plots"), NULL,
          choices = stats::setNames(names(home_plot_labels), home_plot_labels),
          selected = names(home_plot_labels)),
        footer = shiny::tagList(
          shiny::modalButton("Close"),
          shiny::downloadButton(ns("download_zip"), "Download ZIP", class = "btn-primary")),
        easyClose = TRUE
      ))
    })

    output$download_zip <- shiny::downloadHandler(
      filename = function() paste0("project_analytics_plots_", format(Sys.Date(), "%Y%m%d"), ".zip"),
      content = function(file) {
        keys <- input$export_plots
        if (!length(keys)) stop("Choose at least one plot to export.", call. = FALSE)
        folder <- tempfile("home_plots_")
        dir.create(folder)
        on.exit(unlink(folder, recursive = TRUE), add = TRUE)

        written <- character()
        skipped <- character()
        shiny::withProgress(message = "Preparing plots", value = 0, {
          for (key in keys) {
            p <- figure_for(key)
            if (is.null(p)) {
              skipped <- c(skipped, home_plot_labels[[key]])
            } else {
              name <- home_export_filename(key, period())
              home_save_plot(p, file.path(folder, name), home_plot_labels[[key]])
              written <- c(written, name)
            }
            shiny::incProgress(1 / length(keys))
          }
        })
        if (!length(written)) stop("None of the selected plots has data to export yet.", call. = FALSE)
        if (length(skipped)) {
          writeLines(c("These plots had no data and were not exported:", skipped),
                     file.path(folder, "NOT_EXPORTED.txt"))
          written <- c(written, "NOT_EXPORTED.txt")
        }
        zip::zipr(file, files = written, root = folder)
      },
      contentType = "application/zip"
    )
  })
}
