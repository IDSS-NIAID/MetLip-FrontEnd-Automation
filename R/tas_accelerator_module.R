#' tas_accelerator_ui
#' UI element for TAS Accelerator tab
#' 
#' @param id NS session id
#' 
#' @return A shiny UI element
#' @importFrom shiny NS
#' @importFrom shinyjs hidden
tas_accelerator_ui <- function(id) {
  ns <- shiny::NS(id)
  # Update manually when releasing a new TAS Accelerator version.
  version <- "5.1.0"
  htmltools::attachDependencies(
    shinydashboard::tabItem(tabName = "acquired_tab",
      shiny::div(class = "tas-accelerator",
        shiny::div(class = "tas-header",
          shiny::h1("Technology Accessioning System (TAS) Accelerator"),
          shiny::p("Retrieve submitted samples, generate acquired sample names, then review and send them to TAS."),
          shiny::span(class = "tas-version", paste0("v", version))),
        shiny::tags$ol(class = "tas-workflow", `aria-label` = "TAS workflow",
          shiny::tags$li("Find request"), shiny::tags$li("Add methods"),
          shiny::tags$li("Review samples"), shiny::tags$li("Send to TAS")),
        shiny::tags$section(class = "tas-panel", `aria-labelledby` = ns("search_heading"),
          shiny::h2(id = ns("search_heading"), "1. Find request"),
          shiny::p(class = "tas-description", "Enter a Project Request ID to retrieve submitted samples from TAS."),
          shiny::div(class = "tas-input-row",
            shiny::textInput(ns("request_id_input"), "Project Request ID",
              placeholder = "e.g. yeboahr2-20260108-ML1"),
            shiny::actionButton(ns("search_btn"), "Search", icon = shiny::icon("search"), class = "btn-primary")),
          shiny::div(role = "status", `aria-live` = "polite", shiny::uiOutput(ns("search_status")))),
        shinyjs::hidden(shiny::tags$section(id = ns("ms_builder_section"), class = "tas-panel",
          `aria-labelledby` = ns("methods_heading"),
          shiny::h2(id = ns("methods_heading"), "2. Add methods"),
          shiny::p(class = "tas-description", "Add one MS method at a time. Each submitted sample will receive an acquired sample name for every method."),
          shiny::div(class = "tas-input-row",
            shiny::textInput(ns("ms_input"), "MS method", placeholder = "Enter an MS method"),
            shiny::actionButton(ns("add_method_btn"), "Add method", icon = shiny::icon("plus"))),
          shiny::div(class = "tas-methods",
            shiny::h3("Added methods"), shiny::uiOutput(ns("ms_methods_ui"))),
          shiny::div(class = "tas-actions",
            shiny::actionButton(ns("generate_btn"), "Generate sample names", icon = shiny::icon("table"), class = "btn-primary"),
            shiny::actionButton(ns("clear_methods_btn"), "Clear methods", icon = shiny::icon("times"))))),
        shinyjs::hidden(shiny::tags$section(id = ns("table_section"), class = "tas-panel",
          `aria-labelledby` = ns("review_heading"),
          shiny::h2(id = ns("review_heading"), "3. Review samples"),
          shiny::p(class = "tas-description", "Review submitted samples below. After generating names, check the acquired sample names before sending them to TAS."),
          shiny::h3(shiny::textOutput(ns("table_title"), inline = TRUE)),
          DT::DTOutput(ns("samples_table")))),
        shinyjs::hidden(shiny::tags$section(id = ns("upload_section"), class = "tas-panel",
          `aria-labelledby` = ns("upload_heading"),
          shiny::h2(id = ns("upload_heading"), "4. Send to TAS"),
          shiny::p(class = "tas-description", "Send the reviewed sample names to TAS. You can also download the workbook for your records."),
          shiny::div(class = "tas-actions",
            shiny::actionButton(ns("upload_btn"), "Send to TAS", icon = shiny::icon("cloud-upload"), class = "btn-primary"),
            shiny::downloadButton(ns("download_btn"), "Download Excel", icon = shiny::icon("download"))),
          shiny::div(role = "status", `aria-live` = "polite", shiny::uiOutput(ns("upload_status")))))
      )
    ),
    htmltools::htmlDependency(name = "tas-accelerator", version = version,
      src = c(file = system.file("tas", "www", package = "MetLipAutomation", mustWork = TRUE)),
      stylesheet = "tas_accelerator.css", all_files = FALSE)
  )
}

#' tas_accelerator_server
#' Server function for TAS Accelerator tab
#' 
#' @param id NS session id
#' @param app_state current app state
#' @param tas_client TAS client connector
#' 
#' @importFrom readxl read_excel
#' @importFrom shiny moduleServer reactiveValues updateTextInput
tas_accelerator_server <- function(id, app_state, tas_client = MetLipAutomation::new_tas_client()) {
  shiny::moduleServer(id, function(input, output, session) {
    rv <- shiny::reactiveValues(
      df_submitted = NULL, df_generated = NULL, df_confirmed = NULL,
      request_id = NULL, ms_methods = character(), id_col = NULL,
      confirm_bytes = NULL, confirm_filename = NULL
    )
  # TAB 1: Acquired Samples
  
  observeEvent(input$search_btn, {
    raw_id <- trimws(input$request_id_input)
    if (nchar(raw_id) == 0) {
      showNotification("Enter a Project Request ID.", type = "warning"); return()
    }
    output$search_status <- renderUI(tags$p("Searching...", class = "status-msg"))
    
    res <- tryCatch(
      MetLipAutomation::tas_download_submitted_samples(tas_client, raw_id),
      error = function(e) {
        showNotification(paste("Cannot reach TAS:", e$message, "Contact Ian for assistance."), type = "error"); NULL
      }
    )
    if (is.null(res)) { output$search_status <- renderUI(NULL); return() }
    
    if (res$status_code == 200) {
      temp_file <- tempfile(fileext = ".xlsx")
      writeBin(httr::content(res, "raw"), temp_file)
      df <- tryCatch(readxl::read_excel(temp_file), error = function(e) {
        showNotification("Cannot read the file.", type = "error"); NULL
      })
      if (is.null(df)) { output$search_status <- renderUI(NULL); return() }
      
      id_col <- MetLipAutomation::detect_submitted_sample_id_column(df)
      if (is.na(id_col)) {
        showNotification("Cannot find Submitted Sample ID column.", type = "error")
        output$search_status <- renderUI(NULL); return()
      }
      
      rv$df_submitted  <- df
      rv$df_generated  <- NULL
      rv$df_confirmed  <- NULL
      rv$request_id    <- raw_id
      rv$ms_methods    <- character()
      rv$id_col        <- id_col
      rv$confirm_bytes <- NULL
      rv$confirm_filename <- NULL
      app_state$request_id <- raw_id
      app_state$df_submitted <- df
      app_state$df_generated <- NULL
      app_state$df_confirmed <- NULL
      app_state$submitted_id_col <- id_col
      
      shinyjs::show("ms_builder_section")
      shinyjs::show("table_section")
      shinyjs::hide("upload_section")
      output$search_status <- renderUI(
        tags$p(paste0(nrow(df), " submitted sample(s) loaded. Hooray!"),
               class = "status-msg success")
      )
      output$upload_status <- renderUI(NULL)
      
    } else {
      err <- tryCatch({
        detail <- httr::content(res, "text", encoding = "UTF-8")
        if (!is.null(detail) && nchar(detail) > 0)
          paste0("HTTP ", res$status_code, ": ", detail)
        else paste("HTTP", res$status_code)
      }, error = function(e) paste("HTTP", res$status_code))
      output$search_status <- renderUI(
        tags$p(paste("Whoopsie! Could not retrieve samples:", err), class = "status-msg error")
      )
    }
  })
  
  output$table_title <- shiny::renderText({
    if (!is.null(rv$df_confirmed))     "Confirmed Acquired Samples"
    else if (!is.null(rv$df_generated)) "Generated Acquired Sample Names"
    else                                "Submitted Samples"
  })
  
  output$samples_table <- renderDT({
    df <- if (!is.null(rv$df_confirmed))     rv$df_confirmed
    else if (!is.null(rv$df_generated)) rv$df_generated
    else                                rv$df_submitted
    req(df)
    datatable(df, options = list(scrollX = TRUE), rownames = FALSE)
  })
  
  observeEvent(input$add_method_btn, {
    method <- trimws(input$ms_input)
    if (nchar(method) == 0) {
      showNotification("Please enter an MS Method name.", type = "warning"); return()
    }
    if (method %in% rv$ms_methods) {
      showNotification(paste(method, "already added."), type = "warning"); return()
    }
    rv$ms_methods <- c(rv$ms_methods, method)
    updateTextInput(session, "ms_input", value = "")
  })
  
  observeEvent(input$clear_methods_btn, {
    rv$ms_methods   <- character()
    rv$df_generated <- NULL
    shinyjs::hide("upload_section")
  })
  
  output$ms_methods_ui <- renderUI({
    methods <- rv$ms_methods
    if (length(methods) == 0) return(tags$em("No methods added yet."))
    lapply(seq_along(methods), function(i) {
      tags$span(class = "method-badge", methods[i],
                tags$button(type = "button", class = "remove-btn",
                            `aria-label` = paste("Remove method", methods[i]),
                            title = paste("Remove method", methods[i]),
                            onclick = paste0("Shiny.setInputValue('", session$ns("remove_method"), "', ", i,
                                             ", {priority: 'event'})"), "\u2715"))
    })
  })
  
  observeEvent(input$remove_method, {
    idx <- input$remove_method
    if (!is.null(idx) && idx >= 1 && idx <= length(rv$ms_methods))
      rv$ms_methods <- rv$ms_methods[-idx]
  })
  
  observeEvent(input$generate_btn, {
    req(rv$df_submitted)
    if (length(rv$ms_methods) == 0) {
      showNotification("Add at least one MS Method first.", type = "warning"); return()
    }
    id_col <- rv$id_col
    expanded <- lapply(rv$ms_methods, function(m) {
      rv$df_submitted %>%
        mutate(`Acquired Sample Name` = paste(.data[[id_col]], m, sep = "_"))
    }) %>% bind_rows()
    
    col_order <- c("Acquired Sample Name",
                   setdiff(colnames(expanded), "Acquired Sample Name"))
    rv$df_generated <- expanded %>% select(all_of(col_order))
    
    shinyjs::show("upload_section")
    showNotification(
      paste0("Generated ", nrow(rv$df_generated), " acquired sample name(s)."),
      type = "message", duration = 4
    )
  })
  
  observeEvent(input$upload_btn, {
    req(rv$df_generated, rv$request_id)
    shinyjs::disable("upload_btn")
    output$upload_status <- renderUI(tags$p("Uploading...", class = "status-msg"))
    
    df     <- rv$df_generated
    id_col <- rv$id_col
    
    
    res <- tryCatch(
      MetLipAutomation::tas_upload_acquired_samples(tas_client, rv$request_id, df, id_col),
      error = function(e) {
        output$upload_status <- renderUI(
          tags$p(paste("Cannot reach TAS:", e$message, "Contact Ian for assistance."), class = "status-msg error"))
        shinyjs::enable("upload_btn"); NULL
      }
    )
    if (is.null(res)) return()
    
    if (res$status_code == 200) {
      raw_bytes    <- httr::content(res, "raw")
      content_disp <- res$headers[["content-disposition"]]
      filename     <- regmatches(content_disp,
                                 regexpr('filename="([^"]+)"', content_disp))
      filename     <- gsub('filename="|"', "", filename)
      if (length(filename) == 0 || nchar(filename) == 0)
        filename <- paste0(rv$request_id, "_acquired_samples.xlsx")
      
      rv$confirm_bytes    <- raw_bytes
      rv$confirm_filename <- filename
      app_state$df_confirmed <- NULL
      app_state$request_id <- rv$request_id
      app_state$df_submitted <- rv$df_submitted
      app_state$df_generated <- rv$df_generated
      app_state$submitted_id_col <- rv$id_col
      
      temp_file <- tempfile(fileext = ".xlsx")
      writeBin(raw_bytes, temp_file)
      df_confirmed <- tryCatch(readxl::read_excel(temp_file), error = function(e) NULL)
      if (!is.null(df_confirmed)) {
        colnames(df_confirmed)[colnames(df_confirmed) == "Acquired Sample ID (blank if new)"] <-
          "Acquired Sample ID"
        rv$df_confirmed <- df_confirmed
        app_state$df_confirmed <- df_confirmed
      }
      output$upload_status <- renderUI(
        tags$p("TAS upload successful. Continue to the Sequence Generator tab or download the confirmed workbook.",
               class = "status-msg success")
      )
    } else {
      err <- tryCatch({
        detail <- httr::content(res, "text", encoding = "UTF-8")
        if (!is.null(detail) && nchar(detail) > 0)
          paste0("HTTP ", res$status_code, ": ", detail)
        else paste("HTTP", res$status_code)
      }, error = function(e) paste("HTTP", res$status_code))
      output$upload_status <- renderUI(
        tags$p(paste("\u2715 Upload failed:", err), class = "status-msg error")
      )
    }
    shinyjs::enable("upload_btn")
  })
  
  output$download_btn <- downloadHandler(
    filename = function() {
      if (!is.null(rv$confirm_filename)) rv$confirm_filename
      else paste0(rv$request_id, "_acquired_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx")
    },
    content = function(file) {
      if (!is.null(rv$confirm_bytes)) writeBin(rv$confirm_bytes, file)
      else write_xlsx(rv$df_generated, file)
    }
  )
  

  })
}
