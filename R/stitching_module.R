# Shiny composition for the independent two-method stitching workflow.
stitch_dataset_ui <- function(id, label, raw_only = FALSE) {
  ns <- shiny::NS(id)
  shiny::tagList(shiny::h4(label),
    shiny::fileInput(ns("peak"), "Peak-area data", accept = c(".csv", ".xlsx", ".txt", ".tsv", ".xls")),
    shiny::uiOutput(ns("import_error")),
    shiny::conditionalPanel("output.peak_uploaded", ns = ns,
    shiny::selectInput(ns("method"), "MS method", c("TCMU", "SCFA", "TBL", "LM", "GS")),
    shiny::uiOutput(ns("peak_format_ui")),
    shiny::selectInput(ns("orientation"), "Orientation", c("Auto-detect" = "auto", "Features in rows" = "features", "Samples in rows" = "samples")),
    shiny::uiOutput(ns("peak_column_ui")),
    shiny::selectInput(ns("id_type"), "Peak-area sample IDs", c("Acquired IDs (MLA)" = "MLA", "Submitted IDs (MLS)" = "MLS")),
    shiny::selectInput(ns("id_column"), "Metadata acquired-ID column", character()),
    shiny::selectInput(ns("mls_column"), "Metadata submitted-ID column", character()),
    if (!raw_only) shiny::checkboxInput(ns("prepared"), "Use prepared data (skip filtering and imputation)", FALSE),
    shiny::conditionalPanel("!input.prepared", ns = ns,
      shiny::checkboxInput(ns("annotation"), "Apply peak-picking annotation filtering", FALSE),
      shiny::conditionalPanel("input.annotation", ns = ns,
        shiny::fileInput(ns("notes"), "Peak-picking annotations (.csv)", accept = ".csv"),
        shiny::helpText("Metabolite and Present columns; exact Y approval. Signal and polarity suffixes are removed after approval; the signal with the highest total is retained for each metabolite.")),
      shiny::checkboxInput(ns("intensity"), "Apply intensity threshold", TRUE),
      shiny::conditionalPanel("input.intensity", ns = ns,
        shiny::numericInput(ns("threshold"), "Intensity threshold (inclusive)", 10000, min = 1)),
      shiny::checkboxInput(ns("missing_filter"), "Apply missing-value filtering", TRUE),
      shiny::conditionalPanel("input.missing_filter", ns = ns,
        shiny::numericInput(ns("presence"), "Minimum sample detection (%)", 50, min = 0, max = 100)),
      shiny::checkboxInput(ns("impute"), "Impute missing values and nondetections", TRUE),
      shiny::numericInput(ns("fraction"), "Imputation: % of feature minimum", 20, min = .01, max = 100)),
    if (!raw_only) shiny::selectInput(ns("normalization"), "Within-method normalization (handle route)", c("None / already normalized" = "none", "Total sum" = "tsn"))))
}

stitch_dataset_server <- function(id, shared_metadata, default_method, default_normalization,
                                  shared_sheet = function() 1, raw_only = FALSE, example_spec = function() NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(TRUE, {
      shiny::updateSelectInput(session, "method", selected = default_method)
      shiny::updateSelectInput(session, "normalization", selected = default_normalization)
    }, once = TRUE)
    upload <- shiny::reactive(shared_metadata())
    peak_upload <- shiny::reactive({
      example <- example_spec()
      if (is.null(example)) input$peak else example$peak
    })
    output$peak_uploaded <- function(...) !is.null(peak_upload())
    shiny::outputOptions(output, "peak_uploaded", suspendWhenHidden = FALSE)
    output$peak_format_ui <- shiny::renderUI({
      u <- peak_upload()
      if (!is.null(u) && stitch_peak_is_excel(u$name)) {
        return(tryCatch(shiny::selectInput(session$ns("peak_sheet"), "Peak-area sheet",
          readxl::excel_sheets(u$datapath)),
          error = function(e) shiny::div(class = "notice error", conditionMessage(e))))
      }
      NULL
    })
    peak_table <- shiny::reactive({
      u <- peak_upload(); shiny::req(u)
      stitch_read_peak_table(u$datapath, u$name, stitch_upload_delimiter(u$name), input$peak_sheet %||% 1)
    })
    output$import_error <- shiny::renderUI({
      u <- peak_upload(); if (is.null(u)) return(NULL)
      tryCatch({ peak_table(); NULL },
        error = function(e) shiny::div(class = "notice error", paste(u$name, conditionMessage(e))))
    })
    output$peak_column_ui <- shiny::renderUI({
      if (!is.null(example_spec()) || is.null(input$peak) || identical(input$orientation, "features")) return(NULL)
      tryCatch({
        table <- peak_table()
        columns <- unique(attr(table, "original_headers") %||% names(table))
        shiny::selectInput(session$ns("peak_id_column"), "Peak-area sample-ID column (samples in rows)",
          c("Auto-detect" = "", stats::setNames(columns, columns)), selected = "")
      }, error = function(e) shiny::div(class = "notice error", conditionMessage(e)))
    })
    metadata <- shiny::reactive({
      u <- upload(); shiny::req(u)
      stitch_read_metadata_table(u$datapath, u$name, shared_sheet())
    })
    shiny::observeEvent(metadata(), {
      if (!is.null(example_spec())) return()
      columns <- names(metadata()); labels <- normalize_label(columns)
      guess <- function(pattern, fallback) {
        matches <- which(grepl(pattern, labels)); if (length(matches)) columns[matches[1L]] else fallback
      }
      shiny::updateSelectInput(session, "id_column", choices = columns,
        selected = if ("Acquired Sample ID" %in% columns) "Acquired Sample ID" else guess("acquired|acquisition|^mla", columns[1L]))
      shiny::updateSelectInput(session, "mls_column", choices = columns,
        selected = guess("submitted.*id|^mls", columns[1L]))
    })
    spec <- shiny::reactive({
      if (!is.null(example_spec())) return(example_spec())
      list(method = input$method %||% default_method,
      peak = input$peak, peak_sheet = input$peak_sheet %||% 1, peak_id_column = input$peak_id_column %||% "",
      metadata_upload = upload(), sheet = shared_sheet(),
      id_column = input$id_column, mls_column = input$mls_column,
      orientation = input$orientation %||% "auto", delimiter = stitch_upload_delimiter(input$peak$name %||% ""),
      id_type = input$id_type %||% "MLA", notes = input$notes,
      settings = list(prepared = !raw_only && isTRUE(input$prepared), annotation = isTRUE(input$annotation),
        intensity = isTRUE(input$intensity), threshold = input$threshold %||% 10000,
        missing_filter = isTRUE(input$missing_filter), presence = (input$presence %||% 50) / 100,
        impute = isTRUE(input$impute), fraction = (input$fraction %||% 20) / 100,
        normalization = if (raw_only) "none" else input$normalization %||% default_normalization))
    })
    list(spec = spec, metadata = metadata, peak_table = peak_table)
  })
}

stitching_ui <- function(id) {
  ns <- shiny::NS(id)
  ui <- shiny::div(class = "metlip-processing metlip-stitching", id = ns("container"), `data-metlip-prefix` = ns(""),
    shiny::div(class = "app-header", shiny::h1("Omics Stitching"),
      shiny::p("This workspace provides the tools needed to optimally stitch two omics data sets"),
      shiny::span(class = "app-version", "v2.12.7")),
    shiny::sidebarLayout(
      shiny::sidebarPanel(width = 3,
        shiny::textInput(ns("title"), "Project / report title", "Omics stitching diagnostics"),
        shiny::textInput(ns("author"), "Author", ""),
        shiny::tags$section(class = "stitch-example-section", `aria-label` = "Example data",
          shiny::h4("Example data"),
          shiny::actionButton(ns("use_example"), "Charge with example data", icon = shiny::icon("play"), class = "btn-primary", width = "100%"),
          shiny::conditionalPanel("output.example_active", ns = ns,
            shiny::tags$a("See corresponding publication",
              href = "https://www.tandfonline.com/doi/full/10.1080/19490976.2026.2778845",
              target = "_blank", rel = "noopener noreferrer", class = "btn btn-default btn-block"),
            shiny::actionButton(ns("use_own_files"), "Use own files", class = "btn-default", width = "100%"))),
        shiny::uiOutput(ns("file_progress")),
        shiny::conditionalPanel("!output.metadata_confirmed", ns = ns,
          shiny::h4("Shared sample metadata"),
          shiny::fileInput(ns("shared_metadata"), "Shared sample metadata", accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls")),
          shiny::uiOutput(ns("shared_sheet_ui")), shiny::uiOutput(ns("shared_metadata_status")),
          shiny::actionButton(ns("confirm_metadata"), "Confirm metadata and continue", class = "btn-primary")),
        shiny::conditionalPanel("output.active_a", ns = ns,
          stitch_dataset_ui(ns("a"), "Dataset A"),
          shiny::actionButton(ns("review_a"), "Review Dataset A", class = "btn-primary")),
        shiny::conditionalPanel("output.active_b", ns = ns,
          stitch_dataset_ui(ns("b"), "Dataset B", raw_only = TRUE),
          shiny::actionButton(ns("review_b"), "Review Dataset B", class = "btn-primary")),
        shiny::conditionalPanel("output.metadata_confirmed && !output.example_active", ns = ns,
          shiny::actionLink(ns("edit_metadata"), "Edit metadata"), shiny::br(),
          shiny::actionLink(ns("edit_a"), "Edit Dataset A")),
        shiny::conditionalPanel("output.files_confirmed", ns = ns,
        shiny::conditionalPanel("!output.example_active", ns = ns, shiny::actionLink(ns("edit_b"), "Edit Dataset B")),
        shiny::hr(),
        shiny::conditionalPanel("output.analysis_ready", ns = ns,
        shiny::div(class = "stitch-route-switch", shiny::radioButtons(ns("route"), "Stitch using", c("Common-metabolite handles" = "handle", "Reference total sum" = "total"), inline = TRUE)),
        shiny::selectInput(ns("reference"), "Reference dataset", c("Dataset A" = "A", "Dataset B" = "B")),
        shiny::uiOutput(ns("direction")),
        shiny::conditionalPanel("input.route === 'total'", ns = ns,
          shiny::checkboxInput(ns("pre_total_confirm"), "Both inputs are before normalization", FALSE)),
        shiny::uiOutput(ns("prepare_control")),
        shiny::conditionalPanel("input.route === 'handle'", ns = ns,
          shiny::uiOutput(ns("class_ui")), shiny::uiOutput(ns("scope"))),
        shiny::selectInput(ns("transform"), "PCA transformation", c("None" = "none", "Log2" = "log2")),
        shiny::selectInput(ns("scaling"), "PCA feature scaling", c("Unit variance" = "unit", "Pareto" = "pareto", "Center only" = "center", "None" = "none")),
        shiny::selectInput(ns("color"), "Color PCA scores by", c("None" = "")),
        shiny::selectInput(ns("shape"), "Shape PCA scores by", c("None" = "")),
        shiny::selectizeInput(ns("palette"), "PCA scores palette", stitch_palette_choices(), selected = "Dark 2"),
        shiny::actionButton(ns("assess"), "Run stitching assessment", class = "btn-primary stitch-assess-scroll", width = "100%"),
        shiny::helpText("Changing source inputs clears review and results. Settings changed after assessment require reassessment and a new committed result.")))),
      shiny::mainPanel(width = 9,
        shiny::uiOutput(ns("status")),
        shiny::tabsetPanel(id = ns("tabs"),
          shiny::tabPanel("Input review", value = "review",
            shiny::uiOutput(ns("metadata_preview")),
            shiny::uiOutput(ns("acquisition_review")),
            shiny::uiOutput(ns("sample_review")), shiny::uiOutput(ns("metadata_review"))),
          shiny::tabPanel("Preprocessing", value = "preprocessing",
            shiny::conditionalPanel("input.route === 'handle'", ns = ns,
              shiny::uiOutput(ns("feature_cards")),
              shiny::selectInput(ns("feature_list"), "Feature list", c("Shared" = "shared", "Reference only" = "only_a", "Second method only" = "only_b")),
              table_output(ns("features"))),
            shiny::h4("Processing audit"), table_output(ns("preprocessing_audit"))),
          shiny::tabPanel("Stitch diagnostics", value = "diagnostics",
            shiny::uiOutput(ns("optimal")),
            shiny::conditionalPanel("input.route === 'handle'", ns = ns,
              shiny::radioButtons(ns("selection_mode"), "Handle selection", c("Use optimized handle" = "auto", "Choose manually" = "manual"), inline = TRUE),
              shiny::conditionalPanel("input.selection_mode === 'manual'", ns = ns,
                shiny::selectizeInput(ns("manual_handle"), "Selected handle", character())),
              shiny::div(class = "stitch-agreement-plot",
                shiny::plotOutput(ns("agreement"), height = "500px",
                  hover = shiny::hoverOpts(ns("agreement_hover"), delay = 30, delayType = "throttle", nullOutside = TRUE)),
                shiny::uiOutput(ns("agreement_tooltip"))),
              shiny::plotOutput(ns("ranking_plot"), height = "500px"),
              shiny::tags$details(shiny::tags$summary("All assessment results"), table_output(ns("ranking")))),
            shiny::conditionalPanel("input.route === 'total'", ns = ns,
              shiny::h4("Reference total-sum factors"), table_output(ns("total_factors")))),
          shiny::tabPanel("PCA Pairs", value = "pca_pairs", shiny::uiOutput(ns("pca_pairs_panel"))),
          shiny::tabPanel("3D PCA", value = "pca_3d", shiny::uiOutput(ns("pca_3d_panel"))),
          shiny::tabPanel("2D PCA", value = "pca_2d", shiny::uiOutput(ns("pca_2d_panel"))),
          shiny::tabPanel("Results & downloads", value = "results",
            shiny::selectInput(ns("overlap"), "Overlapping metabolites in final export",
              c("Prefer reference method" = "A", "Prefer second method" = "B", "Keep both methods" = "both", "Choose per metabolite" = "custom"), selected = "B"),
            shiny::uiOutput(ns("overlap_ui")),
            shiny::textAreaInput(ns("rationale"), "Selection / review notes", "", rows = 3),
            shiny::actionButton(ns("commit"), "5. Commit final result", class = "btn-primary"),
            shiny::uiOutput(ns("committed_status")),
            shiny::div(class = "download-row", shiny::downloadButton(ns("csv"), "Final CSV"),
              shiny::downloadButton(ns("qmd"), "Quarto document (.qmd)", class = "stitch-report-download"),
              shiny::downloadButton(ns("html"), "HTML report", class = "stitch-report-download"),
              shiny::downloadButton(ns("bundle"), "Reproducible report bundle")),
            shiny::div(id = ns("report_busy"), class = "stitch-report-thinking", hidden = NA, role = "status", `aria-live` = "polite",
              stitch_ion_orbit(), " Preparing Quarto report…"),
            shiny::helpText("Reports contain selected parameters and PCA figures. The bundle contains separate numerical exports. HTML is prepared once per committed result."),
            shiny::uiOutput(ns("report_setup"))),
          shiny::tabPanel("Methods & help", value = "help",
            shiny::h3("How Omics Stitching works"),
            shiny::p("Stitching aligns the same submitted samples across two MS methods, applies a sample-specific multiplier, and combines their feature measurements. PCA then summarizes the combined sample patterns and helps assess candidate handles. The formulas below describe this tab's calculations."),
            shiny::h4("Sample review and preprocessing"),
            shiny::p("Shared metadata links each method's acquired sample ID to a submitted sample ID. The two datasets are aligned by submitted sample ID, keeping only samples present in both methods. Blanks and QCs are excluded."),
            shiny::p("Raw-data preprocessing sets negative values to zero and removes d7_SPLASH standards and all-missing features. Optional annotation filtering retains approved signals, cleans metabolite names and keeps the strongest approved signal per metabolite. Intensity and detection filters remove features below the selected thresholds. Optional imputation replaces missing values with a selected fraction of each feature's smallest detected value; features with no detected values are removed."),
            shiny::p("Optional within-method total-sum normalization is available for Dataset A; Dataset B enters as raw, unnormalized peak areas. Prepared Dataset A skips cleanup, filtering and imputation. All preprocessing uses the paired study samples."),
            shiny::tags$details(open = NA,
              shiny::tags$summary("1. Handle stitching: align a shared metabolite"),
              shiny::p("Let A be the reference method and B the second method after the selected preprocessing and optional within-method normalization. A[f,s] and B[g,s] are feature intensities for the same matched sample s. A handle h is a feature with the exact same identifier in both methods."),
              stitch_equation("handle"),
              shiny::p("One multiplier is calculated per sample and applied to every feature in B for that sample. For example, reference-handle intensity 100 and second-method intensity 25 give c = 4: all second-method measurements in that sample are multiplied by 4, so the two handle measurements agree exactly. Another sample can have a different multiplier."),
              shiny::p("Within a sample, ratios between B features are preserved. Across samples, the multipliers can change feature patterns, including biological variation associated with the handle. This assumes the handle's method-to-method ratio is a useful scale correction for the other B features; it does not establish absolute concentrations or correct every feature-specific measurement bias. Handle values must be finite and positive. Imputed handle cells are recorded for review.")),
            shiny::tags$details(
              shiny::tags$summary("2. Reference-total stitching: share one sample factor across both methods"),
              shiny::p("For this route, use inputs before within-method normalization. Sum the retained reference features after the selected filtering and imputation, using matched study samples only. Let T[s] be the reference total and T_bar its arithmetic mean across matched samples."),
              stitch_equation("total"),
              shiny::p("Both methods receive the same factor exactly once. Reference totals become T_bar; second-method totals are not forced to that target. Ratios between any two measurements within a sample are preserved, including B/A for a shared compound. Unlike the handle route, this does not force paired method measurements to equal each other."),
              shiny::p("Within-method TSN selections are bypassed. If using TSN within a method in the handle route, that method uses the same mean-total / sample-total formula independently. Total-sum normalization assumes reference total differences are appropriate to remove; large biological changes in total signal can therefore influence the result. Totals must be finite and positive. Already-normalized prepared data cannot recover original totals.")),
            shiny::tags$details(
              shiny::tags$summary("3. Euclidean geometry: each sample is a point"),
              shiny::p("After stacking the features from both methods, PCA uses a matrix with n matched samples as rows and p feature measurements as columns. Each sample is a point in p-dimensional space. The Euclidean distance between two sample vectors z_i and z_j is the square root of the sum of squared coordinate differences:"),
              stitch_equation("distance"),
              shiny::p("The coordinates z are the values after the chosen PCA transformation and scaling. Raw intensities give large-valued or highly variable features more influence on distance. Log2, centering and scaling change the geometry, so distances and PCA rankings depend on those choices. Metadata colors and shapes label points; they do not enter the PCA fit.")),
            shiny::tags$details(
              shiny::tags$summary("4. PCA preparation: transformation, centering and feature scaling"),
              shiny::p("Optional log2 transformation is applied first and requires strictly positive values. A ratio of 2 then becomes a difference of 1. For each transformed feature, let mu be its sample mean and s its sample standard deviation. The available coordinate definitions are:"),
              stitch_equation("scaling"),
              shiny::p("Unit variance gives each retained feature unit sample variance. Pareto moderates variance differences while retaining more influence from variable features. Centering moves the origin to the sample mean and alone preserves pairwise Euclidean distances. None leaves the origin and scale unchanged after any selected log2 transformation."),
              shiny::p("This Stitching implementation excludes constant or numerically near-constant features from every PCA fit, including None; they remain in data exports. PCA requires at least three matched samples, complete finite values, at least two varying features and two nondegenerate components. Missing values can prevent PCA while still permitting reference-total data export.")),
            shiny::tags$details(
              shiny::tags$summary("5. PCA dimension reduction: scores, loadings and retained information"),
              shiny::p("The app uses singular value decomposition, as implemented by R's prcomp. For the prepared coordinate matrix Z, the columns of V are orthogonal feature directions, D contains singular values, and U describes sample coordinates before multiplication by D:"),
              stitch_equation("pca"),
              shiny::p("PC1 captures the greatest sum of squares along one direction; PC2 captures the greatest remaining amount subject to being orthogonal to PC1. With centered data these are directions of greatest variance. Scores locate samples on these axes; loadings are the feature coefficients in V. Loadings here are rotation coefficients, not feature-PC correlations. Axis signs may flip without changing the geometry."),
              shiny::p("Keeping the first k components gives the best rank-k approximation in the least-squares sense. In the full PC space, Euclidean distances between sample coordinates are preserved. A plot of only two PCs can shorten distances and hide differences carried by omitted components. For example, a difference vector (3, 4, 12) in PC coordinates has length 13; its first-two-PC projection has length 5."),
              shiny::p("The scree plot reports each component's contribution. For centered PCA, these percentages describe variance; with None, they describe uncentered sums of squares. A high two-PC percentage describes the matrix globally and does not guarantee that every feature pair is well represented. PCA is exploratory: visual separation alone does not establish statistical significance, causation or a successful correction."),
              shiny::p("PCA reduces dimensions for diagnostics and visualization. It does not replace the exported stitched intensities with PC scores. The display can show other PC axes, but handle ranking always uses PC1 and PC2."),
              shiny::p(shiny::tags$a(href = "https://stat.ethz.ch/R-manual/R-devel/library/stats/html/prcomp.html",
                target = "_blank", rel = "noopener noreferrer", "Reference: R documentation for prcomp and its SVD calculation."))),
            shiny::tags$details(
              shiny::tags$summary("6. Handle assessment: angles and lengths of paired loading vectors"),
              shiny::p("For each candidate handle, the app stitches the two methods and refits PCA with both method measurements retained. For each other shared compound, take u and v to be its reference-method and second-method rotation vectors in PC1-PC2. The handle itself stays in the PCA fit but is excluded from its own agreement assessment."),
              stitch_equation("agreement"),
              shiny::p("The angle term is 0 for the same direction, 1 for perpendicular vectors, and 2 for opposite directions. The length term uses the natural logarithm: it is 0 for equal lengths and gives the same error for a twofold or one-half length ratio. Pairs with a missing method measurement in the fitted PCA or effectively zero projected vector length cannot be assessed."),
              shiny::p("Agreement_score is a Euclidean length in this two-error coordinate system. It combines angular disagreement and relative radial disagreement; it is not the direct Euclidean distance between the two plotted loading points, nor a distance between raw intensity profiles. Same direction and length give score 0. Both errors are dimensionless and combined without an additional fitted weight."),
              stitch_equation("ranking"),
              shiny::p("Lower scores favor agreement that is both close on average and consistent across other shared compounds. At least two usable pairs are required to calculate the ranking. The 1.5 multiplier is a heuristic penalty for spread, not a confidence interval or a hypothesis test. Ties and failed candidates are retained for review. Candidates with different numbers of evaluable compounds should be compared cautiously."),
              shiny::p("Every handle candidate in scope is tested independently; class scope limits candidate handles only. Assessment still uses all other usable shared compounds. Rankings depend on preprocessing, the selected sample set, transformation, feature scaling and the two-PC projection. A low score supports exploratory agreement in that representation; it does not prove that the selected handle is biologically stable or optimal for an independent dataset.")),
            shiny::tags$details(
              shiny::tags$summary("7. Final overlap decisions and interpretation"),
              shiny::p("Candidate PCA retains both measurements of shared compounds so their loadings can be compared. The final export follows your overlap policy: prefer one method, keep both, or choose per compound. Keeping both gives that compound two feature columns in PCA and can increase its influence."),
              shiny::p("After overlap resolution the app fits final PCA again, so its axes and component percentages can differ from candidate diagnostics. No averaging of overlapping measurements is performed. The committed snapshot records the chosen factors, features, settings and decisions. Review handle imputation, sample exclusions, factor sizes and PCA sensitivity before interpreting the stitched matrix.")))))))
  htmltools::attachDependencies(ui, list(metlip_processing_module_dependency(),
    htmltools::htmlDependency("metlip-stitching", "0.9.2",
      src = c(file = metlip_stitching_resource("www")), stylesheet = "stitching.css", script = "stitching.js")))
}

stitching_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    example_data <- shiny::reactiveVal(NULL)
    example_controls <- shiny::reactiveVal(NULL)
    shared_metadata <- shiny::reactive({
      example <- example_data()
      if (is.null(example)) input$shared_metadata else example$metadata_upload
    })
    sheet <- shiny::reactive({
      example <- example_data()
      if (is.null(example)) input$shared_sheet %||% 1 else example$preset$metadata$sheet
    })
    example_spec <- function(i) shiny::reactive({
      example <- example_data()
      if (!is.null(example)) example$reviews[[i]]$spec else NULL
    })
    a <- stitch_dataset_server("a", shared_metadata, "TCMU", "tsn", sheet, example_spec = example_spec(1L))
    b <- stitch_dataset_server("b", shared_metadata, "SCFA", "none", sheet, raw_only = TRUE, example_spec = example_spec(2L))
    state <- shiny::reactiveValues(review = NULL, matched = NULL, ready = NULL, prepared = NULL,
      metadata_confirmed = FALSE, confirmed = c(FALSE, FALSE), reviewing = 1L, revision = c(0L, 0L),
      assessment = NULL, committed = NULL, notice = "Start by uploading and confirming the shared sample metadata.")
    clear <- function(level = "review") {
      levels <- c("review", "matched", "ready", "prepared", "assessment", "committed")
      for (key in levels[seq.int(match(level, levels), length(levels))]) state[[key]] <- NULL
    }
    attempt <- function(code) tryCatch(force(code), error = function(e) {
      state$notice <- conditionMessage(e); shiny::showNotification(state$notice, type = "error", duration = 10); NULL
    })
    specs <- shiny::reactive(list(a$spec(), b$spec()))
    output$shared_sheet_ui <- shiny::renderUI({
      u <- input$shared_metadata
      if (is.null(u) || !stitch_peak_is_excel(u$name)) return(NULL)
      tryCatch(shiny::selectInput(ns("shared_sheet"), "Metadata sheet", readxl::excel_sheets(u$datapath)),
        error = function(e) shiny::div(class = "notice error", conditionMessage(e)))
    })
    output$shared_metadata_status <- shiny::renderUI({
      if (is.null(input$shared_metadata)) return(NULL)
      tryCatch({ m <- a$metadata(); shiny::p(paste(nrow(m), "sample metadata rows read.")) },
        error = function(e) shiny::div(class = "notice error", conditionMessage(e)))
    })
    output$metadata_preview <- shiny::renderUI({
      if (state$metadata_confirmed || is.null(input$shared_metadata)) return(NULL)
      tryCatch({
        m <- utils::head(a$metadata(), 5L)
        shiny::tagList(shiny::h4("Shared metadata preview"),
          shiny::div(class = "stitch-review-scroll", shiny::tags$table(class = "table table-striped",
            shiny::tags$thead(shiny::tags$tr(lapply(names(m), shiny::tags$th))),
            shiny::tags$tbody(lapply(seq_len(nrow(m)), function(i)
              shiny::tags$tr(lapply(m[i, , drop = FALSE], function(v) shiny::tags$td(as.character(v)))))))))
      }, error = function(e) shiny::div(class = "notice error", conditionMessage(e)))
    })
    output$metadata_confirmed <- function(...) state$metadata_confirmed
    output$active_a <- function(...) state$metadata_confirmed && !state$confirmed[1]
    output$active_b <- function(...) state$metadata_confirmed && state$confirmed[1] && !state$confirmed[2]
    output$files_confirmed <- function(...) all(state$confirmed)
    output$analysis_ready <- function(...) !is.null(state$ready)
    output$example_active <- function(...) !is.null(example_data())
    for (key in c("metadata_confirmed", "active_a", "active_b", "files_confirmed", "analysis_ready", "example_active"))
      shiny::outputOptions(output, key, suspendWhenHidden = FALSE)
    output$file_progress <- shiny::renderUI({
      completed <- c(state$metadata_confirmed, state$confirmed, !is.null(state$committed))
      current <- if (all(completed)) 0L else which(!completed)[1L]
      labels <- c("Shared metadata", "Dataset A", "Dataset B", "Stitching & PCA")
      shiny::tags$ul(class = "stitch-steps", `aria-label` = "Stitching progress",
        lapply(seq_along(labels), function(i) {
          status <- if (completed[i]) "Complete" else if (i == current) "Current step" else "Next"
          shiny::tags$li(class = paste("stitch-step", if (completed[i]) "complete" else if (i == current) "current" else "pending"),
            `aria-current` = if (i == current) "step" else NULL,
            shiny::tags$span(class = "stitch-step-marker", `aria-hidden` = "true",
              if (completed[i]) shiny::icon("check") else shiny::tags$span(class = "stitch-empty-box")),
            shiny::tags$div(shiny::strong(labels[i]), shiny::tags$small(status)))
        }))
    })
    invalidate_file <- function(j) {
      clear("matched")
      state$confirmed[j:2] <- FALSE
      if (!is.null(state$review)) {
        r <- state$review; r[j:2] <- rep(list(NULL), length(j:2)); state$review <- r
      }
      state$reviewing <- j
      state$notice <- paste("Dataset", c("A", "B")[j], "changed. Review this file again.")
    }
    shiny::observeEvent(list(shared_metadata(), sheet()), {
      if (!is.null(example_data())) return()
      clear(); state$metadata_confirmed <- FALSE; state$confirmed <- c(FALSE, FALSE)
      state$notice <- if (is.null(shared_metadata())) "Start by uploading and confirming the shared sample metadata." else
        "Review and confirm the shared sample metadata, then review each peak-area file."
    }, ignoreInit = TRUE, priority = 110)
    shiny::observeEvent(a$spec(), {
      if (is.null(example_data()) && length(state$review) >= 1L && !is.null(state$review[[1L]])) invalidate_file(1L)
    }, ignoreInit = TRUE, priority = 100)
    shiny::observeEvent(b$spec(), {
      if (is.null(example_data()) && length(state$review) >= 2L && !is.null(state$review[[2L]])) invalidate_file(2L)
    }, ignoreInit = TRUE, priority = 100)
    shiny::observeEvent(input$confirm_metadata, attempt({
      scroll_review()
      if (is.null(input$shared_metadata)) stop("Upload the shared sample metadata first.")
      m <- a$metadata()
      if (anyDuplicated(names(m)) || any(!nzchar(names(m)))) stop("Metadata headers must be unique and nonempty.")
      if (ncol(m) < 2L) stop("Metadata needs acquired-ID and submitted-ID columns.")
      state$metadata_confirmed <- TRUE
      state$notice <- "Metadata confirmed. Upload Dataset A, then review its settings."
    }))
    shiny::observeEvent(input$edit_metadata, {
      clear(); state$metadata_confirmed <- FALSE; state$confirmed <- c(FALSE, FALSE)
      shiny::updateTabsetPanel(session, "tabs", selected = "review")
    })
    shiny::observeEvent(input$edit_a, { invalidate_file(1L); shiny::updateTabsetPanel(session, "tabs", selected = "review") })
    shiny::observeEvent(input$edit_b, { invalidate_file(2L); shiny::updateTabsetPanel(session, "tabs", selected = "review") })
    shiny::observe({
      for (tab in c("preprocessing", "diagnostics", "pca_pairs", "pca_3d", "pca_2d", "results")) {
        if (is.null(state$ready)) shiny::hideTab("tabs", tab, session = session)
        else shiny::showTab("tabs", tab, session = session)
      }
    })
    shiny::observeEvent(list(input$route, input$reference, input$pre_total_confirm), {
      pending <- example_controls()
      if (!is.null(pending)) {
        if (identical(list(route = input$route, reference = input$reference,
            confirmed = isTRUE(input$pre_total_confirm)), pending)) example_controls(NULL)
        return()
      }
      clear("prepared")
    }, ignoreInit = TRUE, priority = 90)
    shiny::observeEvent(list(input$classes, input$transform, input$scaling), clear("assessment"), ignoreInit = TRUE, priority = 80)
    shiny::observeEvent(list(input$selection_mode, input$manual_handle, input$overlap, input$color,
      input$shape, input$palette, input$pc_x, input$pc_y, input$title, input$author, input$rationale), clear("committed"), ignoreInit = TRUE, priority = 70)

    output$status <- shiny::renderUI({
      heading <- if (!state$metadata_confirmed) "Shared metadata" else if (!state$confirmed[1])
        "Review Dataset A" else if (!state$confirmed[2]) "Review Dataset B" else
          if (is.null(state$ready)) "Resolve metadata conflicts" else "Stitching & PCA"
      shiny::div(class = "stitch-stage-card", tabindex = "-1", role = "status",
        shiny::span(class = "stitch-step-label", "Current step"), shiny::h3(heading), shiny::p(state$notice))
    })
    scroll_review <- function() session$onFlushed(function() {
      session$sendCustomMessage("metlip-stitching-scroll", list(container = ns("container")))
    }, once = TRUE)
    output$direction <- shiny::renderUI({
      s <- specs(); ref <- if ((input$reference %||% "A") == "A") 1L else 2L
      if ((input$route %||% "handle") == "handle") shiny::helpText(paste("Scale", s[[3L - ref]]$method, "to", s[[ref]]$method, "and combine both datasets.")) else
        shiny::helpText(paste("Apply", s[[ref]]$method, "total-sum factors to BOTH datasets. Within-method normalization is bypassed."))
    })
    review_file <- function(i) {
      if (!state$metadata_confirmed) stop("Confirm shared metadata first.")
      if (i == 2L && !state$confirmed[1]) stop("Confirm Dataset A before reviewing Dataset B.")
      invalidate_file(i)
      s <- specs()
      if (i == 2L && s[[1]]$method == s[[2]]$method) stop("Choose two distinct MS methods.")
      if (is.null(s[[i]]$peak)) stop("Upload the peak-area file for Dataset ", c("A", "B")[i], ".")
      r <- tryCatch({
        z <- s[[i]]
        meta <- if (i == 1L) a$metadata() else b$metadata()
        peak_table <- if (i == 1L) a$peak_table() else b$peak_table()
        sample_key <- if (z$id_type == "MLS") z$mls_column else z$id_column
        peak <- stitch_parse_peak_table(peak_table, z$orientation, meta[[sample_key]],
          if (nzchar(z$peak_id_column)) z$peak_id_column else NULL)
        r <- stitch_review_dataset(peak, meta,
          if (z$id_type == "MLS") z$mls_column else z$id_column, z$mls_column, z$method,
          z$id_type)
        r$spec <- z
        r$provenance <- data.frame(File_role = c("Peak area", "Metadata", if (!is.null(z$notes)) "Peak annotations"),
          Filename = c(z$peak$name, z$metadata_upload$name, z$notes$name),
          Sheet = c(peak$import$Sheet,
            if (stitch_peak_is_excel(z$metadata_upload$name)) as.character(z$sheet) else "",
            if (!is.null(z$notes)) ""),
          Import_cleanup = c(paste0(peak$import$Layout, "; removed data rows: ",
            paste(peak$import$Removed_data_rows, collapse = ","), "; N/A measurements: ", peak$import$Missing_measurements),
            "", if (!is.null(z$notes)) ""),
          MD5 = unname(tools::md5sum(c(z$peak$datapath, z$metadata_upload$datapath, z$notes$datapath))))
        r
      }, error = function(e) stop("Dataset ", c("A", "B")[i], " (", s[[i]]$peak$name, "): ", conditionMessage(e), call. = FALSE))
      reviews <- state$review %||% list(NULL, NULL); reviews[i] <- list(r); state$review <- reviews
      state$revision[i] <- state$revision[i] + 1L
      state$reviewing <- i
      state$notice <- paste("Dataset", c("A", "B")[i], "read. Review exceptions and confirm this file.")
      shiny::updateTabsetPanel(session, "tabs", selected = "review")
    }
    shiny::observeEvent(input$review_a, { scroll_review(); attempt(review_file(1L)) })
    shiny::observeEvent(input$review_b, { scroll_review(); attempt(review_file(2L)) })
    output$acquisition_review <- shiny::renderUI({
      r <- state$review
      if (is.null(r) || is.null(r[[state$reviewing]]) || state$confirmed[state$reviewing])
        return(if (all(state$confirmed)) shiny::div(class = "stitch-completion-card",
          shiny::icon("check-circle"), shiny::div(shiny::h4("Both files confirmed"),
            shiny::p("Submitted samples are paired automatically across methods."))) else
              shiny::p("Upload and review the current file to inspect any sample issues."))
      sections <- lapply(state$reviewing, function(j) {
        s <- r[[j]]$samples
        issues <- which(s$Role == "Study" & s$Review_issue != "Matched")
        rows <- lapply(issues, function(i) {
          key <- decision_key("decision", j, i); mapping <- decision_key("mapping", j, i)
          shiny::tags$tr(shiny::tags$td(s$Input_ID[i], shiny::tags$small(paste(" occurrence", s$Position[i]))),
            shiny::tags$td(s$Review_issue[i]),
            shiny::tags$td(shiny::selectInput(ns(mapping), NULL,
              choices = c("Unmapped" = "", stats::setNames(r[[j]]$mapping_choices[[i]], r[[j]]$mapping_choices[[i]])), selected = s$MLS[i], selectize = FALSE)),
            shiny::tags$td(shiny::selectInput(ns(key), NULL, c("Remove" = "exclude", "Keep" = "keep", "Review" = "review"), selected = s$Decision[i], selectize = FALSE)) )
        })
        repeated <- base::table(s$MLS[s$Role == "Study" & nzchar(s$MLS)])
        shiny::tagList(shiny::h4(paste(r[[j]]$method, "acquisitions")),
          shiny::p(paste(r[[j]]$peak$import$Format,
            if (nzchar(r[[j]]$peak$import$Sheet)) paste("sheet:", r[[j]]$peak$import$Sheet) else "",
            if (r[[j]]$peak$import$Orientation == "features") "- features in rows; sample IDs from column headers" else
              paste("- samples in rows; sample-ID column:", r[[j]]$peak$import$Sample_ID_column))),
          shiny::p(paste(r[[j]]$peak$import$Layout,
            if (length(r[[j]]$peak$import$Removed_data_rows)) paste("- removed leading marker data row", paste(r[[j]]$peak$import$Removed_data_rows, collapse = ",")) else "- no marker rows removed",
            "- N/A measurements:", r[[j]]$peak$import$Missing_measurements)),
          cards(c("Study acquisitions" = sum(s$Role == "Study"),
            "Blanks excluded" = sum(s$Role == "Blank"), "QCs excluded" = sum(s$Role == "QC"),
            "Unmapped study IDs" = sum(s$Role == "Study" & s$Mapping == "Unmapped"),
            "Conflicting ID mappings" = sum(s$Role == "Study" & s$Mapping == "Conflicting MLA mapping"),
            "Multiple-acquisition MLS groups" = sum(repeated > 1L))),
          if (length(issues)) shiny::div(class = "stitch-review-scroll", shiny::tags$table(class = "table table-striped",
            shiny::tags$thead(shiny::tags$tr(lapply(c("Input ID / position", "Issue", "Submitted ID", "Decision"), shiny::tags$th))),
            shiny::tags$tbody(rows))) else shiny::p("No sample issues found."))
      })
      shiny::tagList(sections, shiny::p("Unmapped samples default to Remove. Blanks and QCs are excluded automatically."),
        shiny::actionButton(ns("apply_review"), paste("Confirm Dataset", c("A", "B")[state$reviewing],
          if (state$reviewing == 1L) "and continue" else "and finish file review"), class = "btn-primary"))
    })
    decision_key <- function(kind, j, i) paste(kind, j, state$revision[j], i, sep = "_")
    acquisition_signature <- shiny::reactive({
      shiny::req(state$review)
      unlist(lapply(seq_along(state$review), function(j) {
        d <- state$review[[j]]$samples %||% data.frame()
        unlist(lapply(seq_len(nrow(d)), function(i)
          c(input[[decision_key("decision", j, i)]] %||% d$Decision[i],
            input[[decision_key("mapping", j, i)]] %||% d$MLS[i])))
      }))
    })
    shiny::observeEvent(acquisition_signature(), {
      if (!is.null(state$matched) && !identical(acquisition_signature(), state$matched$signature)) {
        clear("matched"); state$notice <- "Acquisition choices changed. Apply the review decisions again."
      }
    }, ignoreInit = TRUE, priority = 60)
    shiny::observeEvent(input$apply_review, attempt({
      scroll_review()
      if (is.null(state$review) || is.null(state$review[[state$reviewing]])) stop("Review this file before confirming it.")
      clear("matched")
      j <- state$reviewing
      if (state$confirmed[j]) stop("This file is already confirmed. Review the next file or choose Edit to change it.")
      if (j == 2L && !state$confirmed[1]) stop("Confirm Dataset A first.")
      r <- state$review
      r[[j]] <- local({
        d <- state$review[[j]]$samples
        d$Decision <- vapply(seq_len(nrow(d)), function(i) input[[decision_key("decision", j, i)]] %||% d$Decision[i], character(1))
        d$MLS <- vapply(seq_len(nrow(d)), function(i) input[[decision_key("mapping", j, i)]] %||% d$MLS[i], character(1))
        stitch_resolve_acquisitions(state$review[[j]], d)
      })
      state$review <- r; state$confirmed[j] <- TRUE
      if (!all(state$confirmed)) {
        state$notice <- "Dataset A confirmed. Upload and review Dataset B."
        return()
      }
      ids <- lapply(r, function(z) z$samples$MLS[z$samples$Decision == "keep"])
      shared <- intersect(ids[[1]], ids[[2]])
      if (!length(shared)) {
        state$confirmed[2] <- FALSE
        stop("No matched MLS samples remain between methods. Check Dataset B's sample IDs and shared metadata.")
      }
      state$matched <- list(reviews = r, ids = shared, only_a = setdiff(ids[[1]], ids[[2]]),
        only_b = setdiff(ids[[2]], ids[[1]]), metadata = stitch_metadata_review(r, shared), signature = acquisition_signature())
      if (!length(state$matched$metadata$conflicts)) finalize_samples()
      else state$notice <- "Files confirmed. Resolve the metadata conflicts shown below."
    }))
    cards <- function(values) shiny::div(class = "metric-grid", lapply(names(values), function(label)
      shiny::div(class = "metric", shiny::strong(values[[label]]), shiny::span(label))))
    output$sample_review <- shiny::renderUI({
      m <- state$matched; if (is.null(m)) return(NULL)
      shiny::tagList(cards(c("Submitted samples paired across methods" = length(m$ids),
        "Samples without a partner removed" = length(m$only_a) + length(m$only_b))),
        if (length(m$only_a) || length(m$only_b)) shiny::div(class = "notice warn",
          "Samples without a partner in the other method were removed: ",
          paste(c(m$only_a, m$only_b), collapse = ", ")))
    })
    output$metadata_review <- shiny::renderUI({
      m <- state$matched; if (is.null(m)) return(NULL)
      if (!length(m$metadata$conflicts)) return(NULL)
      conflicts <- lapply(seq_along(m$metadata$conflicts), function(i) {
        z <- m$metadata$conflicts[[i]]
        shiny::selectInput(ns(paste0("conflict_", i)), paste(z$MLS, z$Field), c("Choose value" = "", stats::setNames(z$Choices, z$Choices)))
      })
      shiny::tagList(shiny::h4(paste("Metadata conflicts:", length(conflicts))), conflicts,
        shiny::actionButton(ns("confirm_samples"), "Confirm samples and metadata", class = "btn-primary"))
    })
    finalize_samples <- function() {
      m <- state$matched
      if (is.null(m)) stop("Apply acquisition decisions before confirming samples and metadata.")
      clear("ready")
      values <- vapply(seq_along(m$metadata$conflicts), function(i) input[[paste0("conflict_", i)]] %||% "", character(1))
      meta <- stitch_apply_metadata(m$metadata, values)
      # Preserve instrument batch labels without hiding uploaded metadata fields.
      for (j in seq_along(m$reviews)) {
        rr <- m$reviews[[j]]$samples
        rr <- rr[rr$Decision == "keep", , drop = FALSE]
        batch <- rr$Data_batch[match(m$ids, rr$MLS)]
        if (any(!is.na(batch) & nzchar(batch))) {
          key <- make.unique(c(names(meta$metadata), paste0(m$reviews[[j]]$method, "_data_batch")))
          meta$metadata[[utils::tail(key, 1L)]] <- batch
        }
      }
      state$ready <- c(m, list(resolved_metadata = meta$metadata, metadata_audit = meta$audit,
        conflict_values = values, intersection_approved = TRUE))
      choices <- c("None" = "", stats::setNames(setdiff(names(meta$metadata), "MLS"), setdiff(names(meta$metadata), "MLS")))
      shiny::updateSelectInput(session, "color", choices = choices, selected = "")
      shape_fields <- setdiff(names(meta$metadata), "MLS")
      shape_fields <- shape_fields[vapply(meta$metadata[shape_fields], function(z) length(unique(z[!is.na(z)])) <= 6L, logical(1))]
      shiny::updateSelectInput(session, "shape", choices = c("None" = "", stats::setNames(shape_fields, shape_fields)), selected = "")
      state$notice <- "File review complete. Choose the stitching settings and preprocess the paired samples."
    }
    shiny::observeEvent(input$confirm_samples, attempt(finalize_samples()))
    shiny::observeEvent(input$use_example, attempt({
      loaded <- shiny::withProgress(message = "Preparing example data", value = .2, stitch_load_example())
      controls <- list(route = "handle", reference = "A", confirmed = FALSE)
      current <- list(route = input$route, reference = input$reference, confirmed = isTRUE(input$pre_total_confirm))
      example_controls(if (identical(current, controls)) NULL else controls)
      shiny::updateRadioButtons(session, "route", selected = "handle")
      shiny::updateSelectInput(session, "reference", selected = "A")
      shiny::updateCheckboxInput(session, "pre_total_confirm", value = FALSE)
      shiny::updateSelectInput(session, "transform", selected = "none")
      shiny::updateSelectInput(session, "scaling", selected = "unit")
      shiny::updateRadioButtons(session, "selection_mode", selected = "auto")
      shiny::updateSelectInput(session, "overlap", selected = "B")
      clear()
      example_data(loaded)
      state$metadata_confirmed <- TRUE; state$confirmed <- c(TRUE, TRUE)
      state$review <- loaded$reviews; state$reviewing <- 2L
      state$revision <- state$revision + 1L
      matched <- loaded$matched; matched$signature <- acquisition_signature()
      state$matched <- matched
      finalize_samples()
      state$prepared <- loaded$prepared
      classes <- sort(unique(stitch_feature_class(intersect(rownames(loaded$prepared[[1]]$x), rownames(loaded$prepared[[2]]$x)))))
      shiny::updateSelectizeInput(session, "classes", choices = classes, selected = character())
      state$notice <- paste("Example data ready:", length(matched$ids),
        "paired samples. TCMU is the reference; SCFA intensity filtering is off. Choose stitching settings and run the assessment.")
      shiny::updateTabsetPanel(session, "tabs", selected = "diagnostics")
      scroll_review()
    }))
    shiny::observeEvent(input$use_own_files, {
      example_data(NULL); example_controls(NULL); clear()
      state$metadata_confirmed <- FALSE; state$confirmed <- c(FALSE, FALSE)
      state$notice <- "Upload and confirm shared metadata to use your own files."
      shiny::updateTabsetPanel(session, "tabs", selected = "review")
    })
    shiny::observe({
      r <- state$ready; if (is.null(r)) return()
      values <- vapply(seq_along(r$metadata$conflicts), function(i) input[[paste0("conflict_", i)]] %||% "", character(1))
      if (!identical(values, r$conflict_values)) {
        clear("ready"); state$notice <- "Sample or metadata choices changed. Confirm them again."
      }
    }, priority = 55)
    output$prepare_control <- shiny::renderUI({
      example <- !is.null(example_data())
      shiny::actionButton(ns("prepare"), "Preprocess paired samples", class = "btn-primary", width = "100%",
        disabled = example,
        title = if (example) "Example data is already preprocessed." else NULL)
    })
    prepare_samples <- function() {
      if (is.null(state$ready)) stop("Apply acquisition decisions and confirm matched samples and metadata before preprocessing.")
      clear("prepared")
      if (input$route == "total" && !isTRUE(input$pre_total_confirm)) stop("Confirm both inputs are before normalization for reference-total stitching.")
      r <- state$ready
      prepared <- lapply(r$reviews, function(z) {
        s <- z$spec$settings
        if (input$route == "total") s$normalization <- "none"
        stitch_preprocess(z, r$ids, s, z$spec$notes$datapath)
      })
      if (input$reference == "B") prepared <- rev(prepared)
      state$prepared <- prepared
      classes <- sort(unique(stitch_feature_class(intersect(rownames(prepared[[1]]$x), rownames(prepared[[2]]$x)))))
      shiny::updateSelectizeInput(session, "classes", choices = classes, selected = character())
    }
    shiny::observeEvent(input$prepare, attempt({
      if (!is.null(example_data())) return()
      prepare_samples()
      state$notice <- "Preprocessing complete. Inspect feature counts, then run stitching assessment."
      shiny::updateTabsetPanel(session, "tabs", selected = "preprocessing")
    }))
    feature_sets <- shiny::reactive({
      shiny::req(state$prepared)
      x <- rownames(state$prepared[[1]]$x); y <- rownames(state$prepared[[2]]$x)
      list(shared = intersect(x, y), only_a = setdiff(x, y), only_b = setdiff(y, x))
    })
    output$feature_cards <- shiny::renderUI({
      shiny::req(state$prepared); s <- feature_sets()
      cards(c("Shared metabolites" = length(s$shared), "Reference only" = length(s$only_a), "Second method only" = length(s$only_b)))
    })
    table <- function(d) DT::datatable(d, rownames = FALSE, escape = TRUE, options = list(pageLength = 10, scrollX = TRUE))
    output$features <- DT::renderDT({
      s <- feature_sets(); v <- s[[input$feature_list %||% "shared"]]
      table(data.frame(Compound = v, Class = stitch_feature_class(v)))
    })
    output$preprocessing_audit <- DT::renderDT({
      shiny::req(state$prepared)
      table(do.call(rbind, lapply(state$prepared, function(z) data.frame(Method = z$method, z$audit))))
    })
    output$class_ui <- shiny::renderUI({
      p <- state$prepared; if (is.null(p) || !setequal(vapply(p, `[[`, character(1), "method"), c("TBL", "GS"))) return(NULL)
      choices <- sort(unique(stitch_feature_class(feature_sets()$shared)))
      shiny::selectizeInput(ns("classes"), "Handle class (optional)", choices, multiple = TRUE,
        options = list(placeholder = "All classes"))
    })
    scope_classes <- shiny::reactive({
      p <- state$prepared; shiny::req(p)
      if (setequal(vapply(p, `[[`, character(1), "method"), c("TBL", "GS"))) input$classes %||% character() else character()
    })
    output$scope <- shiny::renderUI({
      shiny::req(state$prepared)
      s <- feature_sets()$shared; classes <- scope_classes()
      count <- if (length(classes)) sum(stitch_feature_class(s) %in% classes) else length(s)
      shiny::helpText(paste("Assess all", count, "of", length(s), "shared metabolites as handles. Class scope changes handle candidates only."))
    })
    shiny::observeEvent(input$assess, attempt({
      scroll_review()
      if (is.null(state$prepared) && !is.null(example_data())) prepare_samples()
      if (is.null(state$prepared)) stop("Preprocess the reviewed matched samples before stitching assessment.")
      clear("assessment")
      p <- state$prepared
      ans <- shiny::withProgress(message = "Assessing stitching", value = 0, {
        if (input$route == "handle") stitch_assess(p[[1]], p[[2]], scope_classes(), input$transform, input$scaling,
          progress = function(value, handle) shiny::setProgress(value, detail = handle)) else
            stitch_reference_total(p[[1]], p[[2]], input$transform, input$scaling)
      })
      state$assessment <- ans
      if (ans$route == "handle") {
        shiny::updateSelectizeInput(session, "manual_handle", choices = names(ans$candidates), selected = names(ans$candidates)[1L])
        shiny::updateRadioButtons(session, "selection_mode", selected = if (length(ans$optimal) == 1L) "auto" else "manual")
      }
      state$notice <- "Stitching assessment complete. Review diagnostics, choose a result, and commit for export."
      shiny::updateTabsetPanel(session, "tabs", selected = "diagnostics")
    }))
    selected_handle <- shiny::reactive({
      a <- state$assessment; shiny::req(a)
      if (a$route != "handle") return("")
      if ((input$selection_mode %||% "auto") == "auto") {
        shiny::validate(shiny::need(length(a$optimal) == 1L, "No unique optimal handle. Choose a handle manually."))
        return(a$optimal)
      }
      h <- input$manual_handle %||% ""
      shiny::validate(shiny::need(h %in% names(a$candidates), "Choose an assessed handle with a usable PCA result."))
      h
    })
    selected_data <- shiny::reactive({
      a <- state$assessment; shiny::req(a)
      if (a$route == "total") a$data else a$candidates[[selected_handle()]]$data
    })
    selected_pca <- shiny::reactive({
      a <- state$assessment; shiny::req(a)
      if (a$route == "total") a$data$pca else a$candidates[[selected_handle()]]$pca
    })
    output$optimal <- shiny::renderUI({
      a <- state$assessment; shiny::req(a)
      if (a$route == "total") return(shiny::div(class = "notice", "Both methods use the reference-method total-sum factors."))
      label <- if (length(a$optimal) == 1L) paste("Optimal handle:", a$optimal) else if (length(a$optimal))
        paste("Tied optimal handles:", paste(a$optimal, collapse = ", ")) else "No optimal handle: insufficient diagnostic evidence"
      scope <- if (length(a$classes)) paste(a$classes, collapse = ", ") else "All classes"
      shiny::div(class = "stitch-optimal", shiny::h3(label),
        shiny::p(paste(nrow(a$ranking), "handles tested. Scope:", scope)),
        if (identical(input$selection_mode, "manual") && nzchar(input$manual_handle %||% ""))
          shiny::p(shiny::strong("Manual selection: "), input$manual_handle))
    })
    diagnostics <- shiny::reactive({
      shiny::req(state$assessment)
      stitch_diagnostic_plots(state$assessment, if (state$assessment$route == "handle") selected_handle() else "")
    })
    output$agreement <- shiny::renderPlot({ shiny::req(diagnostics()$agreement); diagnostics()$agreement })
    agreement_points <- shiny::reactive({
      shiny::req(state$assessment, state$assessment$route == "handle")
      stitch_agreement_points(state$assessment)
    })
    output$agreement_tooltip <- shiny::renderUI({
      stitch_agreement_hover_ui(agreement_points(), input$agreement_hover)
    })
    output$ranking_plot <- shiny::renderPlot({ shiny::req(diagnostics()$ranking); diagnostics()$ranking })
    output$ranking <- DT::renderDT({
      shiny::req(state$assessment$ranking)
      ranking <- state$assessment$ranking
      ranking <- ranking[, setdiff(names(ranking), c("Evaluation_metabolites", "Imputed_handle_cells")), drop = FALSE]
      DT::formatRound(table(ranking), "Overall_score", digits = 3)
    })
    output$total_factors <- DT::renderDT({ shiny::req(state$assessment$route == "total"); table(state$assessment$data$factors) })
    pca_candidates <- shiny::reactive(stitch_top_pca(state$assessment))
    pca_modules <- lapply(seq_len(3), function(i) {
      rank <- i
      stitch_candidate_pca_server(paste0("pca_rank_", rank), candidate = shiny::reactive({
        candidates <- pca_candidates()
        if (length(candidates) >= rank) candidates[[rank]] else NULL
      }), metadata = shiny::reactive(state$ready$resolved_metadata),
        color = shiny::reactive(input$color %||% ""), shape = shiny::reactive(input$shape %||% ""),
        palette = shiny::reactive(input$palette %||% "Dark 2"))
    })
    output$pca_pairs_panel <- shiny::renderUI(stitch_pca_rank_tabs(ns, pca_candidates(), "pairs"))
    output$pca_3d_panel <- shiny::renderUI(stitch_pca_rank_tabs(ns, pca_candidates(), "3d"))
    output$pca_2d_panel <- shiny::renderUI(stitch_pca_rank_tabs(ns, pca_candidates(), "2d"))
    output$overlap_ui <- shiny::renderUI({
      shiny::req(state$assessment)
      if (input$overlap != "custom") return(NULL)
      p <- state$prepared
      shiny::tagList(lapply(seq_along(state$assessment$shared), function(i)
        shiny::selectInput(ns(paste0("overlap_", i)), state$assessment$shared[i],
          stats::setNames(c("A", "B", "both"), c(paste("Reference:", p[[1]]$method), paste("Second:", p[[2]]$method), "Keep both")), selected = "B")))
    })
    shiny::observe({
      a <- state$assessment; if (is.null(a)) return()
      values <- vapply(seq_along(a$shared), function(i) input[[paste0("overlap_", i)]] %||% "B", character(1))
      old <- state$committed
      if (!is.null(old) && old$overlap == "custom" && !identical(unname(old$overrides), unname(values))) clear("committed")
    }, priority = 65)
    shiny::observeEvent(input$commit, attempt({
      if (is.null(state$assessment) || is.null(state$ready)) stop("Complete review, preprocessing and stitching assessment before committing a result.")
      clear("committed")
      a <- state$assessment; d <- selected_data()
      overrides <- stats::setNames(vapply(seq_along(a$shared), function(i) input[[paste0("overlap_", i)]] %||% "B", character(1)), a$shared)
      final <- stitch_finalize(d, a$shared, input$overlap, overrides)
      final_pca <- tryCatch(stitch_fit_pca(final, a$transform, a$scaling), error = function(e) list(error = conditionMessage(e)))
      plots <- diagnostics()
      final_axes <- if (is.null(final_pca$error)) stitch_pca_axes(final_pca) else character()
      if (is.null(final_pca$error)) plots <- c(plots, stitch_pca_plots(final_pca, state$ready$resolved_metadata,
        input$color %||% "", input$shape %||% "", final_axes, input$palette %||% "Dark 2"))
      # Copy ordinary values only. No reactive closures or uploaded-file paths enter exports.
      r <- list(title = input$title, author = input$author, committed_at = stitch_report_timestamp(),
        route = a$route, reference = state$prepared[[1]]$method, second = state$prepared[[2]]$method,
        handle = selected_handle(), optimal = a$optimal %||% character(), classes = a$classes %||% character(),
        selection_mode = if (a$route == "handle") input$selection_mode else "Not applicable",
        ranking = a$ranking %||% data.frame(), evidence = a$evidence %||% data.frame(),
        transform = a$transform, scaling = a$scaling, overlap = input$overlap, overrides = overrides,
        rationale = input$rationale, color = input$color, shape = input$shape, palette = input$palette %||% "Dark 2", axes = final_axes,
        final = final, final_pca = final_pca, diagnostic_pca = selected_pca(), pca_views = pca_candidates(), plots = plots,
        metadata = state$ready$resolved_metadata, metadata_audit = state$ready$metadata_audit,
        acquisitions = do.call(rbind, lapply(state$ready$reviews, `[[`, "samples")),
        unmatched = data.frame(Dataset = c(rep("A", length(state$ready$only_a)), rep("B", length(state$ready$only_b))),
          MLS = c(state$ready$only_a, state$ready$only_b)),
        provenance = do.call(rbind, lapply(state$ready$reviews, function(z) data.frame(Method = z$method, z$provenance))),
        preprocessing = state$prepared)
      state$committed <- r
      state$notice <- "Final result committed. CSV, Quarto source, HTML and bundle exports use this snapshot."
    }))
    output$committed_status <- shiny::renderUI({
      r <- state$committed
      if (is.null(r)) return(shiny::div(class = "notice warn", "Commit the selected result to enable downloads."))
      shiny::div(class = "notice", paste("Committed", nrow(r$final$x), "features across", ncol(r$final$x), "MLS samples at", r$committed_at),
        if (r$route == "handle") shiny::p("Selected handle: ", r$handle),
        if (!is.null(r$final_pca$error)) shiny::p("Final PCA unavailable: ", r$final_pca$error))
    })
    committed <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(state$committed), "Commit the final result before downloading.")); state$committed
    })
    output$report_setup <- shiny::renderUI({
      setup <- report_requirements()
      shiny::div(class = if (setup$ready) "notice" else "notice warn", setup$message)
    })
    output$csv <- shiny::downloadHandler(filename = function() "stitched_data.csv", content = function(file)
      utils::write.csv(stitch_wide_table(committed()$final), file, row.names = FALSE))
    report_snapshot <- shiny::reactive(stitch_report_snapshot(committed()))
    report_download <- function(code) {
      on.exit(session$sendCustomMessage("metlip-stitching-report-ready", list(id = ns("report_busy"))), add = TRUE)
      force(code)
    }
    html_report <- shiny::reactive({
      r <- committed(); folder <- tempfile("stitch-report-"); dir.create(folder)
      on.exit(unlink(folder, recursive = TRUE), add = TRUE)
      snapshot <- report_snapshot()
      stitch_write_qmd(r, file.path(folder, "report.qmd"), snapshot)
      saveRDS(snapshot, file.path(folder, "report_data.rds"))
      rendered <- render_report(folder, "stitching_report.html")
      readBin(rendered, "raw", n = file.info(rendered)$size)
    })
    output$qmd <- shiny::downloadHandler(filename = function() "stitching_report.qmd", content = function(file)
      report_download(stitch_write_qmd(committed(), file, report_snapshot())))
    output$html <- shiny::downloadHandler(filename = function() "stitching_report.html", content = function(file)
      report_download(writeBin(html_report(), file)))
    output$bundle <- shiny::downloadHandler(filename = function() "stitching_report_bundle.zip", content = function(file) {
      r <- committed(); folder <- tempfile("stitch-bundle-"); dir.create(folder)
      on.exit(unlink(folder, recursive = TRUE), add = TRUE)
      stitch_write_report_bundle(r, folder); write_zip_bundle(file, folder)
    })
    list(review = shiny::reactive(state$review), ready = shiny::reactive(state$ready),
      prepared = shiny::reactive(state$prepared), assessment = shiny::reactive(state$assessment), result = shiny::reactive(state$committed))
  })
}
