pca_default_palette <- "ggsci / NPG / nrc"

# The catalog stores names and arguments. Only the selected palette generates colors.
build_pca_palette_catalog <- function(species = as.character(fishualize::fish_palettes())) {
  journals <- data.frame(
    source = "ggsci", family = c("npg", "aaas", "nejm", "lancet", "jama"),
    palette = c("nrc", "default", "default", "lanonc", "default"),
    label = c("NPG (Nature)", "AAAS (Science)", "NEJM", "Lancet", "JAMA"))
  journals$id <- paste("ggsci", toupper(journals$family), journals$palette, sep = " / ")

  # The local lookup keeps fishualize IDs separate from the names shown in the UI.
  names_table <- utils::read.csv(metlip_processing_resource("fish_palette_names.csv"))
  fish <- names_table[match(species, names_table$palette), ]
  # Keep palettes added by newer fishualize versions selectable until named.
  scientific <- gsub("_", " ", species, fixed = TRUE)
  labels <- ifelse(is.na(fish$common), scientific,
    paste0(fish$common, " (", fish$scientific, ")"))
  fish <- data.frame(source = "fishualize", family = "", palette = species,
    label = labels, id = paste("fishualize", scientific, sep = " / "))

  rbind(journals, data.frame(source = "Default", family = "", palette = "Dark 2",
      label = "Dark 2", id = "Dark 2"),
    fish[order(fish$label), ])
}

pca_palette_catalog <- local({
  catalog <- NULL
  function() {
    if (is.null(catalog)) catalog <<- build_pca_palette_catalog()
    catalog
  }
})

# Keep the original swatches first, adding intermediate colors in successive rounds.
pca_extend_colors <- function(colors, n) {
  if (length(colors) == 1L) return(rep(colors, n))
  resolution <- colors
  while (length(colors) < n) {
    resolution <- grDevices::colorRampPalette(resolution)(2L * length(resolution) - 1L)
    colors <- c(colors, resolution[seq.int(2L, length(resolution), by = 2L)])
  }
  colors[seq_len(n)]
}

pca_palette_colors <- function(id, groups) {
  n <- length(groups)
  if (!n) return(stats::setNames(character(), character()))
  if (identical(id, "Dark 2")) {
    # Base R includes the eight original ColorBrewer Dark2 swatches.
    colors <- pca_extend_colors(grDevices::palette.colors(8L, "Dark 2"), n)
  } else {
    catalog <- pca_palette_catalog()
    index <- match(id, catalog$id)
    if (is.na(index)) stop("Unknown PCA palette.")
    entry <- catalog[index, ]
    if (entry$source == "fishualize") {
      colors <- fishualize::fish(n, option = entry$palette)
    } else {
      factory <- getExportedValue("ggsci", paste0("pal_", entry$family))
      palette <- factory(palette = entry$palette)
      capacity <- scales::palette_nlevels(palette)
      colors <- pca_extend_colors(palette(min(capacity, n)), n)
    }
  }
  stats::setNames(toupper(substr(colors, 1L, 7L)), groups)
}

# Names can contain punctuation or delimiters from uploaded metadata.
pca_view_settings <- function(view) {
  for (key in intersect(c("scores_colors", "loadings_colors"), names(view))) {
    colors <- view[[key]]
    view[[key]] <- as.character(jsonlite::toJSON(as.list(colors), auto_unbox = TRUE))
  }
  view
}

pca_palette_ui <- function(id, title) {
  ns <- shiny::NS(id)
  shiny::column(6, shiny::h4(title), shiny::uiOutput(ns("controls")), shiny::uiOutput(ns("groups")))
}

pca_palette_server <- function(id, field, spec, no_field, field_label = identity,
                               default_palette = pca_default_palette) {
  shiny::moduleServer(id, function(input, output, session) {
    palettes <- shiny::reactiveValues()
    overrides <- shiny::reactiveValues()
    restored <- shiny::reactiveVal(0L)
    mapping <- shiny::reactive(tryCatch(spec(), error = identity))
    active <- shiny::reactive({
      current <- mapping()
      nzchar(field()) && !inherits(current, "error") && is.factor(current$values)
    })
    selected <- shiny::reactive({
      if (active()) palettes[[field()]] %||% default_palette
    })
    base_colors <- shiny::reactive({
      if (active()) pca_palette_colors(selected(), levels(mapping()$values))
    })
    colors <- shiny::reactive({
      result <- base_colors()
      if (length(result)) {
        custom <- overrides[[field()]]
        keep <- intersect(names(custom), names(result))
        result[keep] <- custom[keep]
      }
      result
    })

    output$controls <- shiny::renderUI({
      current <- mapping()
      if (inherits(current, "error")) return(shiny::helpText(conditionMessage(current)))
      if (!nzchar(field())) return(shiny::helpText(no_field))
      heading <- shiny::strong(field_label(field()))
      if (!active()) return(shiny::tagList(heading, shiny::helpText(
        "This field uses a continuous gradient. Select categorical coloring to edit individual groups.")))
      catalog <- pca_palette_catalog()
      selected_id <- shiny::isolate(selected())
      groups <- factor(catalog$source, levels = unique(catalog$source))
      choices <- split(stats::setNames(catalog$id, catalog$label), groups)
      names(choices)[names(choices) == "Default"] <- "Base R"
      shiny::div(`data-palette-field` = field(), `data-palette-event` = session$ns("choose"),
        heading, shiny::selectizeInput(session$ns("palette"), "Whole-plot palette", choices,
          selected = selected_id, width = "100%",
          options = list(lockOptgroupOrder = TRUE, maxOptions = nrow(catalog), searchField = c("label", "value"),
            onChange = I("function(value) {
              var editor = this.$input.closest('[data-palette-event]')[0];
              if (editor && value) Shiny.setInputValue(editor.dataset.paletteEvent,
                {field: editor.dataset.paletteField, palette: value}, {priority: 'event'});
            }"))),
        shiny::tags$button(type = "button", class = "btn btn-default pca-palette-restore", "Restore palette colors"))
    })
    shiny::observeEvent(input$choose, {
      event <- input$choose
      if (!active() || !identical(event$field, field()) || length(event$palette) != 1L ||
          !event$palette %in% pca_palette_catalog()$id) return()
      if (identical(event$palette, selected())) {
        if (!isTRUE(event$restore)) return()
        restored(restored() + 1L)
      }
      palettes[[field()]] <- event$palette
      overrides[[field()]] <- NULL
    })
    output$groups <- shiny::renderUI({
      restored()
      if (!active()) return(NULL)
      base <- base_colors()
      # Hex edits update their own swatch in the browser, preserving keyboard focus.
      # Restore, field changes and palette changes repopulate the inputs from server state.
      visible <- shiny::isolate(colors())
      rows <- lapply(names(base), function(group) {
        color <- visible[[group]]
        shiny::tags$label(class = "pca-palette-row",
          shiny::span(class = "pca-palette-name", group),
          shiny::span(class = "pca-palette-swatch", style = paste0("background-color:", color)),
          shiny::tags$input(class = "form-control pca-palette-hex", type = "text",
            spellcheck = "false", autocomplete = "off", value = color, `data-group` = group,
            `aria-label` = paste("Hex color for", group)),
          shiny::span(class = "pca-palette-error", `aria-live` = "polite"))
      })
      shiny::div(class = "pca-palette-groups", `data-field` = field(), `data-palette` = selected(),
        `data-edit-event` = session$ns("edit"), rows,
        if (anyNA(mapping()$values)) shiny::div(class = "pca-palette-row",
          shiny::span(class = "pca-palette-name", "Missing values"),
          shiny::span(class = "pca-palette-swatch", style = "background-color:#A6A6A6"),
          shiny::span("Fixed grey")))
    })
    shiny::observeEvent(input$edit, {
      edit <- input$edit
      if (!active() || !identical(edit$field, field()) || !identical(edit$palette, selected()) ||
          length(edit$group) != 1L || !edit$group %in% names(base_colors()) ||
          length(edit$hex) != 1L || !grepl("^#[0-9A-Fa-f]{6}$", edit$hex)) return()
      custom <- overrides[[field()]]
      custom[edit$group] <- toupper(edit$hex)
      overrides[[field()]] <- custom
    })
    list(colors = colors, selected = selected)
  })
}
