stitch_visual_pcs <- function(pca) {
  if (is.null(pca) || !is.null(pca$error)) return(character())
  pcs <- colnames(pca$model$x)
  pcs[is.finite(pca$variance[seq_along(pcs)]) & pca$variance[seq_along(pcs)] >= 5]
}

stitch_pca_axes <- function(pca, selected = NULL, dimensions = 2L) {
  pcs <- stitch_visual_pcs(pca)
  if (length(pcs) < dimensions) return(character())
  if (length(selected) == dimensions && !anyDuplicated(selected) && all(selected %in% pcs)) selected else utils::head(pcs, dimensions)
}

stitch_top_pca <- function(assessment) {
  if (is.null(assessment)) return(list())
  if (assessment$route == "total") return(list(list(rank = 1L, handle = "Reference total sum", pca = assessment$data$pca)))
  r <- assessment$ranking
  r <- r[is.finite(r$Overall_score), , drop = FALSE]
  r <- r[order(r$Overall_score, r$Handle), , drop = FALSE]
  usable <- vapply(r$Handle, function(h) {
    p <- assessment$candidates[[h]]$pca
    !is.null(p) && is.null(p$error)
  }, logical(1))
  r <- utils::head(r[usable, , drop = FALSE], 3L)
  lapply(seq_len(nrow(r)), function(i) list(rank = i, handle = r$Handle[i], pca = assessment$candidates[[r$Handle[i]]]$pca))
}

stitch_palette_choices <- function() {
  catalog <- pca_palette_catalog()
  catalog <- catalog[catalog$source %in% c("Default", "fishualize"), ]
  labels <- catalog$label
  labels[catalog$id == "Dark 2"] <- "Dark2 (default)"
  stats::setNames(catalog$id, labels)
}

stitch_palette_colors <- function(palette, groups) {
  if (identical(palette, "Dark 2") && length(groups) > 8L)
    return(stats::setNames(grDevices::hcl.colors(length(groups), "Dark 3"), groups))
  pca_palette_colors(palette, groups)
}

stitch_loading_palette <- function(pca) {
  f <- pca$features[order(pca$features$Dataset), , drop = FALSE]
  f <- f[!duplicated(f$Method), , drop = FALSE]
  colors <- c(A = "dodgerblue", B = "goldenrod")
  stats::setNames(unname(colors[as.character(f$Dataset)]), as.character(f$Method))
}

stitch_score_scale <- function(values, palette, aesthetic = "colour") {
  if (is.numeric(values)) {
    colors <- unname(stitch_palette_colors(palette, as.character(seq_len(8))))
    if (aesthetic == "fill") ggplot2::scale_fill_gradientn(colours = colors, na.value = "#A6A6A6") else
      ggplot2::scale_colour_gradientn(colours = colors, na.value = "#A6A6A6")
  } else {
    colors <- stitch_palette_colors(palette, sort(unique(as.character(values[!is.na(values)]))))
    if (aesthetic == "fill") ggplot2::scale_fill_manual(values = colors, drop = FALSE, na.value = "#A6A6A6") else
      ggplot2::scale_colour_manual(values = colors, drop = FALSE, na.value = "#A6A6A6")
  }
}

stitch_pca_scores <- function(pca, metadata, color = "", shape = "") {
  d <- data.frame(MLS = rownames(pca$model$x), pca$model$x, check.names = FALSE)
  at <- match(d$MLS, metadata$MLS)
  if (!all(c(color, shape)[nzchar(c(color, shape))] %in% names(metadata))) stop("Choose available metadata fields.")
  d$Color <- if (nzchar(color)) metadata[[color]][at] else "All samples"
  if (nzchar(color)) {
    numeric <- suppressWarnings(as.numeric(as.character(d$Color)))
    if (any(!is.na(d$Color)) && all(is.finite(numeric[!is.na(d$Color)]))) d$Color <- numeric
  }
  d$Shape <- if (nzchar(shape)) metadata[[shape]][at] else "All samples"
  if (nzchar(shape) && length(unique(d$Shape[!is.na(d$Shape)])) > 6L) stop("Shape supports at most six metadata categories.")
  d
}

stitch_pca_pairs <- function(pca, metadata, type = c("scores", "loadings"), color = "", palette = "Dark 2") {
  type <- match.arg(type); pcs <- stitch_visual_pcs(pca)
  if (length(pcs) < 2L) stop("Pairs plots need at least two PCs explaining 5% or more each.")
  d <- if (type == "scores") stitch_pca_scores(pca, metadata, color) else data.frame(pca$features, pca$model$rotation, check.names = FALSE)
  mapping <- if (type == "loadings") ggplot2::aes(colour = !!rlang::sym("Method")) else ggplot2::aes(colour = !!rlang::sym("Color"))
  diagonal <- function(data, mapping, ...) {
    if (type == "scores" && is.numeric(d$Color)) {
      mapping$colour <- NULL
      return(ggplot2::ggplot(data, mapping) + ggplot2::geom_histogram(bins = 20,
        fill = unname(stitch_palette_colors(palette, "All samples")), alpha = .5))
    }
    if (!is.null(mapping$colour)) mapping$fill <- mapping$colour
    p <- ggplot2::ggplot(data, mapping) + ggplot2::geom_histogram(bins = 20, alpha = .5, position = "identity")
    if (type == "loadings") p <- p + ggplot2::scale_fill_manual(values = stitch_loading_palette(pca)) else
      p <- p + stitch_score_scale(d$Color, palette, "fill")
    p
  }
  p <- GGally::ggpairs(d, columns = match(pcs, names(d)), mapping = mapping,
    columnLabels = paste0(pcs, " (", round(pca$variance[match(pcs, colnames(pca$model$x))], 1), "%)"),
    upper = list(continuous = GGally::wrap("points", alpha = .6, size = 1.2)),
    lower = list(continuous = GGally::wrap("points", alpha = .7, size = 1.5)),
    diag = list(continuous = diagonal),
    cardinality_threshold = NULL, progress = FALSE, legend = if (type == "loadings" || nzchar(color)) 1 else NULL,
    title = if (type == "scores") "PCA scores pairs" else "PCA loadings pairs") +
    ggplot2::theme_minimal() + ggplot2::theme(legend.position = "bottom")
  if (type == "loadings") p <- p + ggplot2::scale_colour_manual(values = stitch_loading_palette(pca)) else
    p <- p + stitch_score_scale(d$Color, palette)
  p
}

stitch_pca_3d <- function(pca, metadata, axes, type = c("scores", "loadings"), color = "", shape = "", palette = "Dark 2") {
  type <- match.arg(type)
  if (length(axes) != 3L || anyDuplicated(axes) || !all(axes %in% stitch_visual_pcs(pca)))
    stop("Choose three different PCs explaining 5% or more each.")
  label <- function(pc) paste0(pc, " (", round(pca$variance[match(pc, colnames(pca$model$x))], 1), "%)")
  d <- if (type == "scores") stitch_pca_scores(pca, metadata, color, shape) else data.frame(pca$features, pca$model$rotation, check.names = FALSE)
  escape <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
  text <- paste0(escape(if (type == "scores") d$MLS else d$Compound),
    if (type == "loadings") paste0("<br>Method: ", escape(d$Method)) else "",
    "<br>", axes[1], ": ", signif(d[[axes[1]]], 5), "<br>", axes[2], ": ", signif(d[[axes[2]]], 5),
    "<br>", axes[3], ": ", signif(d[[axes[3]]], 5))
  missing <- if (type == "scores") which(is.na(d$Color)) else integer()
  keep <- setdiff(seq_len(nrow(d)), missing)
  args <- list(x = d[[axes[1]]][keep], y = d[[axes[2]]][keep], z = d[[axes[3]]][keep], type = "scatter3d", mode = "markers",
    text = text[keep], hoverinfo = "text", marker = list(size = 4, opacity = .8),
    showlegend = type == "loadings" || nzchar(color) || nzchar(shape))
  if (type == "loadings") {
    args$color <- factor(d$Method, levels = names(stitch_loading_palette(pca)))
    args$colors <- stitch_loading_palette(pca)
  } else {
    if (nzchar(color)) {
      if (is.numeric(d$Color)) {
        args$color <- d$Color[keep]
        args$colors <- unname(stitch_palette_colors(palette, as.character(seq_len(8))))
      } else {
        groups <- sort(unique(as.character(d$Color[!is.na(d$Color)])))
        args$color <- factor(d$Color[keep], levels = groups)
        args$colors <- stitch_palette_colors(palette, groups)
      }
    } else args$marker$color <- unname(stitch_palette_colors(palette, "All samples"))
    if (nzchar(shape)) {
      args$symbol <- factor(d$Shape[keep])
      args$symbols <- c("circle", "square", "diamond", "cross", "x", "circle-open")
    }
  }
  p <- if (length(keep)) do.call(plotly::plot_ly, args) else plotly::plot_ly()
  if (length(missing)) {
    p <- plotly::add_trace(p, x = d[[axes[1]]][missing], y = d[[axes[2]]][missing], z = d[[axes[3]]][missing],
      type = "scatter3d", mode = "markers", text = text[missing], hoverinfo = "text", name = "Missing",
      marker = list(size = 4, opacity = .8, color = "#A6A6A6"), inherit = FALSE, showlegend = TRUE)
  }
  plotly::layout(p, scene = list(xaxis = list(title = label(axes[1])), yaxis = list(title = label(axes[2])),
    zaxis = list(title = label(axes[3]))), legend = list(orientation = "h"), margin = list(l = 0, r = 0, b = 0, t = 30))
}

stitch_candidate_pca_ui <- function(id, kind) {
  ns <- shiny::NS(id)
  if (kind == "pairs") return(shiny::tagList(shiny::uiOutput(ns("pairs_status")), shiny::uiOutput(ns("pairs_plots"))))
  if (kind == "3d") return(shiny::tagList(shiny::uiOutput(ns("three_status")), shiny::uiOutput(ns("three_axes")),
    shiny::fluidRow(shiny::column(6, shiny::h4("Scores"), plotly::plotlyOutput(ns("scores_3d"), height = "550px")),
      shiny::column(6, shiny::h4("Loadings"), plotly::plotlyOutput(ns("loadings_3d"), height = "550px")))))
  shiny::tagList(shiny::uiOutput(ns("two_status")), shiny::uiOutput(ns("two_axes")),
    shiny::fluidRow(shiny::column(6, shiny::h4("Scores"), shiny::plotOutput(ns("scores_2d"))),
      shiny::column(6, shiny::h4("Loadings"), shiny::plotOutput(ns("loadings_2d")))), shiny::plotOutput(ns("scree")))
}

stitch_ion_orbit <- function() {
  shiny::span(class = "stitch-ion-orbit", `aria-hidden` = "true",
    htmltools::tags$svg(class = "stitch-orbit-guide", width = "120", height = "60", viewBox = "0 0 120 60",
      htmltools::tags$path(d = "M60 30 C40 0 5 0 5 30 C5 60 40 60 60 30 C80 0 115 0 115 30 C115 60 80 60 60 30")),
    lapply(seq_len(20), function(i) shiny::span(class = "stitch-ion-trace", style = paste0("--stitch-trace-step:", i))),
    shiny::span(class = "stitch-ion-particle",
      htmltools::tags$svg(class = "stitch-fluid-droplet", width = "18", height = "14", viewBox = "0 0 18 14",
        htmltools::tags$path(class = "stitch-drop-body", d = "M1 7 C5 6 6 1 11 1 C15 1 18 4 17 8 C16 12 11 14 7 12 C4 10 3 8 1 7 Z"),
        htmltools::tags$path(class = "stitch-drop-shine", d = "M9 3 C12 2 15 4 15 6 C13 4 11 4 9 5 Z"))))
}

stitch_pairs_output <- function(id, size, label) {
  shiny::div(class = "stitch-pairs-scroll",
    shiny::div(class = "stitch-pairs-loading", style = paste0("width:", size, "px"),
      shiny::plotOutput(id, width = paste0(size, "px"), height = paste0(size, "px")),
      shiny::div(class = "stitch-ion-loader", role = "status",
        stitch_ion_orbit(),
        shiny::span(paste0("Loading ", label, " pairs…")))))
}

stitch_candidate_pca_server <- function(id, candidate, metadata, color, shape, palette = function() "Dark 2") {
  shiny::moduleServer(id, function(input, output, session) {
    pca <- shiny::reactive({ x <- candidate(); shiny::req(x); x$pca })
    pcs <- shiny::reactive(stitch_visual_pcs(pca()))
    status <- function(n) {
      if (!is.null(pca()$error)) return(shiny::div(class = "notice error", pca()$error))
      kept <- pcs()
      shiny::div(class = if (length(kept) < n) "notice warn" else "notice",
        if (length(kept) < n) paste("Only", length(kept), "PC(s) explain at least 5% each.", n, "are required for this view.") else
          paste("Showing PCs explaining at least 5% each:", paste(kept, collapse = ", ")))
    }
    output$pairs_status <- shiny::renderUI(status(2L))
    output$two_status <- shiny::renderUI(status(2L))
    output$three_status <- shiny::renderUI(status(3L))
    axis_ui <- function(n, prefix) {
      if (length(pcs()) < n) return(NULL)
      labels <- paste0(pcs(), " (", round(pca()$variance[match(pcs(), colnames(pca()$model$x))], 1), "%)")
      shiny::fluidRow(lapply(seq_len(n), function(i) shiny::column(12 / n,
        shiny::selectInput(session$ns(paste0(prefix, i)), paste(c("X", "Y", "Z")[i], "component"),
          stats::setNames(pcs(), labels), selected = pcs()[i]))))
    }
    output$two_axes <- shiny::renderUI(axis_ui(2L, "two_"))
    output$three_axes <- shiny::renderUI(axis_ui(3L, "three_"))
    axes <- function(n, prefix) {
      selected <- vapply(seq_len(n), function(i) input[[paste0(prefix, i)]] %||% pcs()[i], character(1))
      shiny::validate(shiny::need(length(pcs()) >= n, paste(n, "PCs explaining at least 5% each are required.")),
        shiny::need(!anyDuplicated(selected) && all(selected %in% pcs()), "Choose different qualifying PCs for each axis."))
      selected
    }
    output$pairs_plots <- shiny::renderUI({
      if (length(pcs()) < 2L) return(NULL)
      size <- max(650, length(pcs()) * 180)
      shiny::tagList(shiny::h4("Scores pairs"), stitch_pairs_output(session$ns("scores_pairs"), size, "scores"),
        shiny::h4("Loadings pairs"), stitch_pairs_output(session$ns("loadings_pairs"), size, "loadings"))
    })
    output$scores_pairs <- shiny::renderPlot({ shiny::req(length(pcs()) >= 2L); print(stitch_pca_pairs(pca(), metadata(), "scores", color(), palette())) })
    output$loadings_pairs <- shiny::renderPlot({ shiny::req(length(pcs()) >= 2L); print(stitch_pca_pairs(pca(), metadata(), "loadings")) })
    output$scores_3d <- plotly::renderPlotly(stitch_pca_3d(pca(), metadata(), axes(3L, "three_"), "scores", color(), shape(), palette()))
    output$loadings_3d <- plotly::renderPlotly(stitch_pca_3d(pca(), metadata(), axes(3L, "three_"), "loadings"))
    two_plots <- shiny::reactive(stitch_pca_plots(pca(), metadata(), color(), shape(), axes(2L, "two_"), palette()))
    output$scores_2d <- shiny::renderPlot({ two_plots()$scores })
    output$loadings_2d <- shiny::renderPlot({ two_plots()$loadings })
    output$scree <- shiny::renderPlot({ stitch_pca_scree(pca()) })
    list(pcs = pcs, pca = pca)
  })
}

stitch_pca_rank_tabs <- function(ns, candidates, kind) {
  if (!length(candidates)) return(shiny::p("No ranked PCA results are available yet. Run an assessment and review any failed or insufficient-evidence candidates."))
  panels <- lapply(seq_along(candidates), function(i) shiny::tabPanel(
    paste0("Rank ", i, ": ", candidates[[i]]$handle), value = paste0("rank_", i),
    stitch_candidate_pca_ui(ns(paste0("pca_rank_", i)), kind)))
  shiny::tagList(shiny::p(if (length(candidates) == 1L && identical(candidates[[1]]$handle, "Reference total sum"))
    "Reference-total PCA before overlap resolution. Only PCs explaining at least 5% are visualized; the full PCA fit is retained." else
      "Top ranked assessed handles, before overlap resolution. Only PCs explaining at least 5% are visualized; the full PCA fit and ranking are retained."),
    do.call(shiny::tabsetPanel, c(list(id = ns(paste0("pca_", kind, "_ranks"))), panels)))
}
