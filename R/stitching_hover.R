stitch_agreement_hover_ui <- function(points, hover) {
  if (is.null(hover) || !nrow(points)) return(NULL)
  pixels <- unlist(hover$coords_css[c("x", "y")], use.names = FALSE)
  if (length(pixels) != 2L || any(!is.finite(pixels))) return(NULL)
  geometry <- unlist(c(hover[c("x", "y")], hover$domain[c("left", "right", "bottom", "top")],
    hover$range[c("left", "right", "bottom", "top")]), use.names = FALSE)
  ratios <- c(hover$img_css_ratio$x %||% 1, hover$img_css_ratio$y %||% 1)
  if (length(geometry) != 10L || any(!is.finite(geometry)) || any(!is.finite(ratios) | ratios <= 0)) return(NULL)
  hit <- shiny::nearPoints(points, hover, xvar = "Plot_x", yvar = "Plot_y",
    threshold = 12, maxpoints = 1)
  if (!nrow(hit)) return(NULL)
  width <- hover$range$right / ratios[1]
  height <- hover$range$bottom / ratios[2]
  if (!is.finite(width) || !is.finite(height)) return(NULL)
  left <- max(8, min(pixels[1] + 14, width - 320))
  top <- max(8, min(pixels[2] + 14, height - 200))
  value <- function(x) format(signif(x, 5), trim = TRUE)
  shiny::div(class = "stitch-agreement-tooltip", role = "tooltip",
    style = sprintf("left:%.1fpx;top:%.1fpx;", left, top),
    shiny::strong(as.character(hit$Compound[1])),
    shiny::div("Candidate handle: ", as.character(hit$Handle[1])),
    shiny::div("Agreement score: ", value(hit$Agreement_score[1])),
    shiny::div("Angle error: ", value(hit$Angle_error[1])),
    shiny::div("Length error: ", value(hit$Distance_error[1])),
    shiny::tags$small("Lower scores indicate closer agreement. Angle error: 0 aligned, 1 perpendicular, 2 opposite. Length error is the absolute log length ratio; agreement combines both errors."))
}
