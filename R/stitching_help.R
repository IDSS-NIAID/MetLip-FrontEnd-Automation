# Native MathML keeps help equations typeset without a remote script or font.
# All markup below is fixed application content, never uploaded/user text.
stitch_equation <- function(key) {
  tag <- function(name, ...) paste0("<", name, ">", paste0(..., collapse = ""), "</", name, ">")
  row <- function(...) tag("mrow", ...)
  variable <- function(x) tag("mi", x)
  number <- function(x) tag("mn", x)
  operator <- function(x) tag("mo", x)
  text <- function(x) tag("mtext", x)
  sub <- function(x, ...) tag("msub", variable(x), row(vapply(list(...),
    function(index) if (grepl("^[0-9]+$", index)) number(index) else variable(index), character(1))))
  space <- '<mspace width="1em"></mspace>'
  power <- function(x, y) tag("msup", x, y)
  fraction <- function(x, y) tag("mfrac", row(x), row(y))
  root <- function(x) tag("msqrt", x)
  parentheses <- function(x) row(operator("("), x, operator(")"))
  absolute <- function(x) row(operator("|"), x, operator("|"))
  norm <- function(x) row(operator("&#x2016;"), variable(x), operator("&#x2016;"))
  sum_over <- function(index, value) row(tag("munder", operator("&#x2211;"), variable(index)), value)
  stitched <- function(method, feature) tag("msubsup", variable(method),
    row(variable(feature), variable("s")), text("stitched"))
  equation <- function(left, right) tag("mtr", tag("mtd", left), tag("mtd", operator("=")), tag("mtd", right))
  minus <- operator("&#x2212;")
  theta <- variable("&#x03B8;")
  mu <- sub("&#x03BC;", "f")
  centered <- row(sub("x", "i", "f"), minus, mu)
  angle <- sub("e", "&#x03B8;")
  radial <- sub("e", "r")
  t_bar <- tag("mover", variable("T"), operator("&#x00AF;"))
  definitions <- switch(key,
    handle = list(label = "Handle alignment", rows = c(
      equation(sub("c", "s"), fraction(sub("A", "h", "s"), sub("B", "h", "s"))),
      equation(stitched("B", "g"), row(sub("c", "s"), sub("B", "g", "s"))),
      equation(stitched("A", "f"), sub("A", "f", "s")))),
    total = list(label = "Reference-total normalization", rows = c(
      equation(sub("T", "s"), sum_over("f", sub("A", "f", "s"))),
      equation(t_bar, row(fraction(number(1), variable("n")), sum_over("s", sub("T", "s")))),
      equation(sub("c", "s"), fraction(t_bar, sub("T", "s"))),
      equation(stitched("A", "f"), row(sub("c", "s"), sub("A", "f", "s"))),
      equation(stitched("B", "g"), row(sub("c", "s"), sub("B", "g", "s"))))),
    distance = list(label = "Euclidean distance", rows = equation(
      row(variable("d"), parentheses(row(variable("i"), operator(","), variable("j")))),
      root(row(tag("munderover", operator("&#x2211;"), row(variable("f"), operator("="), number(1)), variable("p")),
        power(parentheses(row(sub("z", "i", "f"), minus, sub("z", "j", "f"))), number(2)))))),
    scaling = list(label = "PCA coordinate definitions", rows = c(
      equation(row(text("Unit variance:"), space, sub("z", "i", "f")), fraction(centered, sub("s", "f"))),
      equation(row(text("Pareto:"), space, sub("z", "i", "f")), fraction(centered, root(sub("s", "f")))),
      equation(row(text("Center only:"), space, sub("z", "i", "f")), centered),
      equation(row(text("None:"), space, sub("z", "i", "f")), sub("x", "i", "f")))),
    pca = list(label = "Singular value decomposition", rows = c(
      equation(variable("Z"), row(variable("U"), variable("D"), power(variable("V"), operator("&#x22A4;")))),
      equation(text("Scores"), row(variable("Z"), variable("V"), operator("="), variable("U"), variable("D"))),
      equation(sub("Z", "k"), row(sub("U", "k"), sub("D", "k"), power(sub("V", "k"), operator("&#x22A4;")))),
      equation(row(text("Component contribution"), parentheses(variable("k"))), row(number(100), operator("&#x00D7;"),
        fraction(power(sub("D", "k", "k"), number(2)), sum_over("j", power(sub("D", "j", "j"), number(2)))), operator("%"))))),
    agreement = list(label = "Paired-loading agreement", rows = c(
      equation(variable("a"), row(norm("u"), operator("="), root(row(power(sub("u", "1"), number(2)), operator("+"), power(sub("u", "2"), number(2)))))),
      equation(variable("b"), row(norm("v"), operator("="), root(row(power(sub("v", "1"), number(2)), operator("+"), power(sub("v", "2"), number(2)))))),
      equation(row(variable("cos"), parentheses(theta)), fraction(row(sub("u", "1"), sub("v", "1"), operator("+"), sub("u", "2"), sub("v", "2")), row(variable("a"), variable("b")))),
      equation(row(angle, text("  (angle error)")), fraction(row(variable("arccos"), parentheses(row(variable("cos"), parentheses(theta)))), fraction(variable("&#x03C0;"), number(2)))),
      equation(row(radial, text("  (length error)")), absolute(row(variable("ln"), parentheses(fraction(variable("a"), variable("b")))))),
      equation(text("Agreement score"), root(row(power(angle, number(2)), operator("+"), power(radial, number(2))))))),
    ranking = list(label = "Overall handle score", rows = equation(
      row(text("Overall score"), parentheses(variable("h"))),
      row(variable("mean"), parentheses(text("agreement scores")), operator("+"), number("1.5"), operator("&#x00D7;"),
        variable("SD"), parentheses(text("agreement scores"))))),
    stop("Unknown Stitching help equation: ", key))
  # Native MathML is parsed in the browser's math namespace, including tables.
  markup <- paste0('<math xmlns="http://www.w3.org/1998/Math/MathML" display="block">',
    '<mtable columnalign="right center left" columnspacing="0.5em" rowspacing="0.9em">',
    paste0(definitions$rows, collapse = ""), "</mtable></math>")
  shiny::div(class = "stitch-equation",
    shiny::p(class = "stitch-equation-label", definitions$label),
    shiny::div(class = "stitch-equation-scroll", tabindex = "0", role = "region",
      `aria-label` = definitions$label, shiny::HTML(markup)))
}
