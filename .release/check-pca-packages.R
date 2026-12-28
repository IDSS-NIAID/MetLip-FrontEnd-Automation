for (pkg in c("GGally", "plotly", "htmlwidgets")) {
  cat(pkg, requireNamespace(pkg, quietly = TRUE),
    if (requireNamespace(pkg, quietly = TRUE)) as.character(packageVersion(pkg)) else "missing", "\n")
}
