path <- "C:/Users/lacroixis/OneDrive - National Institutes of Health/03 Pipeline Development/Stitch Testing/Test Data/TAS namasivayams-20250408-ML1 Acquired Samples.xlsx"
for (sheet in readxl::excel_sheets(path)) {
  d <- readxl::read_excel(path, sheet = sheet, col_types = "text", .name_repair = "minimal")
  cat("SHEET:", sheet, "ROWS:", nrow(d), "COLUMNS:", ncol(d), "\n")
  cat("HEADERS:\n"); print(names(d))
  label <- gsub("[^a-z0-9]", "", tolower(names(d)))
  acquired <- which(label %in% c("acquiredsampleid", "acquiredsampleidblankifnew"))
  submitted <- which(label %in% c("submittedsampleid", "submittedsampleids", "mlssampleid"))
  valid <- function(x) !is.na(x) & nzchar(trimws(x))
  if (length(acquired) == 1L && length(submitted) == 1L) {
    a <- trimws(d[[acquired]]); s <- trimws(d[[submitted]])
    cat("NONEMPTY_ACQUIRED:", sum(valid(a)), "UNIQUE_ACQUIRED:", length(unique(a[valid(a)])), "\n")
    cat("NONEMPTY_SUBMITTED:", sum(valid(s)), "UNIQUE_SUBMITTED:", length(unique(s[valid(s)])), "\n")
    cat("ACQUISITIONS_PER_SUBMITTED_DISTRIBUTION:\n"); print(table(table(s[valid(s) & valid(a)])))
    mappings <- split(s[valid(a) & valid(s)], a[valid(a) & valid(s)])
    cat("CONFLICTING_ACQUIRED_ID_MAPPINGS:", sum(vapply(mappings, function(z) length(unique(z)) > 1L, logical(1))), "\n")
  }
  method <- which(label %in% c("msmethod", "method"))
  if (length(method) == 1L) {cat("METHOD_COUNTS:\n"); print(table(d[[method]], useNA = "ifany"))}
}
