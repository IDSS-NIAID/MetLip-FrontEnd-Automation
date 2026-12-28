source <- "C:/Users/lacroixis/OneDrive - National Institutes of Health/03 Pipeline Development/Stitch Testing/Test Data/TAS namasivayams-20250408-ML1 Acquired Samples.xlsx"
target <- "inst/stitching/example_data/shared_metadata.xlsx"
stopifnot(identical(readxl::excel_sheets(target), "Data"))
for (type in list(NULL, "text")) {
  before <- readxl::read_excel(source, sheet = "Data", col_types = type, .name_repair = "minimal")
  after <- readxl::read_excel(target, sheet = "Data", col_types = type, .name_repair = "minimal")
  stopifnot(identical(before, after), nrow(after) == 246L, ncol(after) == 5L)
}
cat("Verified: Data is the only sheet; all 246 rows and 5 columns match the original.\n")
