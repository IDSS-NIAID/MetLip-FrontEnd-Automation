injection_order_fixture <- function() {
  samples <- expand.grid(
    Sample = seq_len(3), MS_method = c("TCM", "TBL"),
    Matrix = c("Plasma", "Liver"), Batch = c(1L, 2L),
    KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE
  )
  samples$Project_ID <- "Project01"
  samples$Submitted_Sample_ID <- paste(samples$Matrix, samples$Batch, samples$Sample, sep = "_")
  samples$Acquired_Sample_ID <- paste(samples$Submitted_Sample_ID, samples$MS_method, sep = "_")
  samples$Plate <- 1L
  samples$Position <- samples$Sample
  samples$Notes <- paste("note", samples$Sample)
  metadata <- samples[c("Project_ID", "Acquired_Sample_ID", "Submitted_Sample_ID", "MS_method", "Matrix", "Notes")]
  metadata$Subject <- paste0("Mouse", samples$Sample)
  metadata$Condition <- ifelse(samples$Sample == 1, "Control", "Treated")
  metadata$`Additional measurement` <- samples$Sample / 10
  metadata$IO <- 100L + seq_len(nrow(metadata))
  metadata$Collected <- as.Date("2026-01-01") + samples$Sample
  controls <- data.frame(Batch = c(1L, 2L), Plate = 3L, Position = 53L)
  list(samples = samples, metadata = metadata, controls = controls)
}

test_that("injection order exactly follows each instrument sequence with full metadata", {
  fixture <- injection_order_fixture()
  for (randomize in c(FALSE, TRUE)) {
    directory <- tempfile("injection_order_")
    dir.create(directory)
    export <- file.path(directory, "injection_order.csv")
    paths <- generate_sequence(
      fixture$samples, fixture$controls, fixture$controls, "Project01", 5,
      sciex_names = c(TCM = "Sciex TCM full name", TBL = "Sciex TBL full name"),
      lc_methods = c(TCM = "LC TCM", TBL = "LC TBL"),
      qc_blank_interval = 2, randomize = randomize,
      group_by_cols = "Sample", level_orders = list(Sample = c("3", "1", "2")),
      output_dir = directory, injection_order_file = export,
      sample_metadata = fixture$metadata
    )
    order <- utils::read.csv(export, check.names = FALSE, na.strings = "")
    expect_length(paths, 8L)
    expect_false(export %in% paths)
    expect_setequal(unique(order$Sequence_File), basename(paths))
    for (path in paths) {
      sequence <- utils::read.csv(path, check.names = FALSE)
      rows <- order[order$Sequence_File == basename(path), ]
      expect_identical(rows$IO, seq_len(nrow(sequence)))
      expect_identical(rows$Sample_Name, sequence$`Sample Name`)
      expect_identical(rows$`Data File`, sequence$`Data File`)
      expect_identical(rows$`MS Method`, sequence$`MS Method`)
      expect_identical(rows$`Vial Position`, sequence$`Vial Position`)
      expect_identical(rows$Injection_Type, c(rep("Blank", 4), "QC", "Blank", "Sample", "Sample", "QC", "Blank", "Sample", "QC", "Blank"))
      for (type in c("QC", "Blank")) {
        controls <- rows[rows$Injection_Type == type, ]
        expect_identical(controls$Injection_Counter, seq_len(nrow(controls)))
        expect_identical(controls$Sample_Name, sprintf("%s-%02d-%s", type, controls$Injection_Counter, controls$Matrix))
        expect_true(all(is.na(controls$Acquired_Sample_ID)))
        expect_true(all(is.na(controls$Subject)))
      }
    }
    samples <- order[order$Injection_Type == "Sample", ]
    matched <- match(samples$Acquired_Sample_ID, fixture$metadata$Acquired_Sample_ID)
    expect_equal(nrow(samples), nrow(fixture$samples))
    expect_false(anyNA(matched))
    expect_identical(samples$Subject, fixture$metadata$Subject[matched])
    expect_identical(samples$Notes, fixture$metadata$Notes[matched])
    expect_identical(samples$Condition, fixture$metadata$Condition[matched])
    expect_equal(samples$`Additional measurement`, fixture$metadata$`Additional measurement`[matched])
    expect_identical(samples$Metadata_IO, fixture$metadata$IO[matched])
    expect_identical(samples$Collected, as.character(fixture$metadata$Collected[matched]))
    expect_true(all(is.na(samples$Injection_Counter)))
  }
})

test_that("the optional companion export leaves instrument CSVs and return values unchanged", {
  fixture <- injection_order_fixture()
  without <- tempfile(); with <- tempfile()
  paths <- generate_sequence(fixture$samples, fixture$controls, fixture$controls, "Project01", 5, output_dir = without)
  companion <- file.path(with, "injection_order.csv")
  exported <- generate_sequence(fixture$samples, fixture$controls, fixture$controls, "Project01", 5,
    output_dir = with, injection_order_file = companion)
  expect_identical(basename(paths), basename(exported))
  for (i in seq_along(paths)) expect_identical(readLines(paths[i]), readLines(exported[i]))
  expect_true(file.exists(companion))
})

test_that("ambiguous or unmatched acquisition metadata cannot silently corrupt the export", {
  fixture <- injection_order_fixture()
  run_export <- function(metadata) {
    directory <- tempfile()
    generate_sequence(fixture$samples, fixture$controls, fixture$controls, "Project01", 5,
      output_dir = directory, injection_order_file = file.path(directory, "injection_order.csv"),
      sample_metadata = metadata)
  }
  conflicting <- rbind(fixture$metadata, fixture$metadata[1, ])
  conflicting$Notes[nrow(conflicting)] <- "Different metadata"
  expect_error(run_export(conflicting), "conflicting rows")
  expect_error(run_export(fixture$metadata[-1, ]), "Cannot match all injections")
  mismatched <- fixture$metadata
  mismatched$MS_method[1] <- "Wrong method"
  expect_error(run_export(mismatched), "does not match sequence MS_method")
  expect_no_error(run_export(rbind(fixture$metadata, fixture$metadata[1, ])))
})

test_that("the companion file is included at the root of the downloadable ZIP", {
  skip_if_not_installed("zip")
  fixture <- injection_order_fixture()
  sequence_dir <- tempfile(); download_dir <- tempfile()
  dir.create(download_dir)
  paths <- generate_sequence(fixture$samples, fixture$controls, fixture$controls, "Project01", 5,
    output_dir = sequence_dir, injection_order_file = file.path(sequence_dir, "injection_order.csv"),
    sample_metadata = fixture$metadata)
  dir.create(file.path(download_dir, "sequences"))
  file.copy(paths, file.path(download_dir, "sequences"))
  copy_sequence_injection_order(sequence_dir, download_dir)
  archive <- tempfile(fileext = ".zip")
  zip::zipr(archive, list.files(download_dir, recursive = TRUE), root = download_dir, mode = "mirror")
  contents <- utils::unzip(archive, list = TRUE)$Name
  expect_true("injection_order.csv" %in% contents)
  expect_true(all(file.path("sequences", basename(paths)) %in% contents))
  expect_identical(readLines(file.path(download_dir, "injection_order.csv")),
    readLines(file.path(sequence_dir, "injection_order.csv")))
  expect_error(copy_sequence_injection_order(tempfile(), download_dir), "Generate sequences again")
})
