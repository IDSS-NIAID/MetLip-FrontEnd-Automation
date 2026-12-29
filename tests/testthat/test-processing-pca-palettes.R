test_that("Dark 2 extends the original ColorBrewer swatches for longer legends", {
  expect_length(pca_palette_colors("Dark 2", character()), 0L)
  colors <- pca_palette_colors("Dark 2", letters)
  expect_identical(names(colors), letters)
  expect_identical(unname(colors[1:8]), grDevices::palette.colors(8L, "Dark 2"))
  expect_length(unique(colors), 26L)
  expect_true(all(grepl("^#[0-9A-F]{6}$", colors)))
})

test_that("palette edits are scoped to the active field and whole-palette changes clear overrides", {
  # Exercise editor behavior independently of the palette providers.
  catalog <- data.frame(id = c(pca_default_palette, "Test"), source = c("ggsci", "Default"), label = c("NPG (Nature)", "Test"))
  testthat::local_mocked_bindings(pca_palette_catalog = function() catalog,
    pca_palette_colors = function(id, groups) stats::setNames(
      rep_len(if (id == "Test") "#555555" else "#111111", length(groups)), groups))
  field <- shiny::reactiveVal("Batch")
  metadata <- data.frame(ID = 1:4, Batch = c("2", NA, "1", "2"), Treatment = c("1", "2", "1", "2"))
  spec <- shiny::reactive(metadata_color_spec(metadata, field(), "categorical"))
  shiny::testServer(pca_palette_server, args = list(field = field, spec = spec, no_field = "Choose a field."), {
    edit <- list(field = "Batch", palette = pca_default_palette, group = "2", hex = "#aBc123")
    session$setInputs(edit = edit)
    expect_identical(colors(), c("1" = "#111111", "2" = "#ABC123"))
    expect_match(as.character(output$groups$html), "Fixed grey")
    edit$hex <- "#xyz"
    session$setInputs(edit = edit)
    expect_identical(colors()[["2"]], "#ABC123")
    field("Treatment")
    session$setInputs(edit = utils::modifyList(edit, list(hex = "#999999")))
    expect_identical(colors()[["2"]], "#111111")
    field("Batch")
    expect_identical(colors()[["2"]], "#ABC123")
    session$setInputs(choose = list(field = "Batch", palette = pca_default_palette, restore = TRUE))
    expect_identical(colors()[["2"]], "#111111")
    expect_match(as.character(output$groups$html), "#111111", fixed = TRUE)
    session$setInputs(edit = utils::modifyList(edit, list(hex = "#345678")))
    session$setInputs(choose = list(field = "Batch", palette = "Test"))
    expect_identical(colors(), c("1" = "#555555", "2" = "#555555"))
    expect_match(as.character(output$groups$html), "#555555", fixed = TRUE)
  })
})

test_that("the shared palette catalog lists NPG (Nature) first and retains Dark 2", {
  catalog <- build_pca_palette_catalog("Ostracion_cubicus")
  testthat::local_mocked_bindings(pca_palette_catalog = function() catalog)
  expect_identical(unique(catalog$source), c("ggsci", "Default", "fishualize"))
  expect_identical(catalog$id[1], pca_default_palette)
  expect_identical(catalog$label, c("NPG (Nature)", "AAAS (Science)", "NEJM",
    "Lancet", "JAMA", "Dark 2", "Yellow boxfish (Ostracion cubicum)"))
  for (i in which(catalog$source == "ggsci")) {
    factory <- getExportedValue("ggsci", paste0("pal_", catalog$family[i]))
    colors <- unname(pca_palette_colors(catalog$id[i], letters[1:12]))
    expect_identical(colors[1:5], toupper(substr(factory()(5), 1, 7)))
    expect_match(colors, "^#[0-9A-F]{6}$", all = TRUE)
  }
})

test_that("all fishualize species are selectable by their published names", {
  skip_if_not_installed("fishualize")
  catalog <- pca_palette_catalog()
  labels <- catalog$label[catalog$source == "fishualize"]
  expect_identical(labels, sort(labels))
  expect_identical(anyDuplicated(labels), 0L)
  expect_true(all(grepl(" \\([A-Z][a-z]+ [a-z]+\\)$", labels)))
  expect_true("Coho salmon (Oncorhynchus kisutch)" %in% labels)
  expect_setequal(catalog$palette[catalog$source == "fishualize"], fishualize::fish_palettes())
  expect_identical(unname(pca_palette_colors("fishualize / Ostracion cubicus", letters[1:10])),
    toupper(substr(fishualize::fish(10, option = "Ostracion_cubicus"), 1, 7)))
})
