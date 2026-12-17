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
  catalog <- data.frame(id = c("Dark 2", "Test"), source = c("Default", "ggsci"),
    group = c("Default", "More ggsci"), label = c("Dark 2", "Test"))
  testthat::local_mocked_bindings(pca_palette_catalog = function() catalog,
    pca_palette_colors = function(id, groups) stats::setNames(
      rep_len(if (id == "Test") "#555555" else "#111111", length(groups)), groups))
  field <- shiny::reactiveVal("Batch")
  metadata <- data.frame(ID = 1:4, Batch = c("2", NA, "1", "2"), Treatment = c("1", "2", "1", "2"))
  spec <- shiny::reactive(metadata_color_spec(metadata, field(), "categorical"))
  shiny::testServer(pca_palette_server, args = list(field = field, spec = spec, no_field = "Choose a field."), {
    edit <- list(field = "Batch", palette = "Dark 2", group = "2", hex = "#aBc123")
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
    session$setInputs(choose = list(field = "Batch", palette = "Dark 2", restore = TRUE))
    expect_identical(colors()[["2"]], "#111111")
    expect_match(as.character(output$groups$html), "#111111", fixed = TRUE)
    session$setInputs(edit = utils::modifyList(edit, list(hex = "#345678")))
    session$setInputs(choose = list(field = "Batch", palette = "Test"))
    expect_identical(colors(), c("1" = "#555555", "2" = "#555555"))
    expect_match(as.character(output$groups$html), "#555555", fixed = TRUE)
  })
})

test_that("the chooser puts five recommended ggsci palettes before fish and the remaining ggsci choices", {
  skip_if_not_installed("ggsci", "5.2.0")
  catalog <- build_pca_palette_catalog("Ostracion_cubicus")
  testthat::local_mocked_bindings(pca_palette_catalog = function() catalog)
  expect_identical(rle(catalog$group)$values, c("Default", "Recommended ggsci", "fishualize", "More ggsci"))
  expect_identical(catalog$id[catalog$group == "Default"], "Dark 2")
  expect_identical(catalog$id[catalog$group == "Recommended ggsci"], paste("ggsci /",
    c("LANCET / lanonc", "JAMA / default", "JCO / default", "NPG / nrc", "D3 / category10")))
  expect_identical(anyDuplicated(catalog$id), 0L)
  scientific <- catalog[catalog$source == "ggsci", ]
  expect_setequal(scientific$id, catalog$id[catalog$group %in% c("Recommended ggsci", "More ggsci")])
  expect_setequal(scientific$family, sub("^pal_", "", grep("^pal_", getNamespaceExports("ggsci"), value = TRUE)))
  iterm <- scientific[scientific$family == "iterm", ]
  for (variant in c("normal", "bright"))
    expect_setequal(iterm$palette[iterm$variant == variant], ggsci::iterm_palettes())
  colors <- function(id) unname(pca_palette_colors(id, letters[1:10]))
  expect_identical(colors("ggsci / NPG / nrc"), toupper(substr(ggsci::pal_npg()(10), 1, 7)))
  for (family in c("igv", "material", "iterm", "gephi"))
    expect_true(all(grepl("^#[0-9A-F]{6}$", colors(catalog$id[match(family, catalog$family)]))))
})

test_that("common-name fish labels preserve provider IDs, variant choices and colors", {
  skip_if_not_installed("fishualize")
  catalog <- pca_palette_catalog()
  fish <- catalog[catalog$source == "fishualize", ]
  expect_setequal(fish$palette, fishualize::fish_palettes())
  expect_true(all(fish$group == "fishualize"))
  expect_identical(tolower(fish$label), sort(tolower(fish$label), method = "radix"))
  expect_identical(fish$id, paste("fishualize /", gsub("_", " ", fish$palette, fixed = TRUE)))
  expect_identical(fish$label[fish$palette == "Ostracion_cubicus"], "Yellow boxfish (Ostracion cubicus)")
  expect_identical(fish$label[fish$palette == "Pareiorhaphis_garbei"], "Pareiorhaphis garbei")
  variant_keys <- c("Sparisoma_tuyupiranga_m", "Sparisoma_tuyupiranga_f")
  variant_labels <- fish$label[match(variant_keys, fish$palette)]
  expect_true(all(startsWith(variant_labels, "Tuiupiranga parrotfish (Sparisoma tuiupiranga)")))
  expect_match(tolower(variant_labels[1L]), "\\bmale\\b")
  expect_match(tolower(variant_labels[2L]), "\\bfemale\\b")
  expect_identical(unname(pca_palette_colors("fishualize / Ostracion cubicus", letters[1:10])),
    toupper(substr(fishualize::fish(10, option = "Ostracion_cubicus"), 1, 7)))
  expect_identical(unname(pca_palette_colors("fishualize / Sparisoma tuyupiranga f", letters[1:7])),
    toupper(substr(fishualize::fish(7, option = "Sparisoma_tuyupiranga_f"), 1, 7)))
})

test_that("an unmapped fish palette remains selectable by its scientific name", {
  catalog <- build_pca_palette_catalog("Example_species")
  fish <- catalog[catalog$source == "fishualize", ]
  expect_identical(fish$palette, "Example_species")
  expect_identical(fish$label, "Example species")
  expect_identical(fish$id, "fishualize / Example species")
})

test_that("the server-backed dropdown groups choices and finds fish by either name", {
  mock <- shiny::MockShinySession$new()
  mock$registerDataObj <- function(name, data, filterFunc) {
    mock$userData$choices <- data
    mock$userData$filter <- filterFunc
    "dataobj/palette"
  }
  args <- list(field = function() "Batch", spec = function() list(values = factor("QC")), no_field = "")
  shiny::testServer(pca_palette_server, args = args, session = mock, {
    session$flushReact()
    choices <- mock$userData$choices
    expect_identical(rle(choices$optgroup)$values, c("Default", "Recommended ggsci", "fishualize", "More ggsci"))
    for (name in c("Yellow boxfish", "Ostracion cubicus")) {
      query <- paste0('field=["label","value"]&value=value&maxop=20&conju=and&query=', utils::URLencode(name))
      response <- mock$userData$filter(choices, list(QUERY_STRING = query))
      matches <- jsonlite::fromJSON(response$content)
      expect_identical(matches$value[matches$optgroup == "fishualize"], "fishualize / Ostracion cubicus")
    }
  })
})
