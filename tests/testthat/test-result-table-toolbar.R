test_that("every result table has one row of tools with the same labels", {
  read <- function(...) {
    paste(readLines(viewer_test_path(...), warn = FALSE), collapse = "\n")
  }
  sources <- c(
    read("utility_functions.R"),
    read("extra_material", "content.R"),
    read("gene_expression", "UI_table_of_selected_cells.R"),
    read("coordinated_views", "server.R"),
    read("most_expressed_genes", "table.R")
  )
  ## The short labels everywhere; no colons.
  for (old in c(
    "Automatically format numbers:",
    "Highlight values with colours:",
    "Show results for all subgroups (no pre-filtering):"
  )) {
    expect_false(any(grepl(old, sources, fixed = TRUE)), info = old)
  }
  ## The switches are marked for the toolbar.
  for (src in sources[2:5]) {
    expect_match(src, 'class = "cn-table-switches"', fixed = TRUE)
  }

  ## The table's own buttons and search join the switches' row.
  js <- read("www", "result-page.js")
  expect_match(
    js,
    paste0(
      "function gather\\(event, settings\\)[\\s\\S]{0,800}",
      "row\\.insertBefore\\(buttons, row\\.firstChild\\);",
      "[\\s\\S]{0,80}row\\.appendChild\\(search\\);"
    ),
    perl = TRUE
  )
  expect_match(js, "jQuery(document).on('init.dt', gather)", fixed = TRUE)

  ## Column names read as words; the data keep their names.
  utility <- read("utility_functions.R")
  expect_match(
    utility,
    paste0(
      "colnames = if \\(isTRUE\\(words_for_names\\)\\) \\{\\s*",
      'gsub\\("_", " ", colnames\\(table\\), fixed = TRUE\\)'
    ),
    perl = TRUE
  )
  ## Only stored results' field names; a group's levels stay as they are.
  expect_match(
    utility,
    "page_length_menu = c\\(20, 50, 100\\),\\s*words_for_names = TRUE",
    perl = TRUE
  )
  marker <- read("marker_genes", "UI.R")
  expect_match(marker, "names.indexOf(shown(d.columns.gene))", fixed = TRUE)
  expect_match(marker, "/p[_ ]?val|log|fc/", fixed = TRUE)
})

test_that("Most expressed genes shows four digits and a compact metric row", {
  table <- paste(
    readLines(
      viewer_test_path("most_expressed_genes", "table.R"),
      warn = FALSE
    ),
    collapse = "\n"
  )
  expect_match(
    table,
    'DT::formatSignif\\(table, "Stored score", digits = 4\\)',
    perl = TRUE
  )
  expect_match(table, 'class = "cn-meg-metric"', fixed = TRUE)
  ## Another grouping with the same metrics keeps the controls in place (as
  ## Marker genes' do): only a change of the choices rebuilds them.
  expect_match(
    table,
    paste0(
      "most_expressed_genes_metric_shape <- local\\(\\{[\\s\\S]{0,200}if \\(!identical\\(choices, isolate\\(shape\\(\\)\\)\\)\\)",
      "[\\s\\S]{0,2000}shape <- most_expressed_genes_metric_shape\\(\\)"
    ),
    perl = TRUE
  )
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## A figure's label wraps instead of being cut; its value keeps one line.
  expect_match(
    css,
    "\\.cn-mk-stat-value, \\.cn-result-stat-value \\{\\s*white-space: nowrap;",
    perl = TRUE
  )
  expect_match(
    css,
    "-webkit-line-clamp: 2;\\s*white-space: normal;",
    perl = TRUE
  )
})
