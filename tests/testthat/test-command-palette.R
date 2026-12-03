test_that("the palette's gene names are sorted, unique and non-empty", {
  scope <- new.env()
  ## Only the helper: the observer needs a Shiny session.
  code <- parse(viewer_test_path("core", "command_palette.R"))
  for (expr in code) {
    if (
      is.call(expr) &&
        identical(expr[[1L]], as.name("<-")) &&
        identical(expr[[2L]], as.name("commandPaletteGeneNames"))
    ) {
      eval(expr, scope)
    }
  }
  expect_identical(
    scope$commandPaletteGeneNames(c("MS4A1", NA, "", "CD3E", "MS4A1")),
    c("CD3E", "MS4A1")
  )
  expect_identical(scope$commandPaletteGeneNames(NULL), character())
})

test_that("Cmd+K or the sidebar button opens the palette on every page", {
  page <- paste(
    readLines(viewer_test_path("ui_page.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    page,
    paste0(
      '"crb_file_selector_UI"[\\s\\S]{0,400}class = "cn-cmdk-trigger"',
      "[\\s\\S]{0,120}`data-command-palette`"
    ),
    perl = TRUE
  )
  expect_match(
    page,
    'cerebro_js\\("command-palette.js", defer = TRUE\\)',
    perl = TRUE
  )
  server <- paste(
    readLines(viewer_test_path("shiny_server.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(server, "viewer/core/command_palette.R", fixed = TRUE)
  palette <- paste(
    readLines(viewer_test_path("core", "command_palette.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    palette,
    paste0(
      'observeEvent\\([\\s\\S]{0,40}input\\[\\["command_palette_genes_request"\\]\\]',
      '[\\s\\S]{0,400}"cerebro_command_palette_genes"'
    ),
    perl = TRUE
  )

  js <- paste(
    readLines(viewer_test_path("www", "command-palette.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    js,
    '(event.metaKey || event.ctrlKey) && !event.altKey && !event.shiftKey',
    fixed = TRUE
  )
  ## Pages are the sidebar's shown items; genes open in Gene expression.
  expect_match(js, '.sidebar-menu > li', fixed = TRUE)
  expect_match(
    js,
    'function showGene\\(gene\\) \\{\\s*openTab\\("geneExpression"\\);[\\s\\S]{0,300}expression_genes_input',
    perl = TRUE
  )
  ## Gene names are asked for once per data set.
  expect_match(
    js,
    'if \\(\\(genes && genesDataset === key\\) \\|\\| genesWaiting\\) return;',
    perl = TRUE
  )
  ## Keyboard: arrows move, Enter opens, Escape closes; a dialog with a list.
  for (key in c('"ArrowDown"', '"Enter"', '"Escape"')) {
    expect_match(js, key, fixed = TRUE)
  }
  expect_match(js, 'role="dialog" aria-modal="true"', fixed = TRUE)
  expect_match(js, 'role="listbox"', fixed = TRUE)

  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(css, "\\.cn-cmdk \\{[^}]*position: fixed;", perl = TRUE)
  expect_match(
    css,
    "\\.cn-cmdk\\[hidden\\] \\{ display: none; \\}",
    perl = TRUE
  )
})
