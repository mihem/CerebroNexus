## The inspector's pure functions, without its reactives (they need a session).
ir_inspector_functions <- function() {
  env <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "inspector_cards.R"), envir = env)
  sys.source(viewer_test_path("core", "inspector_groups.R"), envir = env)
  source_text <- readLines(
    viewer_test_path("immune_repertoire", "inspector.R"),
    warn = FALSE
  )
  cut <- grep("^## Reactives and output", source_text)[[1L]]
  eval(parse(text = source_text[seq_len(cut - 2L)]), envir = env)
  env
}

## Six repertoire rows: cells 1-5 with a TCR (cell 2 twice, cell 5 without a
## clone), cell 6 with a BCR. Clones 1 and 2 are TCR clones.
ir_inspector_encoded_fixture <- function() {
  list(
    samples = c("s1", "s2"),
    sample = c(1L, 1L, 1L, 2L, 2L, 2L, 2L),
    cell = c(1L, 2L, 2L, 3L, 4L, 5L, 6L),
    receptor = c(1L, 1L, 1L, 1L, 1L, 1L, 2L),
    clones = list(CTgene = list(both = c(1L, 1L, 2L, 1L, 2L, 3L, 4L))),
    blank = c(CTgene = 3L)
  )
}

test_that("repertoire inspector takes a cell's first row of the receptor", {
  f <- ir_inspector_functions()
  encoded <- ir_inspector_encoded_fixture()
  tcr <- f$irInspectorReceptorCells(encoded, "TCR")
  ## Cell 2's first row (clone 1) only; cell 5's clone is the blank one.
  expect_identical(tcr$cell, c(1L, 2L, 3L, 4L))
  expect_identical(tcr$clone, c(1L, 1L, 1L, 2L))
  expect_identical(tcr$size, c(3L, 3L, 3L, 1L))
  ## Sizes 3 and 1 fall in Small (1 < X <= 5) and Single (0 < X <= 1).
  expect_identical(tcr$level, c(2L, 2L, 2L, 1L))

  bcr <- f$irInspectorReceptorCells(encoded, "BCR")
  expect_identical(bcr$cell, 6L)
  expect_identical(nrow(f$irInspectorReceptorCells(list(), "TCR")), 0L)
})

test_that("repertoire inspector counts expansion, clones and the selection", {
  f <- ir_inspector_functions()
  labels <- c("Single", "Small", "Medium")
  colors <- c(Single = "#111111", Small = "#222222", Medium = "#333333")
  expansion <- f$irInspectorExpansion(c(2L, 2L, 2L, 1L), labels, colors)
  expect_identical(expansion$level, labels)
  expect_identical(expansion$n, c(1L, 3L, 0L))
  expect_equal(expansion$pct, c(25, 75, 0))
  expect_identical(expansion$color, unname(colors))

  top <- f$irInspectorTopClones(c(5L, 2L, 5L, 2L, 5L, 9L), top = 2L)
  expect_identical(top$clone, c(5L, 2L))
  expect_identical(top$n, c(3L, 2L))
  expect_equal(top$pct, c(50, 100 / 3))

  cells <- f$irInspectorReceptorCells(ir_inspector_encoded_fixture(), "TCR")
  selection <- f$irInspectorSelectionSummary(
    c(4L, 3L, 9L, NA),
    cells,
    c("Single (0 < X <= 1)", "Small (1 < X <= 5)"),
    colors = c("Single (0 < X <= 1)" = "#111111")
  )
  expect_identical(selection$n, 3L)
  expect_identical(selection$n_receptor, 2L)
  ## In expansion order: Single first, though both hold one selected cell.
  expect_identical(
    selection$shares$level,
    c("Single (0 < X <= 1)", "Small (1 < X <= 5)")
  )
  expect_equal(selection$shares$pct_selected, c(50, 50))
  expect_equal(selection$shares$pct_shown, c(25, 75))
  expect_identical(selection$top$clone, c(1L, 2L))
})

test_that("repertoire inspector cards say what they count", {
  f <- ir_inspector_functions()
  html <- as.character(f$irInspectorRepertoireCard(list(
    receptor = "TCR",
    samples = 3L,
    n_cells = 350L,
    n_total = 1000L,
    clonotypes = 349L,
    expanded = 2L
  )))
  expect_match(html, 'data-card="repertoire"', fixed = TRUE)
  expect_match(html, "Cells with TCR", fixed = TRUE)
  expect_match(html, "35.0%", fixed = TRUE)
  expect_match(html, "0.6%", fixed = TRUE)

  expansion <- f$irInspectorExpansion(
    c(1L, 2L),
    c("A", "B"),
    c(A = "#abcdef", B = "#123456")
  )
  html <- as.character(f$irInspectorExpansionCard(expansion, "TCR"))
  expect_match(html, "background:#abcdef", fixed = TRUE)
  expect_match(html, "cells with\\s+TCR", perl = TRUE)

  top <- f$irInspectorTopClones(c(1L, 1L, 2L))
  top$name <- c("TRAV1<x>", NA)
  html <- as.character(f$irInspectorClonesCard(top, 2L))
  expect_match(html, "TRAV1&lt;x&gt;", fixed = TRUE)
  expect_match(html, "Clone 2", fixed = TRUE)

  expect_match(
    as.character(f$irInspectorSelectionCard(NULL, "TCR")),
    "Clonal projection",
    fixed = TRUE
  )
})

ir_inspector_server <- function(calls) {
  function(input, output, session) {
    encoded <- ir_inspector_encoded_fixture()
    ir_encoded <- function() {
      calls$n <- calls$n + 1L
      encoded
    }
    ir_clonal_umap_packed <- function(receptor, clone_col, error) stop(error)
    ir_param <- function(id, default) default
    ir_receptor_types <- function() c(TCR = "TCR", BCR = "BCR")
    ir_clone_names <- function(encoded, column, chain, ids) {
      c("CLONE_A", "CLONE_B", "BLANK", "CLONE_D")[ids]
    }
    IR_CLONE_BINS <- c(0, 1, 5, 20, 100, Inf)
    IR_CLONE_LABELS <- c("Single", "Small", "Medium", "Large", "Hyper")
    IR_EXPANSION_COLORS <- c(Single = "#aa0000", Small = "#00aa00")
    viewerProjectionFirstFrameMetadata <- function() data.frame(x = 1:10)
    viewer_loaded_dataset_context <- function() "ctx"
    viewerPersistentSelection <- function(selection, context) {
      if (is.list(selection)) data.frame(row = unlist(selection$rows))
    }
    sys.source(
      viewer_test_path("core", "inspector_cards.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("core", "inspector_groups.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("immune_repertoire", "inspector.R"),
      envir = environment()
    )
  }
}

test_that("a closed repertoire inspector reads nothing", {
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(ir_inspector_server(calls), {
    expect_error(output$ir_inspector_UI)
    session$setInputs(ir_inspector_open = FALSE)
    expect_error(output$ir_inspector_UI)
    expect_identical(calls$n, 0L)
  })
})

test_that("an open repertoire inspector follows the Clonal projection", {
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(ir_inspector_server(calls), {
    session$setInputs(ir_inspector_open = TRUE)
    html <- output$ir_inspector_UI$html
    for (card in c("repertoire", "expansion", "clones", "selection")) {
      expect_match(html, paste0('data-card="', card, '"'), fixed = TRUE)
    }
    expect_match(html, "CLONE_A", fixed = TRUE)
    expect_match(html, "background:#00aa00", fixed = TRUE)
    expect_match(html, "lasso or box select", fixed = TRUE)

    session$setInputs(
      ir_clonalUMAP_projection_persistent_selection = list(
        rows = list(1L, 4L, 8L)
      )
    )
    html <- output$ir_inspector_UI$html
    expect_match(
      html,
      ">3<[\\s\\S]{0,40} cells selected[\\s\\S]{0,80}>2<[\\s\\S]{0,20} with TCR",
      perl = TRUE
    )
    expect_match(html, "Largest clonotypes selected", fixed = TRUE)
  })
})

test_that("the repertoire figures sit in the inspector layout", {
  page <- viewer_ui_test_pages()$immune_repertoire
  query <- htmltools::tagQuery(page)
  expect_equal(query$find("aside#ir_inspector.cn-insp-panel")$length(), 1L)
  expect_equal(
    query$find(
      ".cn-insp-main #ir_clonalUMAP_projection_cell_view_host"
    )$length(),
    1L
  )
  expect_equal(query$find(".cn-insp-main #ir_visualizations_UI")$length(), 1L)
  expect_equal(query$find("#ir_inspector_UI")$length(), 1L)
  server <- paste(
    readLines(viewer_test_path("immune_repertoire", "server.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(server, '"inspector.R"', fixed = TRUE)
})

test_that("repertoire figures sit in the card every page draws plots in", {
  viz <- paste(
    readLines(
      viewer_test_path("immune_repertoire", "visualizations.R"),
      warn = FALSE
    ),
    collapse = "\n"
  )
  expect_match(
    viz,
    paste0(
      "ir_tab_panel <- function\\(tab\\) \\{[\\s\\S]{0,300}",
      'class = "cn-figure-card"[\\s\\S]{0,120}class = "cn-figure-title", tab'
    ),
    perl = TRUE
  )
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## The cell view's pane: hairline, 10 px corners, 8 px padding, white.
  expect_match(
    css,
    paste0(
      "\\.cn-figure-card \\{[\\s\\S]{0,60}padding: 8px;[\\s\\S]{0,60}",
      "border: 1px solid var\\(--c-border\\);\\s*border-radius: 10px;",
      "\\s*background: var\\(--c-surface\\);"
    ),
    perl = TRUE
  )
  js <- paste(
    readLines(viewer_test_path("www", "inspector.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(js, 'querySelectorAll(".cn-figure-card"), false', fixed = TRUE)
})

test_that("repertoire dropdowns keep a None choice in the app's style", {
  env <- new.env(parent = globalenv())
  env$selectizeInput <- shiny::selectizeInput
  env$selectInput <- shiny::selectInput
  viewer_server_load(
    viewer_server_statements("immune_repertoire", "settings.R"),
    env,
    names = c("IR_SELECT_EMPTY_INIT", "ir_select_input")
  )
  html <- as.character(env$ir_select_input(
    "g",
    "Group",
    c("None" = "", "sample"),
    selected = ""
  ))
  expect_match(html, '<option value="" selected>None</option>', fixed = TRUE)
  expect_match(html, '"allowEmptyOption":true', fixed = TRUE)
  expect_match(html, "this.addItem('', true)", fixed = TRUE)
  plain <- as.character(env$ir_select_input("c", "Call", c("gene", "aa")))
  expect_no_match(plain, "allowEmptyOption", fixed = TRUE)
  ## Selectize, as on every other page: no native list.
  expect_no_match(plain, "selectize = FALSE", fixed = TRUE)
  settings <- paste(
    readLines(
      viewer_test_path("immune_repertoire", "settings.R"),
      warn = FALSE
    ),
    collapse = "\n"
  )
  expect_no_match(settings, "selectize = FALSE", fixed = TRUE)
})

test_that("a repertoire figure's legend sits above its card", {
  viz <- paste(
    readLines(
      viewer_test_path("immune_repertoire", "visualizations.R"),
      warn = FALSE
    ),
    collapse = "\n"
  )
  ## The slot comes before the card in every sub-tab.
  expect_match(
    viz,
    paste0(
      'class = "cn-figure-legend", `data-figure-legend` = ""[\\s\\S]{0,60}',
      'class = "cn-figure-card"'
    ),
    perl = TRUE
  )
  page <- paste(
    readLines(viewer_test_path("ui_page.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    page,
    'cerebro_js("figure-legend.js", defer = TRUE)',
    fixed = TRUE
  )
  js <- paste(
    readLines(viewer_test_path("www", "figure-legend.js"), warn = FALSE),
    collapse = "\n"
  )
  ## A chart's own legend stays (hidden) and is clicked through; a plotly
  ## figure's is switched off and its traces toggled.
  expect_match(js, '.cc-legend-item[data-series]', fixed = TRUE)
  expect_match(js, "toggle: function () { item.click(); }", fixed = TRUE)
  expect_match(js, "Plotly.relayout(gd, { showlegend: false })", fixed = TRUE)
  expect_match(js, 'visible: item.off ? true : "legendonly"', fixed = TRUE)
  ## More than 30 entries: the first three and "Show more".
  expect_match(js, 'slot._open ? "Show less" : "Show more"', fixed = TRUE)
  expect_match(js, "items.length > LONG_COUNT", fixed = TRUE)
  expect_match(js, "var LONG_COUNT = 30;", fixed = TRUE)
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    ".cn-figure-card .cc-legend { display: none !important; }",
    fixed = TRUE
  )
  expect_match(
    css,
    "\\.cn-figure-card \\.form-group:has\\(select\\) \\{\\s*width: var\\(--cerebro-fit-width, 200px\\);",
    perl = TRUE
  )
})

test_that("converted repertoire plots take the app's plot style", {
  viz <- paste(
    readLines(
      viewer_test_path("immune_repertoire", "visualizations.R"),
      warn = FALSE
    ),
    collapse = "\n"
  )
  ## No frame round the panel and no title in the plot: the card titles it.
  expect_match(
    viz,
    paste0(
      "panel\\.border = ggplot2::element_blank\\(\\),\\s*",
      "plot\\.title = ggplot2::element_blank\\(\\)"
    ),
    perl = TRUE
  )
  expect_match(viz, "fig <- ir_plotly_house_style(fig)", fixed = TRUE)
  skip_if_not_installed("plotly")
  env <- new.env(parent = globalenv())
  sys.source(viewer_test_path("plotting_functions.R"), envir = env)
  viewer_server_load(
    viewer_server_statements("immune_repertoire", "visualizations.R"),
    env,
    names = "ir_plotly_house_style"
  )
  fig <- plotly::plotly_build(env$ir_plotly_house_style(
    plotly::layout(plotly::plot_ly(x = 1, y = 1, type = "bar"), title = "T")
  ))
  expect_identical(fig$x$layout$title$text, "")
  expect_false(fig$x$layout$xaxis$mirror)
  expect_identical(fig$x$layout$xaxis$gridcolor, "#ececec")
})

test_that("repertoire plotly figures offer the charts' SVG and PNG only", {
  skip_if_not_installed("plotly")
  env <- new.env(parent = globalenv())
  sys.source(viewer_test_path("plotting_functions.R"), envir = env)
  viewer_server_load(
    viewer_server_statements("immune_repertoire", "visualizations.R"),
    env,
    names = c(
      "IR_PLOTLY_SVG_BUTTON",
      "ir_plotly_toolbar",
      "ir_plotly_house_style"
    )
  )
  ## Compare's helper sets the shared toolbar first: it is replaced.
  fig <- env$ir_plotly_toolbar(env$ir_plotly_house_style(
    env$cerebro_plotly_toolbar(plotly::plot_ly(x = 1, y = 1, type = "bar"))
  ))
  buttons <- fig$x$config$modeBarButtons[[1L]]
  expect_length(buttons, 2L)
  expect_identical(buttons[[1L]]$name, "Download plot as SVG")
  expect_identical(buttons[[2L]], "toImage")
  expect_identical(fig$x$layout$dragmode, "zoom")
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    '.modebar-btn[data-title="Download plot as SVG"]::after {\n  content: "SVG";',
    fixed = TRUE
  )
  expect_match(
    css,
    ".cn-figure-card .js-plotly-plot:hover .modebar-container",
    fixed = TRUE
  )
})
