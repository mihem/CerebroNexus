test_that("a selection offers next steps under its Selection card", {
  source(viewer_test_path("core", "inspector_groups.R"), local = TRUE)
  html <- as.character(inspectorSelectionActions(
    "overview_projection",
    "cell_type",
    "T cells"
  ))
  for (action in c("markers", "expression", "linked", "download")) {
    expect_match(
      html,
      paste0('data-selection-action="', action, '"'),
      fixed = TRUE
    )
  }
  expect_match(html, "Marker genes of T cells", fixed = TRUE)
  expect_match(html, 'data-view="overview_projection"', fixed = TRUE)
  expect_match(html, 'data-group-var="cell_type"', fixed = TRUE)
  expect_match(html, 'data-level="T cells"', fixed = TRUE)

  ## No level, no Marker genes; a page leaves out its own step.
  html <- as.character(inspectorSelectionActions(skip = "linked"))
  expect_no_match(html, 'data-selection-action="markers"', fixed = TRUE)
  expect_no_match(html, 'data-selection-action="linked"', fixed = TRUE)
  expect_no_match(html, "data-view=", fixed = TRUE)

  ## The level is the one most of the selection belongs to.
  shares <- data.frame(
    level = c("T cells", "B cells"),
    pct_selected = c(80, 20)
  )
  expect_identical(inspectorSelectionTopLevel(list(shares = shares)), "T cells")
  expect_null(inspectorSelectionTopLevel(list(shares = NULL)))
})

test_that("every cell inspector's Selection card carries the next steps", {
  read <- function(...) {
    paste(readLines(viewer_test_path(...), warn = FALSE), collapse = "\n")
  }
  for (file in list(
    c("overview", "out_inspector.R"),
    c("spatial", "out_inspector.R"),
    c("trajectory", "inspector.R"),
    c("immune_repertoire", "inspector.R"),
    c("coordinated_views", "inspector.R")
  )) {
    expect_match(
      do.call(read, as.list(file)),
      "actions = inspectorSelectionActions\\(",
      perl = TRUE,
      info = paste(file, collapse = "/")
    )
  }
  ## Linked views does not offer itself.
  expect_match(
    read("coordinated_views", "inspector.R"),
    'inspectorSelectionActions\\([\\s\\S]{0,200}skip = "linked"',
    perl = TRUE
  )
  expect_match(
    read("ui_page.R"),
    'cerebro_js\\("selection-actions.js", defer = TRUE\\)',
    perl = TRUE
  )
})

test_that("the browser runs each next step with the selected cells", {
  js <- paste(
    readLines(viewer_test_path("www", "selection-actions.js"), warn = FALSE),
    collapse = "\n"
  )
  ## Marker genes: the grouping, then the subgroup selector takes the level.
  expect_match(
    js,
    paste0(
      'openTab\\("markerGenes"\\)[\\s\\S]{0,800}marker_genes_selected_table',
      '[\\s\\S]{0,1200}marker_genes_table_select_group_level'
    ),
    perl = TRUE
  )
  ## Gene expression: the selection is applied once that plot has its data.
  expect_match(
    js,
    paste0(
      'openTab\\("geneExpression"\\);[\\s\\S]{0,300}captureState\\(target\\)',
      '[\\s\\S]{0,200}applyState\\(target'
    ),
    perl = TRUE
  )
  expect_match(js, 'linked.selectCells(cells, source)', fixed = TRUE)
  expect_match(js, '"selected_cells_" + cells.length + ".csv"', fixed = TRUE)
  ## Linked views without cell names asks the server for them.
  expect_match(js, "coordviews_selected_names_request", fixed = TRUE)

  cv <- paste(
    readLines(viewer_test_path("www", "cell_views.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(cv, "selectCells: selectLinkedCells,", fixed = TRUE)
  expect_match(
    cv,
    "Shiny.addCustomMessageHandler('cerebro_linked_select_rows', receiveLinkedSelectRows);",
    fixed = TRUE
  )
  server <- paste(
    readLines(viewer_test_path("coordinated_views", "server.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    server,
    paste0(
      'observeEvent\\(input\\[\\["coordviews_select_cells_request"\\]\\]',
      '[\\s\\S]{0,600}"cerebro_linked_select_rows"'
    ),
    perl = TRUE
  )
  expect_match(
    server,
    paste0(
      'observeEvent\\(input\\[\\["coordviews_selected_names_request"\\]\\]',
      '[\\s\\S]{0,600}"cerebro_linked_selected_names"'
    ),
    perl = TRUE
  )
})

test_that("a new selection opens the inspector once, beside the plot", {
  js <- paste(
    readLines(viewer_test_path("www", "inspector.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    js,
    paste0(
      'function selectionChanged\\(count, viewId\\)[\\s\\S]{0,900}',
      'if \\(before \\|\\| closedOnSelection\\[id\\] \\|\\| isOpen\\(panel\\)\\) return;',
      '[\\s\\S]{0,120}\\(max-width: 991px\\)[\\s\\S]{0,200}setOpen\\(panel, true, false\\)'
    ),
    perl = TRUE
  )
  expect_match(js, 'addEventListener("cerebro:specialist-state"', fixed = TRUE)
  ## Only a report from the page on screen counts: a view reports again when
  ## its page is left or Linked views loads.
  expect_match(
    js,
    'document.getElementById\\(viewId \\+ "_cell_view_host"\\);\\s*if \\(!host \\|\\| !pane \\|\\| !pane.contains\\(host\\)\\) return;',
    perl = TRUE
  )
  expect_match(
    js,
    'addEventListener("cerebro:linkedviews-selection"',
    fixed = TRUE
  )
  expect_match(
    js,
    'getAttribute("data-selection-card") !== "false"',
    fixed = TRUE
  )
  ## Gene expression's and HLA & TCR motifs' inspectors read genes and motifs.
  for (file in list(
    c("gene_expression", "UI.R"),
    c("hla_tcr_motifs", "UI.R")
  )) {
    page <- paste(
      readLines(do.call(viewer_test_path, as.list(file)), warn = FALSE),
      collapse = "\n"
    )
    expect_match(
      page,
      "cerebroInspectorLayout\\([\\s\\S]{0,120}selection_card = FALSE",
      perl = TRUE
    )
  }
})

test_that("the View card counts the cells shown in one row", {
  source(viewer_test_path("core", "inspector_cards.R"), local = TRUE)
  source(viewer_test_path("core", "inspector_groups.R"), local = TRUE)
  source(viewer_test_path("overview", "func_inspector.R"), local = TRUE)
  html <- as.character(projectionInspectorViewCard(list(
    n_shown = 1000L,
    n_total = 1000L,
    percentage = 100
  )))
  expect_no_match(html, "% of cells", fixed = TRUE)
  expect_no_match(html, "sampled", fixed = TRUE)
  html <- as.character(projectionInspectorViewCard(list(
    n_shown = 250L,
    n_total = 1000L,
    percentage = 25
  )))
  expect_match(html, "25%</span>\\s+sampled", perl = TRUE)
})
