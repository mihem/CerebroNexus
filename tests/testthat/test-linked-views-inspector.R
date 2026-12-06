linked_inspector_env <- function() {
  env <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "inspector_cards.R"), envir = env)
  sys.source(viewer_test_path("core", "inspector_groups.R"), envir = env)
  env
}

## The inspector's pure functions, without its reactives (they need a session).
linked_inspector_functions <- function() {
  env <- linked_inspector_env()
  source_text <- readLines(
    viewer_test_path("coordinated_views", "inspector.R"),
    warn = FALSE
  )
  cut <- grep("^## Reactives and output", source_text)[[1L]]
  eval(parse(text = source_text[seq_len(cut - 2L)]), envir = env)
  env
}

test_that("linked inspector reads the panels' colouring from the browser", {
  f <- linked_inspector_functions()
  none <- f$linkedInspectorColorMode(NULL)
  expect_identical(none$kind, "none")
  expect_identical(
    f$linkedInspectorColorMode(list(mode = "cluster"), FALSE)$kind,
    "none"
  )
  expect_identical(f$linkedInspectorColorMode(list(mode = ""))$kind, "none")

  group <- f$linkedInspectorColorMode(list(mode = "cluster"))
  expect_identical(group$kind, "column")
  expect_identical(group$name, "cluster")

  field <- f$linkedInspectorColorMode(list(mode = "__field__nUMI"))
  expect_identical(field$kind, "column")
  expect_identical(field$name, "nUMI")

  gene <- f$linkedInspectorColorMode(list(mode = "__rgb__"))
  expect_identical(gene$kind, "gene")
  expect_identical(gene$label, "RGB co-expression")
})

test_that("linked inspector compares the selection with every cell", {
  f <- linked_inspector_functions()
  values <- c(rep("a", 6), rep("b", 3), "c")
  out <- f$linkedInspectorSelectionSummary(
    c(7, 8, 9, 1, 9, NA, 0, 99),
    values = values,
    colors = c(a = "#111111", b = "#222222")
  )
  expect_identical(out$n, 4L)
  expect_identical(out$n_total, 10L)
  expect_identical(out$shares$level, c("b", "a"))
  expect_equal(out$shares$pct_selected, c(75, 25))
  expect_equal(out$shares$pct_shown, c(30, 60))
  expect_identical(out$shares$color, c("#222222", "#111111"))

  numeric <- f$linkedInspectorSelectionSummary(1:3, values = c(1, 2, 3, 4))
  expect_identical(numeric$n, 3L)
  expect_null(numeric$shares)
})

test_that("linked inspector cards say what they count", {
  f <- linked_inspector_functions()
  mode <- f$linkedInspectorColorMode(list(mode = "cluster"))
  groups <- c(
    list(numeric = FALSE),
    f$projectionInspectorLevelCounts(
      c("a", "b", "b", "<x>"),
      colors = c(b = "#abcdef")
    )
  )
  html <- as.character(f$linkedInspectorGroupsCard(groups, mode))
  expect_match(html, 'data-card="groups"', fixed = TRUE)
  expect_match(
    html,
    'data-level="b"[\\s\\S]{0,200}background:#abcdef[\\s\\S]{0,200}>2<',
    perl = TRUE
  )
  expect_match(
    html,
    "% of all [\\s\\S]{0,10}4[\\s\\S]{0,10} cells",
    perl = TRUE
  )
  expect_match(html, "&lt;x&gt;", fixed = TRUE)
  expect_false(grepl("<x>", html, fixed = TRUE))

  gene <- f$linkedInspectorColorMode(list(mode = "__gene__"))
  html <- as.character(f$linkedInspectorGroupsCard(NULL, gene, genes = "CD3E"))
  expect_match(html, "Mean expression", fixed = TRUE)
  expect_match(html, "CD3E", fixed = TRUE)
  expect_match(html, "grouping variable", fixed = TRUE)

  html <- as.character(f$linkedInspectorGroupsCard(
    NULL,
    f$linkedInspectorColorMode(NULL)
  ))
  expect_match(html, "Waiting for", fixed = TRUE)

  numeric <- list(
    numeric = TRUE,
    summary = f$projectionInspectorNumericSummary(c(1, 2, 10, NA))
  )
  field <- f$linkedInspectorColorMode(list(mode = "__field__nUMI"))
  html <- as.character(f$linkedInspectorGroupsCard(numeric, field))
  expect_match(html, ">10.0<", fixed = TRUE)
  expect_match(html, "(1 without)", fixed = TRUE)

  empty <- as.character(f$linkedInspectorSelectionCard(NULL))
  expect_match(empty, "in any panel", fixed = TRUE)

  selection <- f$linkedInspectorSelectionSummary(
    c(7, 8, 9, 1),
    values = c(rep("a", 6), rep("b", 3), "c")
  )
  html <- as.character(f$linkedInspectorSelectionCard(selection, "cluster"))
  expect_match(html, "40.0%[\\s\\S]{0,80}of all cells", perl = TRUE)
  expect_match(html, "75.0%[\\s\\S]{0,80}30.0%", perl = TRUE)
  expect_match(html, "cn-insp-bar-mark", fixed = TRUE)

  data <- as.character(f$linkedInspectorDataCard(list(
    n_cells = 12345L,
    projections = c("UMAP", "tSNE"),
    spatial = character()
  )))
  expect_match(data, "12,345", fixed = TRUE)
  expect_match(data, "UMAP, tSNE", fixed = TRUE)
  expect_false(grepl("Spatial sections", data, fixed = TRUE))
})

linked_inspector_server <- function(calls) {
  function(input, output, session) {
    metadata <- data.frame(
      cell_barcode = paste0("c", 1:6),
      cluster = factor(c("a", "a", "a", "b", "b", "c")),
      nUMI = c(10, 20, 30, 40, 50, 60),
      stringsAsFactors = FALSE
    )
    viewerProjectionFirstFrameMetadata <- function() {
      calls$n <- calls$n + 1L
      metadata
    }
    viewer_loaded_dataset_context <- function() "ctx"
    viewerDatasetContextEqual <- function(a, b) identical(a, b)
    getGroups <- function() "cluster"
    reactive_group_colors <- function(name) {
      c(a = "#111111", b = "#222222", c = "#333333")
    }
    assignColorsToGroups <- function(table, name) NULL
    availableProjections <- function() c("UMAP", "PCA")
    availableSpatial <- function() character()
    coordviews_selected_rows <- shiny::reactive({
      rows <- input[["test_rows"]]
      if (length(rows)) as.integer(rows)
    })
    sys.source(
      viewer_test_path("core", "inspector_cards.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("core", "inspector_groups.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("coordinated_views", "inspector.R"),
      envir = environment()
    )
  }
}

test_that("a closed linked inspector reads nothing", {
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(linked_inspector_server(calls), {
    expect_error(output$coordviews_inspector_UI)
    session$setInputs(
      coordviews_inspector_open = FALSE,
      coordviews_color_mode = list(mode = "cluster", dataset_context = "ctx")
    )
    expect_error(output$coordviews_inspector_UI)
    expect_identical(calls$n, 0L)
  })
})

test_that("an open linked inspector follows the colouring and selection", {
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(linked_inspector_server(calls), {
    session$setInputs(coordviews_inspector_open = TRUE)
    html <- output$coordviews_inspector_UI$html
    for (card in c("groups", "selection", "data")) {
      expect_match(html, paste0('data-card="', card, '"'), fixed = TRUE)
    }
    expect_match(html, "Waiting for", fixed = TRUE)
    expect_match(html, "UMAP, PCA", fixed = TRUE)

    session$setInputs(
      coordviews_color_mode = list(mode = "cluster", dataset_context = "ctx")
    )
    html <- output$coordviews_inspector_UI$html
    expect_match(
      html,
      'data-level="a"[\\s\\S]{0,200}background:#111111[\\s\\S]{0,200}>3<',
      perl = TRUE
    )
    expect_match(html, "lasso or box select", fixed = TRUE)

    session$setInputs(test_rows = c(4L, 5L, 6L))
    html <- output$coordviews_inspector_UI$html
    expect_match(html, "50.0%[\\s\\S]{0,80}of all cells", perl = TRUE)
    expect_match(
      html,
      'data-card="selection"[\\s\\S]*data-level="b"',
      perl = TRUE
    )

    ## A report for another data set is not used.
    session$setInputs(
      coordviews_color_mode = list(mode = "cluster", dataset_context = "old")
    )
    expect_match(
      output$coordviews_inspector_UI$html,
      "Waiting for",
      fixed = TRUE
    )

    session$setInputs(
      coordviews_color_mode = list(
        mode = "__field__nUMI",
        dataset_context = "ctx"
      )
    )
    html <- output$coordviews_inspector_UI$html
    expect_match(html, ">35.0<", fixed = TRUE)
    expect_match(
      html,
      "3 cells selected|>3<[\\s\\S]{0,20} cells selected",
      perl = TRUE
    )
  })
})

test_that("the Linked views panels sit in the inspector layout", {
  page <- viewer_ui_test_pages()$coordinated_views
  query <- htmltools::tagQuery(page)
  expect_equal(
    query$find("aside#coordviews_inspector.cn-insp-panel")$length(),
    1L
  )
  expect_equal(
    query$find(
      ".linked-views-page > .cn-insp-split > .cn-insp-main > .cerebro-page-loading-region > .cv-panes"
    )$length(),
    1L
  )
  expect_equal(query$find("#coordviews_inspector_UI")$length(), 1L)

  server <- paste(
    readLines(viewer_test_path("coordinated_views", "server.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(server, "coordinated_views/inspector.R", fixed = TRUE)
  js <- paste(
    readLines(viewer_test_path("www", "cell_views.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    js,
    "setInputValue\\('coordviews_color_mode'[\\s\\S]{0,120}dataset_context",
    perl = TRUE
  )
})
