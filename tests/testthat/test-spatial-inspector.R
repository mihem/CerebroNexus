spatial_inspector_functions <- function() {
  env <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "inspector_cards.R"), envir = env)
  sys.source(viewer_test_path("core", "inspector_groups.R"), envir = env)
  sys.source(viewer_test_path("spatial", "func_inspector.R"), envir = env)
  env
}

test_that("spatial inspector cards say what the plot shows", {
  f <- spatial_inspector_functions()
  html <- as.character(f$spatialInspectorSectionCard(list(
    sections = "slice<1>",
    sample = "S1",
    roi = NULL,
    plot_type = "ImageDimPlot",
    n_shown = 1500L,
    n_total = 3000L,
    image = "Shown"
  )))
  expect_match(html, 'data-card="section"', fixed = TRUE)
  expect_match(html, "slice&lt;1&gt;", fixed = TRUE)
  expect_match(html, "1,500", fixed = TRUE)
  expect_match(html, "Sample", fixed = TRUE)
  expect_match(html, "Display mode[\\s\\S]{0,80}Groups", perl = TRUE)
  expect_false(grepl("Region", html, fixed = TRUE))

  grid <- as.character(f$spatialInspectorSectionCard(list(
    sections = c("A", "B", "C")
  )))
  expect_match(grid, "card-title\">\\s*Sections", perl = TRUE)
  expect_match(grid, "A, B, C", fixed = TRUE)

  gene <- as.character(f$spatialInspectorGeneCard("ImageFeaturePlot", "CD3E"))
  expect_match(gene, "gene expression", fixed = TRUE)
  expect_match(gene, "CD3E", fixed = TRUE)
  rgb <- as.character(f$spatialInspectorGeneCard("Co-expression (RGB)"))
  expect_match(rgb, "RGB co-expression", fixed = TRUE)
})

spatial_inspector_server <- function(calls) {
  function(input, output, session) {
    metadata <- data.frame(
      cell_barcode = paste0("c", 1:8),
      cluster = factor(c("a", "a", "b", "b", "b", "c", "c", "c")),
      nUMI = 1:8,
      stringsAsFactors = FALSE
    )
    viewerProjectionFirstFrameMetadata <- function() {
      calls$n <- calls$n + 1L
      metadata
    }
    viewerProjectionSubsetRows <- function(table, rows, columns) {
      table[rows, columns, drop = FALSE]
    }
    viewer_loaded_dataset_context <- function() "ctx"
    viewerDatasetContextEqual <- function(a, b) identical(a, b)
    getGroups <- function() "cluster"
    reactive_group_colors <- function(name) {
      c(a = "#111111", b = "#222222", c = "#333333")
    }
    assignColorsToGroups <- function(table, name) NULL
    spatial_projection_selected_sample <- function() "S1"
    spatial_projection_parameters_plot <- shiny::reactive({
      list(
        projection = "slice1",
        grid_sections = character(),
        plot_type = input[["test_plot_type"]] %||% "ImageDimPlot",
        color_variable = input[["test_color"]] %||% "cluster",
        feature_to_display = "CD3E",
        roi_mode = "all",
        background_image = "none"
      )
    })
    ## Cells 1-6 are in the section; the browser filters cluster "c" away.
    spatial_projection_cells_to_show <- shiny::reactive(1:6)
    spatial_projection_group_filters <- shiny::reactive(
      list(cluster = c("a", "b"))
    )
    spatial_projection_client_filters <- shiny::reactive(TRUE)
    spatial_projection_selected_cells <- shiny::reactive({
      rows <- input[["test_rows"]]
      if (length(rows)) data.frame(row = rows)
    })
    sys.source(
      viewer_test_path("core", "inspector_cards.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("core", "inspector_groups.R"),
      envir = environment()
    )
    for (file in c("func_inspector.R", "obj_inspector.R", "out_inspector.R")) {
      sys.source(viewer_test_path("spatial", file), envir = environment())
    }
  }
}

test_that("a closed spatial inspector reads nothing", {
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(spatial_inspector_server(calls), {
    expect_error(output$spatial_inspector_UI)
    session$setInputs(spatial_inspector_open = FALSE)
    expect_error(output$spatial_inspector_UI)
    expect_identical(calls$n, 0L)
  })
})

test_that("an open spatial inspector counts the cells the plot draws", {
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(spatial_inspector_server(calls), {
    session$setInputs(spatial_inspector_open = TRUE)
    html <- output$spatial_inspector_UI$html
    for (card in c("groups", "selection", "section")) {
      expect_match(html, paste0('data-card="', card, '"'), fixed = TRUE)
    }
    ## Cells 1-5 drawn: a 2, b 3; c filtered away in the browser.
    expect_match(
      html,
      'data-level="b"[\\s\\S]{0,200}background:#222222[\\s\\S]{0,200}>3<',
      perl = TRUE
    )
    expect_false(grepl('data-level="c"', html, fixed = TRUE))
    expect_match(html, "slice1", fixed = TRUE)

    session$setInputs(
      spatial_projection_hidden_groups = list(
        groups = list("a"),
        dataset_context = "ctx"
      ),
      test_rows = c(1L, 3L, 6L)
    )
    html <- output$spatial_inspector_UI$html
    expect_match(html, "hidden in the legend", fixed = TRUE)
    ## Cell 3 drawn and selected; 1 (hidden) and 6 (filtered) not shown.
    expect_match(html, "2 selected cells are not shown", fixed = TRUE)

    session$setInputs(test_plot_type = "ImageFeaturePlot")
    html <- output$spatial_inspector_UI$html
    expect_match(html, "gene expression", fixed = TRUE)
    expect_match(html, "CD3E", fixed = TRUE)
  })
})

test_that("the Spatial plot sits in the inspector layout", {
  page <- viewer_ui_test_pages()$spatial
  query <- htmltools::tagQuery(page)
  expect_equal(query$find("aside#spatial_inspector.cn-insp-panel")$length(), 1L)
  expect_equal(
    query$find(
      ".cn-insp-main > .spatial-viz-surface > #spatial_projection_cell_view_host"
    )$length(),
    1L
  )
  expect_equal(query$find("#spatial_inspector_UI")$length(), 1L)
})
