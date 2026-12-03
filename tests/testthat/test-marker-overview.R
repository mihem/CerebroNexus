marker_overview_table <- function() {
  data.frame(
    cell_type = factor(
      c("B cells", "B cells", "B cells", "T cells"),
      levels = c("B cells", "T cells")
    ),
    gene = c("CD79A", "MS4A1", "x</script>y", "CD3E"),
    p_val = c(1e-240, 1e-239, 1e-10, 1e-280),
    avg_log2FC = c(7.611, 11.388, 0.5, 8.728),
    pct.1 = c(0.996, 0.989, 0.4, 0.98),
    pct.2 = c(0.052, 0.003, 0.2, 0.1),
    p_val_adj = c(1.57e-236, 0, 2e-6, 1.67e-280),
    on_cell_surface = c(TRUE, TRUE, FALSE, TRUE),
    stringsAsFactors = FALSE
  )
}

marker_overview_server <- function(result, show_all = FALSE) {
  function(input, output, session) {
    scope <- environment()
    tabs <- character()
    getMethodsForMarkerGenes <- function() "cerebro_seurat"
    getGroupsWithMarkerGenes <- function(method) "cell_type"
    getMarkerGenes <- function(...) result
    getGroups <- function() "cell_type"
    cerebroResultTableControls <- function(...) shiny::p("Table controls")
    cerebroTableOptionsHelp <- function(...) ""
    updateTabItems <- function(session, inputId, selected) {
      tabs <<- c(tabs, selected)
    }
    viewer_result_page_load("marker_genes", scope)
  }
}

test_that("the marker overview finds its columns and skips tables without them", {
  shiny::testServer(marker_overview_server(marker_overview_table()), {
    columns <- markerOverviewColumns(marker_overview_table())
    expect_identical(columns$gene, "gene")
    expect_identical(columns$logfc, "avg_log2FC")
    expect_identical(columns$padj, "p_val_adj")
    expect_identical(columns$pct1, "pct.1")
    expect_identical(columns$surface, "on_cell_surface")
    ## Another method's names are recognised too.
    edger <- data.frame(gene = "A", logFC = 1, FDR = 0.01)
    expect_identical(markerOverviewColumns(edger)$padj, "FDR")
    ## No overview without an adjusted p-value, or with text in it.
    expect_null(markerOverviewColumns(data.frame(gene = "A", logFC = 1)))
    expect_null(markerOverviewColumns(
      data.frame(gene = "A", logFC = 1, FDR = "0.01")
    ))
    expect_null(markerOverviewUI(data.frame(gene = "A"), FALSE, FALSE, NULL))
  })
})

test_that("a stored p-value of 0 is drawn above the others, not at infinity", {
  shiny::testServer(marker_overview_server(marker_overview_table()), {
    significance <- markerOverviewSignificance(c(1e-10, 0, 1e-2))
    expect_true(all(is.finite(significance)))
    expect_gt(significance[[2]], significance[[1]])
    expect_equal(significance[[3]], 2)
  })
})

test_that("the overview follows the table's subgroup and reports its rows", {
  shiny::testServer(marker_overview_server(marker_overview_table()), {
    session$setInputs(
      marker_genes_selected_method = "cerebro_seurat",
      marker_genes_selected_table = "cell_type",
      marker_genes_table_filter_switch = FALSE,
      marker_genes_table_select_group_level = "B cells"
    )
    html <- output$marker_genes_overview_UI$html
    ## One rail button per subgroup with its marker count; B cells active.
    expect_match(
      html,
      'class="cn-mk-rail-btn is-active"[^>]*data-level="B cells"',
      perl = TRUE
    )
    expect_match(html, 'data-level="T cells"', fixed = TRUE)
    expect_match(
      html,
      'cn-mk-rail-name">B cells</span>[\\s\\S]{0,80}cn-mk-rail-count">3<',
      perl = TRUE
    )
    ## Summary of the B-cell rows only.
    expect_match(html, 'cn-mk-stat-value">3<', fixed = TRUE)
    expect_match(html, "11.388", fixed = TRUE)
    expect_no_match(html, "CD3E", fixed = TRUE)
    ## One volcano point per B-cell marker, keyed by group and gene.
    expect_length(gregexpr('class="cn-mk-pt"', html, fixed = TRUE)[[1]], 3L)
    expect_match(html, 'data-key="B cells\tMS4A1"', fixed = TRUE)
    ## A gene name cannot close the JSON script element.
    expect_no_match(html, "x</script>y", fixed = TRUE)
    expect_match(html, "x<\\/script>y", fixed = TRUE)

    session$setInputs(marker_genes_table_select_group_level = "T cells")
    html <- output$marker_genes_overview_UI$html
    expect_match(html, 'cn-mk-stat-value">1<', fixed = TRUE)
    expect_match(html, "CD3E", fixed = TRUE)

    ## All subgroups at once: no rail, every row in the strip.
    session$setInputs(marker_genes_table_filter_switch = TRUE)
    html <- output$marker_genes_overview_UI$html
    expect_no_match(html, "cn-mk-rail", fixed = TRUE)
    expect_length(gregexpr('class="cn-mk-pt"', html, fixed = TRUE)[[1]], 4L)
  })
})

test_that("the volcano carries its data for the page to lay it out at its size", {
  shiny::testServer(marker_overview_server(marker_overview_table()), {
    columns <- markerOverviewColumns(marker_overview_table())
    rows <- data.frame(
      group = "B cells",
      gene = c("A", "B"),
      logfc = c(1, 4),
      padj = c(1e-10, 1e-100)
    )
    html <- as.character(markerOverviewVolcano(rows, columns))
    expect_match(html, 'data-x-range="0 4"', fixed = TRUE)
    expect_match(html, 'data-y-max="100"', fixed = TRUE)
    expect_match(html, 'data-margin="12 14 40 58"', fixed = TRUE)
    expect_match(
      html,
      'class="cn-mk-pt"[^>]*data-vx="4" data-vy="100"',
      perl = TRUE
    )
    expect_match(html, 'class="cn-mk-axis"[^>]*data-vy="0"', perl = TRUE)
    expect_match(html, 'data-axis="x"', fixed = TRUE)
    expect_match(html, 'data-axis="y"', fixed = TRUE)
  })

  page <- paste(
    readLines(viewer_test_path("marker_genes", "UI.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(page, "function layoutVolcano()", fixed = TRUE)
  expect_match(
    page,
    "setAttribute('viewBox', '0 0 ' + w + ' ' + h)",
    fixed = TRUE
  )
  ## Labels hidden for overlap stay hidden in the PNG.
  expect_match(page, "'visibility', 'display',", fixed = TRUE)
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    "\\.cn-mk-volcano-svg \\{[\\s\\S]{0,60}flex: 1 1 0;",
    perl = TRUE
  )
})

test_that("the gene panel's shortcut opens the Gene expression tab", {
  shiny::testServer(marker_overview_server(marker_overview_table()), {
    ## The observer ignores its first run, as the page has no request yet.
    session$flushReact()
    session$setInputs(marker_genes_open_gene = list(gene = "MS4A1", at = 1))
    expect_identical(scope$tabs, "geneExpression")
    session$setInputs(marker_genes_open_gene = list(gene = "", at = 2))
    expect_identical(scope$tabs, "geneExpression")
  })
})

test_that("a result page without overview or panel keeps its frame", {
  ui <- paste(
    readLines(viewer_test_path("shiny_UI.R"), warn = FALSE),
    collapse = "\n"
  )
  page <- eval(parse(
    text = sub(
      "[\\s\\S]*?(cerebroResultPage <- function[\\s\\S]*?\n})\n[\\s\\S]*",
      "\\1",
      ui,
      perl = TRUE
    )
  ))
  scope <- new.env(parent = asNamespace("shiny"))
  scope$cerebroBox <- function(title, ...) shiny::div(class = "box", ...)
  scope$boxTitle <- function(title) title
  scope$cerebroInfoButton <- function(id, ...) NULL
  scope$cerebroIcon <- function(name) NULL
  environment(page) <- scope
  plain <- as.character(page("Enriched pathways", "c", "r", "i"))
  expect_no_match(plain, "cerebro-result-layout", fixed = TRUE)
  expect_no_match(plain, "cerebro-result-overview", fixed = TRUE)
  with_panel <- as.character(page(
    "Marker genes",
    "c",
    "r",
    "i",
    overview_id = "o",
    aside = shiny::tags$aside(id = "p")
  ))
  expect_match(
    with_panel,
    'cerebro-result-overview" id="o"[\\s\\S]*cerebro-result-layout[\\s\\S]*id="r"[\\s\\S]*id="p"',
    perl = TRUE
  )
})

test_that("the overview says how many markers the table shows", {
  shiny::testServer(marker_overview_server(marker_overview_table()), {
    results <- marker_overview_table()
    html <- as.character(markerOverviewUI(results, TRUE, FALSE, "B cells"))
    expect_match(
      html,
      'class="cn-mk-showing"[\\s\\S]{0,120}Showing[\\s\\S]{0,40}>3<[\\s\\S]{0,60}markers for[\\s\\S]{0,40}B cells',
      perl = TRUE
    )
    all <- as.character(markerOverviewUI(results, TRUE, TRUE, NULL))
    expect_match(
      all,
      'class="cn-mk-showing"[\\s\\S]{0,120}>4<[\\s\\S]{0,60}markers across all subgroups',
      perl = TRUE
    )
    ## Ungrouped results have no subgroups to name.
    plain <- as.character(markerOverviewUI(results, FALSE, FALSE, NULL))
    expect_match(
      plain,
      'class="cn-mk-showing"[\\s\\S]{0,120}>4<[\\s\\S]{0,40}markers\\s*</span>',
      perl = TRUE
    )
    expect_no_match(plain, "across all subgroups", fixed = TRUE)
  })
})

test_that("result pages can carry heading actions", {
  ui <- paste(
    readLines(viewer_test_path("shiny_UI.R"), warn = FALSE),
    collapse = "\n"
  )
  page <- eval(parse(
    text = sub(
      "[\\s\\S]*?(cerebroResultPage <- function[\\s\\S]*?\n})\n[\\s\\S]*",
      "\\1",
      ui,
      perl = TRUE
    )
  ))
  scope <- new.env(parent = asNamespace("shiny"))
  scope$cerebroBox <- function(title, ...) shiny::div(class = "box", ...)
  scope$boxTitle <- function(title) title
  scope$cerebroInfoButton <- function(id, ...) NULL
  scope$cerebroIcon <- function(name) NULL
  environment(page) <- scope
  html <- as.character(page(
    "T",
    "c",
    "r",
    "i",
    actions = shiny::tags$button(id = "act", "Go")
  ))
  expect_match(
    html,
    'cerebro-viz-page-heading[\\s\\S]{0,80}<h1>T</h1>[\\s\\S]{0,120}cerebro-page-actions[\\s\\S]{0,60}id="act"',
    perl = TRUE
  )
  ## One bar: the title, the controls and the actions; the result's box has
  ## no header repeating the title.
  expect_match(
    html,
    'cn-page-bar cn-page-bar-result[\\s\\S]{0,120}<h1>T</h1>[\\s\\S]*cerebro-page-actions[\\s\\S]*cerebro-result-controls cerebro-viz-primary" id="c"',
    perl = TRUE
  )
  no_act <- as.character(page("T", "c", "r", "i"))
  expect_false(grepl("cerebro-page-actions", no_act, fixed = TRUE))
})

test_that("Marker genes offers export and full screen in its heading", {
  ui <- paste(
    readLines(viewer_test_path("marker_genes", "UI.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    ui,
    'actions = tagList\\([\\s\\S]{0,400}"marker_genes_export"[\\s\\S]{0,400}"marker_genes_fullscreen"',
    perl = TRUE
  )
})
