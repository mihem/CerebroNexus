## Overview above the Most expressed genes and Enriched pathways tables, and
## the full-screen button of their headings.

result_overview_env <- function() {
  scope <- new.env(parent = asNamespace("shiny"))
  viewer_control_helpers_load(scope)
  scope
}

result_overview_html <- function(x) {
  as.character(htmltools::renderTags(x)$html)
}

expression_table <- function() {
  data.frame(
    cluster = factor(c("a", "a", "b"), levels = c("a", "b")),
    gene = c("CD74", "MALAT1", "CD3E"),
    "Stored score" = c(0.0252, 0.0199, 0.031),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

enrichr_table <- function() {
  data.frame(
    cell_type = factor(c("B", "B", "T"), levels = c("B", "T")),
    db = factor(c("GO_BP", "KEGG", "GO_BP")),
    Term = c("immune response", "antigen processing", "T cell activation"),
    Overlap = c("3/10", "2/8", "4/12"),
    P.value = c(1e-6, 1e-4, 1e-8),
    Adjusted.P.value = c(2e-5, 0.07, 3e-7),
    Old.P.value = c(0L, 0L, 0L),
    Old.Adjusted.P.value = c(0L, 0L, 0L),
    Odds.Ratio = c(12.1, 8.4, 20.2),
    Combined.Score = c(150.2, 77.1, 310.5),
    Genes = c("A;B;C", "D;E", "F;G;H;I"),
    stringsAsFactors = FALSE
  )
}

gsva_table <- function() {
  data.frame(
    sample = factor(c("s1", "s1")),
    name = c("HALLMARK_A", "HALLMARK_B"),
    description = c("A", "B"),
    length = c(10L, 20L),
    genes = c("x", "y"),
    enrichment_score = c(0.4, 0.7),
    p_value = c(0.01, 0.002),
    q_value = c(0.03, 0.2),
    stringsAsFactors = FALSE
  )
}

test_that("overview columns are found by their stored names", {
  env <- result_overview_env()
  columns <- env$cerebroExpressionColumns(expression_table(), TRUE)
  expect_identical(columns$gene, "gene")
  expect_identical(columns$value, "Stored score")
  ## Ungrouped, a numeric first column is a value column like any other.
  plain <- data.frame(gene = "X", mean_expr = 1.5)
  expect_identical(
    env$cerebroExpressionColumns(plain, FALSE)$value,
    "mean_expr"
  )
  expect_null(env$cerebroExpressionColumns(data.frame(gene = "X"), FALSE)$value)

  enrichr <- env$cerebroPathwayColumns(enrichr_table())
  expect_identical(enrichr$term, "Term")
  expect_identical(enrichr$padj, "Adjusted.P.value")
  expect_identical(enrichr$score, "Combined.Score")
  expect_identical(enrichr$database, "db")

  gsva <- env$cerebroPathwayColumns(gsva_table())
  expect_identical(gsva$term, "name")
  expect_identical(gsva$padj, "q_value")
  expect_identical(gsva$score, "enrichment_score")
  expect_null(gsva$database)

  bare <- env$cerebroPathwayColumns(data.frame(Term = "x", P.value = 0.1))
  expect_null(bare$padj)
  expect_null(bare$score)
})

test_that("expression figures come from the shown rows only", {
  env <- result_overview_env()
  shown <- expression_table()[1:2, ]
  html <- result_overview_html(env$cerebroResultStats(
    env$cerebroExpressionStats(shown, TRUE, FALSE)
  ))
  expect_match(html, 'class="cn-result-stats"', fixed = TRUE)
  expect_match(
    html,
    'cn-result-stat-label">Genes</span>[\\s\\S]{0,60}cn-result-stat-value">2<',
    perl = TRUE
  )
  expect_match(
    html,
    'Top Stored score</span>[\\s\\S]{0,60}>0.0252</span>[\\s\\S]{0,60}>CD74<',
    perl = TRUE
  )
  expect_no_match(html, "Subgroups", fixed = TRUE)
  ## All subgroups of a grouped table: their number too.
  all <- result_overview_html(env$cerebroResultStats(
    env$cerebroExpressionStats(expression_table(), TRUE, TRUE)
  ))
  expect_match(all, 'Subgroups</span>[\\s\\S]{0,60}>2<', perl = TRUE)
  expect_match(all, ">CD3E<", fixed = TRUE)
  ## Without a value column only the row count is left.
  genes_only <- result_overview_html(env$cerebroResultStats(
    env$cerebroExpressionStats(data.frame(gene = "X"), FALSE, FALSE)
  ))
  expect_no_match(genes_only, "Top", fixed = TRUE)
  expect_match(genes_only, ">Genes<", fixed = TRUE)
})

test_that("pathway figures use the columns the table has", {
  env <- result_overview_env()
  html <- result_overview_html(env$cerebroResultStats(
    env$cerebroPathwayStats(enrichr_table())
  ))
  expect_match(html, 'Terms</span>[\\s\\S]{0,60}>3<', perl = TRUE)
  expect_match(
    html,
    'Adjusted.P.value &lt; 0.05</span>[\\s\\S]{0,60}>2<',
    perl = TRUE
  )
  expect_match(
    html,
    'Min Adjusted.P.value</span>[\\s\\S]{0,60}>3.00e-07</span>[\\s\\S]{0,60}>T cell activation<',
    perl = TRUE
  )
  expect_match(html, 'Databases</span>[\\s\\S]{0,60}>2<', perl = TRUE)

  ## Without an adjusted p-value: the largest score leads, no count of
  ## significant terms.
  scored <- enrichr_table()
  scored$Adjusted.P.value <- NULL
  scored$db <- NULL
  html <- result_overview_html(env$cerebroResultStats(
    env$cerebroPathwayStats(scored)
  ))
  expect_no_match(html, "&lt; 0.05", fixed = TRUE)
  expect_no_match(html, "Databases", fixed = TRUE)
  expect_match(
    html,
    'Max Combined.Score</span>[\\s\\S]{0,60}>310</span>[\\s\\S]{0,60}>T cell activation<',
    perl = TRUE
  )

  ## GSVA: q_value is its adjusted measure.
  gsva <- result_overview_html(env$cerebroResultStats(
    env$cerebroPathwayStats(gsva_table())
  ))
  expect_match(gsva, 'q_value &lt; 0.05</span>[\\s\\S]{0,60}>1<', perl = TRUE)
  expect_match(gsva, ">HALLMARK_A<", fixed = TRUE)
})

test_that("the showing chip has three wordings", {
  env <- result_overview_env()
  one <- result_overview_html(env$cerebroResultShowing(12, TRUE, "B", "terms"))
  expect_match(one, 'class="cn-result-showing-chip"', fixed = TRUE)
  expect_match(
    one,
    "Showing\\s*<strong>12</strong>\\s*terms for\\s*<strong>B</strong>",
    perl = TRUE
  )
  all <- result_overview_html(env$cerebroResultShowing(
    1200,
    TRUE,
    NULL,
    "genes"
  ))
  expect_match(
    all,
    "<strong>1,200</strong>\\s*genes across all subgroups",
    perl = TRUE
  )
  plain <- result_overview_html(env$cerebroResultShowing(
    3,
    FALSE,
    NULL,
    "genes"
  ))
  expect_match(plain, "<strong>3</strong>\\s*genes\\s*</span>", perl = TRUE)
})

test_that("the rail counts rows per subgroup and marks the current one", {
  env <- result_overview_env()
  html <- result_overview_html(env$cerebroResultRail(
    enrichr_table(),
    "T",
    select_id = "enriched_pathways_table_select_group_level"
  ))
  expect_match(
    html,
    'class="cn-result-rail"[^>]*data-select="enriched_pathways_table_select_group_level"',
    perl = TRUE
  )
  expect_match(
    html,
    'class="cn-result-rail-btn is-active"[^>]*data-level="T"[^>]*aria-pressed="true"',
    perl = TRUE
  )
  expect_match(
    html,
    'data-level="B"[^>]*aria-pressed="false"[\\s\\S]{0,120}cn-result-rail-count">2<',
    perl = TRUE
  )
})

test_that("the overview shows the rail only while filtered, and nothing when empty", {
  env <- result_overview_env()
  stats <- function(shown) env$cerebroPathwayStats(shown)
  filtered <- result_overview_html(env$cerebroResultOverview(
    enrichr_table(),
    TRUE,
    FALSE,
    "B",
    stats,
    "terms",
    "x"
  ))
  expect_match(filtered, "cn-result-rail", fixed = TRUE)
  expect_match(filtered, 'Terms</span>[\\s\\S]{0,60}>2<', perl = TRUE)
  expect_match(filtered, "terms for\\s*<strong>B</strong>", perl = TRUE)
  expect_no_match(filtered, "T cell activation", fixed = TRUE)

  all <- result_overview_html(env$cerebroResultOverview(
    enrichr_table(),
    TRUE,
    TRUE,
    NULL,
    stats,
    "terms",
    "x"
  ))
  expect_no_match(all, "cn-result-rail", fixed = TRUE)
  expect_match(all, "terms across all subgroups", fixed = TRUE)

  expect_null(env$cerebroResultOverview(
    enrichr_table()[0, ],
    TRUE,
    FALSE,
    "B",
    stats,
    "terms",
    "x"
  ))
  expect_null(env$cerebroResultOverview(
    NULL,
    FALSE,
    FALSE,
    NULL,
    stats,
    "terms",
    "x"
  ))
  expect_null(env$cerebroResultOverview(
    enrichr_table(),
    TRUE,
    FALSE,
    "missing",
    stats,
    "terms",
    "x"
  ))
  expect_null(env$cerebroResultStats(list(NULL, NULL)))
})

test_that("the full-screen button names its page and starts unpressed", {
  scope <- viewer_ui_test_env()
  html <- as.character(scope$cerebroFullscreenButton(
    "shiny-tab-enrichedPathways"
  ))
  expect_match(
    html,
    'data-cerebro-fullscreen="shiny-tab-enrichedPathways"',
    fixed = TRUE
  )
  expect_match(html, 'aria-pressed="false"', fixed = TRUE)
  expect_match(html, 'aria-label="Full screen"', fixed = TRUE)
  expect_match(html, 'type="button"', fixed = TRUE)
  expect_match(html, "fa-expand", fixed = TRUE)
})

test_that("both pages put an overview and a full-screen button in their frame", {
  for (page in c("most_expressed_genes", "enriched_pathways")) {
    ui <- paste(
      readLines(viewer_test_path(page, "UI.R"), warn = FALSE),
      collapse = "\n"
    )
    expect_match(
      ui,
      paste0(
        'overview_id = "',
        page,
        '_overview_UI"[\\s\\S]{0,200}cerebroFullscreenButton\\('
      ),
      perl = TRUE,
      info = page
    )
  }
  js <- paste(
    readLines(viewer_test_path("www", "result-page.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(js, "show.bs.modal", fixed = TRUE)
  expect_match(js, "fullscreenEnabled", fixed = TRUE)
  ui_page <- paste(
    readLines(viewer_test_path("ui_page.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(ui_page, 'cerebro_js\\("result-page.js"', perl = TRUE)
})

test_that("Enriched pathways renders the overview of the table's rows", {
  shiny::testServer(
    function(input, output, session) {
      scope <- environment()
      getMethodsForEnrichedPathways <- function() "Enrichr"
      getGroupsWithEnrichedPathways <- function(method) "cell_type"
      getEnrichedPathways <- function(...) enrichr_table()
      getGroups <- function() "cell_type"
      cerebroResultTableControls <- function(...) shiny::p("Table controls")
      cerebroTableOptionsHelp <- function(...) ""
      viewer_result_page_load("enriched_pathways", scope)
    },
    {
      session$setInputs(
        enriched_pathways_selected_method = "Enrichr",
        enriched_pathways_selected_table = "cell_type",
        enriched_pathways_table_filter_switch = FALSE,
        enriched_pathways_table_select_group_level = "T"
      )
      html <- output$enriched_pathways_overview_UI$html
      expect_match(html, 'data-level="T"[^>]*aria-pressed="true"', perl = TRUE)
      expect_match(html, "terms for\\s*<strong>T</strong>", perl = TRUE)
      expect_match(html, ">T cell activation<", fixed = TRUE)
      expect_no_match(html, "immune response", fixed = TRUE)
      session$setInputs(enriched_pathways_table_filter_switch = TRUE)
      html <- output$enriched_pathways_overview_UI$html
      expect_no_match(html, "cn-result-rail", fixed = TRUE)
      expect_match(
        html,
        "3</strong>\\s*terms across all subgroups",
        perl = TRUE
      )
    }
  )
})

test_that("Most expressed genes renders the overview under the table's names", {
  utilities <- viewer_test_path("utility_functions.R")
  shiny::testServer(
    function(input, output, session) {
      scope <- environment()
      getGroupsWithMostExpressedGenes <- function() "cluster"
      getGroupsWithMeanExpression <- function() character()
      viewerGetMostExpressedGenes <- function(group) {
        data.frame(
          cluster = factor(c("a", "a", "b"), levels = c("a", "b")),
          gene = c("CD74", "MALAT1", "CD3E"),
          pct = c(0.0252, 0.0199, 0.031)
        )
      }
      cerebroRegisterInfo <- function(...) invisible(NULL)
      for (name in c("cerebroFilterResultRows", "cerebroResultSubgroupUI")) {
        eval(viewer_r_assignment(utilities, name), scope)
      }
      viewer_control_helpers_load(scope)
      sys.source(
        viewer_test_path("most_expressed_genes", "select_group.R"),
        scope
      )
      sys.source(viewer_test_path("most_expressed_genes", "table.R"), scope)
    },
    {
      session$setInputs(
        most_expressed_genes_selected_group = "cluster",
        most_expressed_genes_metric_type = "pct",
        most_expressed_genes_table_filter_switch = FALSE,
        most_expressed_genes_table_select_group_level = "a"
      )
      html <- output$most_expressed_genes_overview_UI$html
      expect_match(
        html,
        'data-select="most_expressed_genes_table_select_group_level"',
        fixed = TRUE
      )
      expect_match(
        html,
        'Top Stored score</span>[\\s\\S]{0,60}>0.0252</span>[\\s\\S]{0,60}>CD74<',
        perl = TRUE
      )
      expect_match(html, "genes for\\s*<strong>a</strong>", perl = TRUE)
      session$setInputs(most_expressed_genes_table_filter_switch = TRUE)
      html <- output$most_expressed_genes_overview_UI$html
      expect_match(html, 'Subgroups</span>[\\s\\S]{0,60}>2<', perl = TRUE)
      expect_match(html, ">CD3E<", fixed = TRUE)
    }
  )
})

test_that("review fixes: metric column, distinct genes, NA subgroup, rows", {
  env <- result_overview_env()
  stats_html <- function(df, grouped = TRUE, show_all = TRUE) {
    result_overview_html(env$cerebroResultStats(
      env$cerebroExpressionStats(df, grouped, show_all)
    ))
  }
  ## The metric's own column wins over an earlier numeric column.
  scored <- data.frame(
    cluster = c("a", "b"),
    gene = c("X", "Y"),
    avg_logFC = c(9, 1),
    "Stored score" = c(0.1, 0.5),
    check.names = FALSE
  )
  expect_match(
    stats_html(scored, grouped = FALSE),
    "Top Stored score</span>[\\s\\S]{0,60}>0.5</span>[\\s\\S]{0,60}>Y<",
    perl = TRUE
  )
  ## A gene in several subgroups counts once.
  repeated <- data.frame(
    cluster = factor(c("a", "b", "a", "b")),
    gene = c("CD74", "CD74", "MALAT1", "MALAT1"),
    "Stored score" = c(0.3, 0.2, 0.1, 0.4),
    check.names = FALSE
  )
  expect_match(
    stats_html(repeated),
    'stat-label">Genes</span>[\\s\\S]{0,60}stat-value">2<',
    perl = TRUE
  )
  ## A character subgroup column with NA still draws a rail.
  with_na <- data.frame(
    cluster = c("a", NA, "b"),
    gene = c("A", "B", "C"),
    "Stored score" = c(1, 2, 3),
    check.names = FALSE
  )
  rail <- result_overview_html(env$cerebroResultRail(with_na, "a"))
  expect_match(rail, 'data-level="a"', fixed = TRUE)
  expect_no_match(rail, 'data-level="NA"', fixed = TRUE)
  ## Unfiltered, the chip can name rows instead of genes.
  all <- result_overview_html(env$cerebroResultOverview(
    repeated,
    TRUE,
    TRUE,
    NULL,
    function(shown) env$cerebroExpressionStats(shown, TRUE, TRUE),
    "genes",
    "x",
    noun_all = "rows"
  ))
  expect_match(all, "4</strong>\\s*rows across all subgroups", perl = TRUE)
})

test_that("full screen falls back to filling the window", {
  ## Some embedded browsers report full screen available but never answer
  ## the request: after a short wait the page fills the window instead, and
  ## Esc or the button leaves either.
  js <- paste(
    readLines(viewer_test_path("www", "result-page.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    js,
    paste0(
      "requestFullscreen\\(\\)\\.catch\\(function \\(\\) \\{ maximize\\(page\\); \\}\\);",
      "[\\s\\S]{0,120}document\\.fullscreenElement !== page\\) maximize\\(page\\)"
    ),
    perl = TRUE
  )
  expect_match(
    js,
    "event\\.key === 'Escape' && maximized\\) exit\\(\\)",
    perl = TRUE
  )
  css <- paste(
    readLines(viewer_test_path("www/custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    "\\.tab-pane\\.cn-page-maximized \\{\\s*position: fixed !important;\\s*inset: 0;",
    perl = TRUE
  )
  expect_no_match(css, "cn-no-fullscreen", fixed = TRUE)

  ## Marker genes uses the same button, not a copy of its own.
  ui <- paste(
    readLines(viewer_test_path("marker_genes", "UI.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    ui,
    'id = "marker_genes_fullscreen",\\s*`data-cerebro-fullscreen` = "shiny-tab-markerGenes"',
    perl = TRUE
  )
  expect_no_match(ui, "requestFullscreen", fixed = TRUE)
})
