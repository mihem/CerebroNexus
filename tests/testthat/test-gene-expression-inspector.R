inspector_env <- function() {
  env <- new.env(parent = globalenv())
  sys.source(
    viewer_test_path("gene_expression", "func_inspector.R"),
    envir = env
  )
  env
}

test_that("inspector samples cells by an even, deterministic stride", {
  f <- inspector_env()
  sampled <- f$inspectorSampleCells(1:10, cap = 4)
  expect_length(sampled$cells, 4L)
  expect_identical(sampled$cells[[1L]], 1L)
  expect_identical(sampled$cells[[4L]], 10L)
  expect_true(sampled$sampled)
  expect_identical(sampled$n_total, 10L)
  expect_identical(f$inspectorSampleCells(1:10, cap = 4)$cells, sampled$cells)

  kept <- f$inspectorSampleCells(c(3L, 7L, 9L), cap = 4)
  expect_identical(kept$cells, c(3L, 7L, 9L))
  expect_false(kept$sampled)
  expect_identical(kept$n_total, 3L)
})

test_that("inspector intensity summarises one gene", {
  f <- inspector_env()
  out <- f$inspectorIntensity(c(0, 0, 1, 3))
  expect_equal(out$min, 0)
  expect_equal(out$median, 0.5)
  expect_equal(out$max, 3)
  expect_identical(out$n_pos, 2L)
  expect_identical(out$n, 4L)
  expect_equal(out$pct_pos, 50)
  expect_null(f$inspectorIntensity(numeric()))
})

test_that("inspector groups expression by level, highest mean first", {
  f <- inspector_env()
  values <- c(0, 1, 2, 3, 4, 5)
  groups <- c("a", "a", "b", "b", "c", "c")
  out <- f$inspectorByGroup(values, groups)
  expect_identical(as.character(out$level), c("c", "b", "a"))
  expect_equal(out$mean, c(4.5, 2.5, 0.5))
  expect_equal(out$pct_pos[out$level == "a"], 50)
  expect_identical(out$n, c(2L, 2L, 2L))
  expect_true(all(c("q1", "median", "q3") %in% names(out)))
  expect_identical(attr(out, "more"), 0L)

  capped <- f$inspectorByGroup(values, groups, max_levels = 2L)
  expect_identical(nrow(capped), 2L)
  expect_identical(attr(capped, "more"), 1L)

  ## Factor levels without cells are not listed; NA groups are dropped.
  out <- f$inspectorByGroup(
    c(1, 2, 3),
    factor(c("x", NA, "x"), levels = c("x", "y"))
  )
  expect_identical(as.character(out$level), "x")
  expect_identical(out$n, 2L)
})

test_that("inspector Kruskal-Wallis needs two levels with three cells", {
  f <- inspector_env()
  values <- c(1:5, 11:15, 21:25)
  groups <- rep(c("a", "b", "c"), each = 5)
  p <- f$inspectorKruskal(values, groups)
  expect_true(is.numeric(p) && p > 0 && p < 1)
  expect_true(is.na(f$inspectorKruskal(c(1, 2, 3, 4), c("a", "a", "a", "b"))))
  expect_true(is.na(f$inspectorKruskal(rep(0, 6), rep(c("a", "b"), each = 3))))
})

inspector_marker_table <- function() {
  data.frame(
    cell_type = c("B cells", "T cells", "B cells", "NK cells"),
    gene = c("MS4A1", "MS4A1", "CD79A", "GNLY"),
    p_val = c(1e-200, 1e-3, 1e-150, 1e-90),
    avg_log2FC = c(5.1, 0.4, 4.2, 6.0),
    pct.1 = c(0.95, 0.2, 0.9, 0.8),
    pct.2 = c(0.05, 0.1, 0.04, 0.1),
    p_val_adj = c(1e-196, 0.5, 1e-146, 1e-86),
    stringsAsFactors = FALSE
  )
}

test_that("inspector finds marker table columns", {
  f <- inspector_env()
  columns <- f$inspectorMarkerColumns(inspector_marker_table())
  expect_identical(columns$gene, "gene")
  expect_identical(columns$group, "cell_type")
  expect_identical(columns$logfc, "avg_log2FC")
  expect_identical(columns$padj, "p_val_adj")
  expect_identical(columns$pct1, "pct.1")
  expect_identical(columns$pct2, "pct.2")
  expect_null(f$inspectorMarkerColumns(data.frame(x = 1, p_val_adj = 0.1)))
  expect_null(f$inspectorMarkerColumns("not a table"))
})

test_that("inspector picks the most significant marker row of a gene", {
  f <- inspector_env()
  hit <- f$inspectorMarkerHit(
    list(cell_type = inspector_marker_table()),
    "MS4A1",
    method = "cerebro_seurat"
  )
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$level, "B cells")
  expect_identical(hit$grouping, "cell_type")
  expect_identical(hit$method, "cerebro_seurat")
  expect_equal(hit$padj, 1e-196)
  expect_equal(hit$logfc, 5.1)
  expect_equal(hit$pct1, 95)
  expect_equal(hit$pct2, 5)
  expect_null(f$inspectorMarkerHit(
    list(cell_type = inspector_marker_table()),
    "CD3E"
  ))
  expect_null(f$inspectorMarkerHit(list(), "MS4A1"))
})

test_that("inspector co-expression ranks candidates by absolute Spearman r", {
  f <- inspector_env()
  set.seed(1)
  n <- 40
  target <- c(rep(0, 10), seq_len(30))
  noise <- stats::runif(n)
  out <- f$inspectorCoexpression(
    target,
    list(A = target, B = -target, C = rep(1, n), D = noise),
    top = 3L
  )
  expect_lte(nrow(out), 3L)
  expect_false("C" %in% out$gene)
  expect_identical(out$gene[1:2], c("A", "B"))
  expect_equal(out$r[1:2], c(1, -1))
  expect_equal(out$mean[[1L]], mean(target))
  expect_equal(out$pct_pos[[1L]], 75)
  expect_identical(nrow(f$inspectorCoexpression(target, list())), 0L)
})

test_that("inspector chooses a sample-like grouping by default", {
  f <- inspector_env()
  expect_identical(
    f$inspectorSampleGroupDefault(c("seurat_clusters", "sample", "cell_type")),
    "sample"
  )
  expect_identical(f$inspectorSampleGroupDefault(c("a", "b")), "b")
  expect_identical(f$inspectorSampleGroupDefault("a"), "a")
  expect_null(f$inspectorSampleGroupDefault(character()))
})

test_that("inspector draws a colour scale as a CSS gradient", {
  f <- inspector_env()
  stops <- list(list(0, "#000000"), list(1, "#ffffff"))
  expect_identical(
    f$inspectorGradientCss(stops),
    "linear-gradient(90deg, #000000 0%, #ffffff 100%)"
  )
  expect_identical(
    f$inspectorGradientCss(stops, reverse = TRUE),
    "linear-gradient(90deg, #ffffff 0%, #000000 100%)"
  )
  expect_null(f$inspectorGradientCss("viridis"))
})

test_that("inspector reads a biotype from a gene ID table", {
  f <- inspector_env()
  table <- data.frame(
    gencode = c("ENSG01.5", "ENSG02.1"),
    ensembl = c("ENSG01", "ENSG02"),
    symbol = c("MS4A1", "CD79A"),
    type = c("protein_coding", "protein_coding"),
    stringsAsFactors = FALSE
  )
  expect_identical(f$inspectorGeneBiotype(table, "ms4a1"), "protein_coding")
  expect_identical(f$inspectorGeneBiotype(table, "ENSG02.3"), "protein_coding")
  expect_null(f$inspectorGeneBiotype(table, "XYZ"))
  expect_null(f$inspectorGeneBiotype(NULL, "MS4A1"))
})

inspector_server <- function(
  calls,
  tabs,
  genes = c("G1", "G2"),
  stored = NULL,
  metadata_error = FALSE
) {
  force(calls)
  force(tabs)
  force(stored)
  function(input, output, session) {
    values <- list(
      G1 = c(0, 1, 2, 3, 4, 5, 6, 7),
      G2 = c(10, 0, 0, 20, 30, 0, 0, 40),
      G3 = c(0, 2, 1, 4, 3, 6, 5, 8)
    )
    data_set <- function() "data set"
    expression_selected_genes <- shiny::reactive(list(
      genes_to_display = c(genes, "MISSING"),
      genes_to_display_present = genes,
      genes_to_display_missing = "MISSING",
      rgb_genes = list(r = NULL, g = NULL, b = NULL)
    ))
    expression_projection_display_mode <- function() "single"
    expression_projection_cells_to_show <- function() 1:8
    expression_projection_shown_rows <- function() NULL
    getGroups <- function() c("cluster", "sample")
    viewerProjectionFirstFrameMetadata <- function() {
      if (metadata_error) {
        stop("metadata unavailable")
      }
      data.frame(
        cluster = rep(c("a", "b"), 4),
        sample = rep(c("s<1>", "s2"), each = 4),
        stringsAsFactors = FALSE
      )
    }
    viewerExpressionValues <- function(data_set, cells, genes) {
      calls$n <- calls$n + 1L
      lapply(values[intersect(genes, names(values))], function(v) v[cells])
    }
    expressionTopGeneMeans <- function(data, genes, n = 50L) {
      data.frame(gene = genes, expression = 1)
    }
    getGroupsWithMostExpressedGenes <- function() names(stored)
    getGeneNames <- function() c("G1", "G2", "G3")
    viewerGetMostExpressedGenes <- function(group) stored[[group]]
    getMethodsForMarkerGenes <- function() "cerebro_seurat"
    getGroupsWithMarkerGenes <- function(method) "cluster"
    getMarkerGenes <- function(method, name) {
      data.frame(
        cluster = "a",
        gene = "G1",
        avg_log2FC = 2.5,
        pct.1 = 0.9,
        pct.2 = 0.1,
        p_val_adj = 1e-20,
        stringsAsFactors = FALSE
      )
    }
    getExperiment <- function() list(organism = NULL)
    current_expression_color_defaults <- function() list(palette = "viridis")
    expressionColorScale <- function(name) {
      list(list(0, "#440154"), list(1, "#fde725"))
    }
    expressionReverseColorScale <- function(name) FALSE
    updateTabItems <- function(session, inputId, selected) {
      tabs$selected <- c(tabs$selected, paste(inputId, selected))
    }
    sys.source(
      viewer_test_path("core", "inspector_cards.R"),
      envir = environment()
    )
    for (file in c("func_inspector.R", "obj_inspector.R", "out_inspector.R")) {
      sys.source(
        viewer_test_path("gene_expression", file),
        envir = environment()
      )
    }
  }
}

test_that("a closed inspector reads no expression", {
  calls <- new.env()
  calls$n <- 0L
  tabs <- new.env()
  shiny::testServer(inspector_server(calls, tabs), {
    expect_error(output$expression_inspector_UI)
    session$setInputs(expression_inspector_open = FALSE)
    expect_error(output$expression_inspector_UI)
    expect_identical(calls$n, 0L)
  })
})

test_that("an open inspector shows chips and five cards for the chosen gene", {
  calls <- new.env()
  calls$n <- 0L
  tabs <- new.env()
  shiny::testServer(inspector_server(calls, tabs), {
    session$setInputs(expression_inspector_open = TRUE)
    html <- output$expression_inspector_UI$html
    expect_gt(calls$n, 0L)
    expect_identical(
      lengths(regmatches(html, gregexpr('class="cn-insp-gene[ "]', html))),
      3L
    )
    expect_match(
      html,
      'data-input="expression_inspector_gene"[\\s\\S]{0,40}data-value="G1"',
      perl = TRUE
    )
    expect_match(html, 'data-value="G2"', fixed = TRUE)
    ## The grouping pickers are the app's selectize control (a select with
    ## its options script), not a native select.
    expect_match(
      html,
      '<select[^>]{0,80}id="expression_inspector_cluster_group"[\\s\\S]{0,400}data-for="expression_inspector_cluster_group"',
      perl = TRUE
    )
    expect_match(
      html,
      '<select[^>]{0,80}id="expression_inspector_sample_group"[\\s\\S]{0,400}data-for="expression_inspector_sample_group"',
      perl = TRUE
    )
    expect_match(html, "cn-insp-gene is-active[\\s\\S]{0,80}G1", perl = TRUE)
    expect_match(html, "not in this data set", fixed = TRUE)
    for (card in c(
      "intensity",
      "target",
      "by-cluster",
      "by-sample",
      "coexpression"
    )) {
      expect_match(html, paste0('data-card="', card, '"'), fixed = TRUE)
    }
    expect_match(
      html,
      'class="cn-insp-card-head" aria-expanded="true"',
      fixed = TRUE
    )
    ## G1 over the eight cells: min 0, median 3.5, max 7; 7 of 8 above zero.
    expect_match(html, ">3.50<", fixed = TRUE)
    expect_match(html, ">7.00<", fixed = TRUE)
    expect_match(html, "87.5%", fixed = TRUE)
    ## The saved marker row of G1.
    expect_match(html, "1.00e-20", fixed = TRUE)
    expect_match(html, "expression_inspector_open_markers", fixed = TRUE)
    ## Group names are escaped.
    expect_match(html, "s&lt;1&gt;", fixed = TRUE)
    expect_false(grepl("s<1>", html, fixed = TRUE))
    ## Co-expression lists the other candidates, never the gene itself.
    expect_match(html, 'data-card="coexpression"[\\s\\S]*G2', perl = TRUE)

    session$setInputs(expression_inspector_gene = "G2")
    html <- output$expression_inspector_UI$html
    expect_match(html, ">40.0<", fixed = TRUE)
    expect_match(html, "50.0%", fixed = TRUE)
    expect_false(grepl(">7.00<", html, fixed = TRUE))
    expect_match(html, "Not a marker gene in the saved results.", fixed = TRUE)

    ## A gene that is not among the selected ones falls back to the first.
    session$setInputs(expression_inspector_gene = "<b>")
    expect_match(output$expression_inspector_UI$html, ">7.00<", fixed = TRUE)

    session$setInputs(expression_inspector_open_markers = 1)
    expect_identical(tabs$selected, "sidebar markerGenes")
  })
})

test_that("the inspector asks for a gene when none is selected", {
  calls <- new.env()
  calls$n <- 0L
  tabs <- new.env()
  shiny::testServer(inspector_server(calls, tabs, genes = character()), {
    session$setInputs(expression_inspector_open = TRUE)
    expect_match(
      output$expression_inspector_UI$html,
      "Select a gene to inspect its expression.",
      fixed = TRUE
    )
    expect_identical(calls$n, 0L)
  })
})

test_that("inspector ranks stored most expressed genes across levels", {
  f <- inspector_env()
  table <- data.frame(
    sample = factor(c("s1", "s1", "s1", "s2", "s2")),
    gene = c("MALAT1", "CD74", "X", "CD74", "B2M"),
    pct = c(0.02, 0.01, 0.001, 0.03, 0.015),
    stringsAsFactors = FALSE
  )
  expect_identical(
    f$inspectorTopStoredGenes(table),
    c("CD74", "MALAT1", "B2M", "X")
  )
  expect_identical(
    f$inspectorTopStoredGenes(table, n = 2L, exclude = "CD74"),
    c("MALAT1", "B2M")
  )
  expect_identical(
    f$inspectorTopStoredGenes(table, available = c("X", "B2M")),
    c("B2M", "X")
  )
  ## Another value column name is found too; no gene column gives nothing.
  names(table)[[3L]] <- "expression"
  expect_identical(f$inspectorTopStoredGenes(table, n = 1L), "CD74")
  expect_identical(f$inspectorTopStoredGenes(table[, -2L]), character())
  expect_identical(f$inspectorTopStoredGenes(NULL), character())
})

test_that("co-expression prefers the data set's stored top genes", {
  calls <- new.env()
  calls$n <- 0L
  tabs <- new.env()
  stored <- list(
    sample = data.frame(
      sample = c("s1", "s1", "s2"),
      gene = c("G1", "G3", "NOT_IN_MATRIX"),
      pct = c(0.5, 0.2, 0.9),
      stringsAsFactors = FALSE
    )
  )
  shiny::testServer(
    inspector_server(calls, tabs, genes = "G1", stored = stored),
    {
      session$setInputs(expression_inspector_open = TRUE)
      html <- output$expression_inspector_UI$html
      expect_match(
        html,
        "Top 1 most expressed genes (sample) · Spearman · n = 8 cells",
        fixed = TRUE
      )
      expect_match(html, 'data-card="coexpression"[\\s\\S]*G3', perl = TRUE)
      expect_false(grepl("Select more genes", html, fixed = TRUE))
    }
  )
})

test_that("co-expression without stored top genes uses the selected genes", {
  calls <- new.env()
  calls$n <- 0L
  tabs <- new.env()
  shiny::testServer(inspector_server(calls, tabs), {
    session$setInputs(expression_inspector_open = TRUE)
    expect_match(
      output$expression_inspector_UI$html,
      "Top 1 expressed selected genes · Spearman",
      fixed = TRUE
    )
  })
  shiny::testServer(inspector_server(calls, tabs, genes = "G1"), {
    session$setInputs(expression_inspector_open = TRUE)
    expect_match(
      output$expression_inspector_UI$html,
      "Select more genes to compare their co-expression with this one.",
      fixed = TRUE
    )
  })
})

test_that("inspector co-expression survives short, NA and constant input", {
  f <- inspector_env()
  expect_identical(nrow(f$inspectorCoexpression(5, list(A = 3))), 0L)
  expect_identical(
    nrow(f$inspectorCoexpression(c(1, NA, 3), list(A = c(1, 2, 3)))),
    0L
  )
  out <- f$inspectorCoexpression(
    c(1, 2, 3, 4),
    list(A = c(1, NA, 3, 4), B = c(4, 3, 2, 1), T = c(1, 2, 3, 4)),
    exclude = "T"
  )
  expect_identical(out$gene, "B")
  expect_equal(out$r, -1)
})

test_that("inspector marker group column follows the grouping, else a label", {
  f <- inspector_env()
  seurat <- data.frame(
    p_val = c(1e-10, 1e-5),
    avg_log2FC = c(2, 1),
    pct.1 = c(80, 40),
    pct.2 = c(10, 20),
    p_val_adj = c(1e-8, 1e-3),
    cluster = factor(c("3", "5")),
    gene = c("MS4A1", "MS4A1"),
    stringsAsFactors = FALSE
  )
  expect_identical(f$inspectorMarkerColumns(seurat)$group, "cluster")
  named <- cbind(sample = c("s1", "s2"), seurat, stringsAsFactors = FALSE)
  expect_identical(
    f$inspectorMarkerColumns(named, grouping = "cluster")$group,
    "cluster"
  )
  expect_identical(f$inspectorMarkerColumns(named)$group, "sample")
  ## pct columns already in percent (max above 1) are not scaled again.
  hit <- f$inspectorMarkerHit(list(seurat_clusters = seurat), "MS4A1")
  expect_identical(hit$level, "3")
  expect_equal(hit$pct1, 80)
  expect_equal(hit$pct2, 10)
})

test_that("switching chips does not read the co-expression candidates again", {
  calls <- new.env()
  calls$n <- 0L
  tabs <- new.env()
  shiny::testServer(inspector_server(calls, tabs), {
    session$setInputs(expression_inspector_open = TRUE)
    output$expression_inspector_UI
    before <- calls$n
    session$setInputs(expression_inspector_gene = "G2")
    html <- output$expression_inspector_UI$html
    expect_identical(calls$n, before + 1L)
    expect_match(html, 'data-card="coexpression"[\\s\\S]*G1', perl = TRUE)
  })
})

test_that("a failing card leaves the other cards in place", {
  calls <- new.env()
  calls$n <- 0L
  tabs <- new.env()
  shiny::testServer(
    inspector_server(calls, tabs, metadata_error = TRUE),
    {
      session$setInputs(expression_inspector_open = TRUE)
      html <- output$expression_inspector_UI$html
      expect_identical(
        lengths(regmatches(
          html,
          gregexpr("Could not compute this card.", html, fixed = TRUE)
        )),
        2L
      )
      expect_match(html, 'data-card="by-cluster"', fixed = TRUE)
      expect_match(html, ">7.00<", fixed = TRUE)
    }
  )
})

test_that("the inspector sits beside the plot behind a collapsed toggle", {
  ui <- htmltools::tagQuery(viewer_ui_test_pages()$gene_expression)
  split <- ui$find(".cn-insp-split")
  expect_equal(split$length(), 1L)
  expect_equal(
    split$find(".cn-insp-main #expression_projection_cell_view_host")$length(),
    1L
  )
  expect_equal(split$find(".cn-insp-main #expression_feedback")$length(), 1L)
  aside <- split$find("aside#expression_inspector")
  expect_equal(aside$length(), 1L)
  expect_identical(
    aside$selectedTags()[[1L]]$attribs[["data-cn-inspector"]],
    "expression_inspector"
  )
  toggle <- aside$find("button.cn-insp-toggle")
  expect_equal(toggle$length(), 1L)
  attribs <- toggle$selectedTags()[[1L]]$attribs
  expect_identical(attribs[["aria-expanded"]], "false")
  expect_identical(attribs[["aria-controls"]], "expression_inspector_body")
  expect_false(any(grepl("sidebar-toggle", unlist(attribs), fixed = TRUE)))
  expect_equal(aside$find("#expression_inspector_body")$length(), 1L)
  expect_equal(aside$find("#expression_inspector_UI")$length(), 1L)
  expect_equal(ui$find(".cn-ge-split")$length(), 0L)
})

test_that("cerebroInspectorLayout builds a collapsed, labelled inspector", {
  scope <- viewer_ui_test_env()
  layout <- scope$cerebroInspectorLayout(
    "demo_inspector",
    main = shiny::div(id = "demo_plot"),
    title = "Demo inspector"
  )
  query <- htmltools::tagQuery(layout)
  expect_true(query$hasClass("cn-insp-split"))
  expect_equal(query$find(".cn-insp-main > #demo_plot")$length(), 1L)
  panel <- query$find("aside.cn-insp-panel")
  expect_equal(panel$length(), 1L)
  panel_attribs <- panel$selectedTags()[[1L]]$attribs
  expect_identical(panel_attribs$id, "demo_inspector")
  expect_identical(panel_attribs[["data-cn-inspector"]], "demo_inspector")
  expect_identical(panel_attribs[["data-title"]], "Demo inspector")
  expect_identical(panel_attribs[["aria-label"]], "Demo inspector")

  toggle <- panel$find("button.cn-insp-toggle")
  expect_equal(toggle$length(), 1L)
  toggle_tag <- toggle$selectedTags()[[1L]]
  expect_identical(toggle_tag$attribs$type, "button")
  expect_identical(toggle_tag$attribs[["aria-expanded"]], "false")
  expect_identical(toggle_tag$attribs[["aria-controls"]], "demo_inspector_body")
  expect_identical(toggle_tag$attribs[["aria-label"]], "Show Demo inspector")
  expect_identical(toggle_tag$attribs$title, "Show Demo inspector")
  ## No visible text on the round button: only the chevron.
  toggle_html <- as.character(toggle_tag)
  expect_false(grepl(">[^<[:space:]]+<", toggle_html))
  expect_equal(toggle$find(".cn-insp-toggle-chevron")$length(), 1L)

  body <- panel$find("#demo_inspector_body")
  expect_equal(body$length(), 1L)
  expect_true(body$hasClass("cn-insp-body"))
  expect_true("inert" %in% names(body$selectedTags()[[1L]]$attribs))
  expect_equal(body$find(".cn-insp-title")$length(), 1L)
  expect_match(
    as.character(body$selectedTags()[[1L]]),
    "cn-insp-title[\\s\\S]{0,400}Demo inspector",
    perl = TRUE
  )
  expect_equal(body$find("#demo_inspector_UI")$length(), 1L)

  custom <- scope$cerebroInspectorLayout(
    "other",
    main = NULL,
    title = "Other",
    body = shiny::div(id = "custom_body")
  )
  custom <- htmltools::tagQuery(custom)
  expect_equal(custom$find("#other_body #custom_body")$length(), 1L)
  expect_equal(custom$find("#other_UI")$length(), 0L)
})

test_that("inspector.js handles every inspector by its id", {
  js <- paste(
    readLines(viewer_test_path("www", "inspector.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(js, "[data-cn-inspector]", fixed = TRUE)
  expect_match(js, '"cerebro.inspector." +', fixed = TRUE)
  expect_match(js, 'panelId(panel) + "_open"', fixed = TRUE)
  expect_match(
    js,
    "button\\[data-input\\]\\[data-value\\][\\s\\S]{0,800}send\\(name",
    perl = TRUE
  )
  expect_match(js, "cerebroSlide", fixed = TRUE)
  expect_false(grepl("expression_inspector", js, fixed = TRUE))
  expect_false(grepl("cn-ge-", js, fixed = TRUE))
  expect_false(file.exists(viewer_test_path("www", "expression-inspector.js")))

  page <- paste(
    readLines(viewer_test_path("ui_page.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(page, 'cerebro_js\\(\\s*"inspector.js"', perl = TRUE)
  expect_false(grepl("expression-inspector.js", page, fixed = TRUE))
})

test_that("the inspector gutter matches the sidebar gutter", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_false(grepl("cn-ge-", css, fixed = TRUE))
  expect_match(css, "--cn-gutter:\\s*10px;", perl = TRUE)
  expect_match(
    css,
    "padding: var\\(--cn-content-pad-top\\) 18px 4px var\\(--cn-gutter\\) !important;",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cn-insp-body \\{[\\s\\S]{0,120}left: var\\(--cn-gutter\\);",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cn-insp-toggle \\{[\\s\\S]{0,80}top: calc\\(50vh - 12px - var\\(--cn-content-pad-top\\)\\);",
    perl = TRUE
  )
})

test_that("the open inspector lines up with the plot's card and owns its toggle", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Top and bottom follow the plot's card(s), corner as the card's.
  expect_match(
    css,
    paste0(
      "\\.cn-insp-body \\{[\\s\\S]{0,60}top: var\\(--cn-insp-top, 0px\\);",
      "[\\s\\S]{0,20}bottom: var\\(--cn-insp-bottom, 0px\\);",
      "[\\s\\S]{0,300}border-radius: var\\(--r-md\\);"
    ),
    perl = TRUE
  )
  ## Open, the toggle sits on the inspector's left edge; stacked (narrow
  ## windows) it stays a full-width header.
  expect_match(
    css,
    "\\.cn-insp-split\\.is-open \\.cn-insp-toggle \\{\\s*margin-left: calc\\(var\\(--cn-gutter\\) - 12px\\);",
    perl = TRUE
  )
  expect_match(
    css,
    "@media \\(max-width: 991px\\)[\\s\\S]*\\.cn-insp-split\\.is-open \\.cn-insp-toggle \\{\\s*margin-left: 0;",
    perl = TRUE
  )

  js <- paste(
    readLines(viewer_test_path("www", "inspector.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(js, '.cv-pane:not(.cv-hidden)', fixed = TRUE)
  expect_match(
    js,
    'setProperty\\("--cn-insp-top"[\\s\\S]{0,200}setProperty\\("--cn-insp-bottom"',
    perl = TRUE
  )
  expect_match(js, "new ResizeObserver(alignSoon)", fixed = TRUE)
})

test_that("opening the inspector narrows only the plot's cards", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## The column lies over the plot column's right instead of taking its width
  ## from it, so what sits above the cards keeps its width.
  expect_match(
    css,
    paste0(
      "\\.cn-insp-panel \\{\\s*position: absolute;\\s*top: 0;",
      "\\s*right: 0;\\s*bottom: 0;"
    ),
    perl = TRUE
  )
  expect_no_match(css, "\\.cn-insp-main \\{[^}]*flex:", perl = TRUE)
  expect_match(
    css,
    paste0(
      "\\.cn-insp-split\\.is-open \\.cn-insp-beside \\{\\s*",
      "width: calc\\(100% - var\\(--c-inspector-room\\)\\);"
    ),
    perl = TRUE
  )
  ## Stacked under the plot in a narrow window, nothing narrows.
  expect_match(
    css,
    paste0(
      "@media \\(max-width: 991px\\)[\\s\\S]*\\.cn-insp-split\\.is-open ",
      "\\.cn-insp-beside \\{\\s*width: 100%;"
    ),
    perl = TRUE
  )

  js <- paste(
    readLines(viewer_test_path("www", "inspector.js"), warn = FALSE),
    collapse = "\n"
  )
  ## The container of the visible panes, else the sub-tab's content.
  expect_match(
    js,
    'span\\(main\\.querySelectorAll\\("\\.cv-pane:not\\(\\.cv-hidden\\)"\\), true\\)',
    perl = TRUE
  )
  expect_match(
    js,
    'span\\(main\\.querySelectorAll\\("\\.tab-content"\\), false\\)',
    perl = TRUE
  )
  expect_match(js, 'classList.add("cn-insp-beside")', fixed = TRUE)
  expect_match(js, 'classList.remove("cn-insp-beside")', fixed = TRUE)
})

test_that("inspector cluster card prefers a cluster grouping", {
  f <- inspector_env()
  expect_identical(
    f$inspectorClusterGroupDefault(c("sample", "seurat_clusters", "cell_type")),
    "seurat_clusters"
  )
  expect_identical(
    f$inspectorClusterGroupDefault(c("sample", "CellType")),
    "CellType"
  )
  expect_identical(f$inspectorClusterGroupDefault(c("sample", "b")), "b")
  expect_identical(f$inspectorClusterGroupDefault(c("a", "b")), "a")
  expect_identical(f$inspectorClusterGroupDefault("a"), "a")
  expect_null(f$inspectorClusterGroupDefault(character()))
})

test_that("the inspector column lets clicks through outside its card", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## It lies over the right of the plot column, sub-tabs included: only its
  ## toggle and its open card take clicks.
  expect_match(
    css,
    "\\.cn-insp-panel \\{[^}]*pointer-events: none;",
    perl = TRUE
  )
  expect_match(
    css,
    paste0(
      "\\.cn-insp-toggle,\\s*\\.cn-insp-split\\.is-open \\.cn-insp-body \\{",
      "\\s*pointer-events: auto;"
    ),
    perl = TRUE
  )
})

test_that("the inspector toggle stays within its card's height", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## The sticky toggle cannot leave the column's content box, which starts
  ## and ends with the card (a tall legend above the card stays clear).
  expect_match(
    css,
    paste0(
      "\\.cn-insp-panel \\{[^}]*box-sizing: border-box;[^}]*",
      "padding-top: var\\(--cn-insp-top, 0px\\);[^}]*",
      "padding-bottom: var\\(--cn-insp-bottom, 0px\\);"
    ),
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cn-insp-split\\.is-open \\.cn-insp-panel \\{\\s*position: static;\\s*padding: 0;",
    perl = TRUE
  )
})
