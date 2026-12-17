## The inspector's pure functions, without its reactives (they need a session).
hla_inspector_functions <- function() {
  env <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "inspector_cards.R"), envir = env)
  sys.source(viewer_test_path("core", "inspector_groups.R"), envir = env)
  source_text <- readLines(
    viewer_test_path("hla_tcr_motifs", "inspector.R"),
    warn = FALSE
  )
  cut <- grep("^## Reactives and output", source_text)[[1L]]
  eval(parse(text = source_text[seq_len(cut - 2L)]), envir = env)
  env
}

## Two motif clusters (1: three nodes, 2: two nodes) and a singleton.
hla_inspector_graph_fixture <- function() {
  graph <- igraph::make_graph(c(1, 2, 2, 3, 4, 5), n = 6, directed = FALSE)
  igraph::V(graph)$name <- paste0("n", 1:6)
  igraph::V(graph)$cdr3 <- c(
    "CASSA",
    "CASSB",
    "CASSC",
    "CASSD",
    "CASSE",
    "CASSF"
  )
  igraph::V(graph)$v_gene <- c(
    "TRBV19",
    "TRBV19",
    NA,
    "TRBV7",
    "TRBV7",
    "TRBV2"
  )
  igraph::V(graph)$cluster <- c(1L, 1L, 1L, 2L, 2L, 3L)
  igraph::V(graph)$clone_count <- c(2L, 5L, 1L, 10L, 3L, 4L)
  graph
}

test_that("motifs inspector reads the nodes of the drawn graph", {
  skip_if_not_installed("igraph")
  f <- hla_inspector_functions()
  nodes <- f$hlaInspectorNodes(hla_inspector_graph_fixture())
  expect_identical(nrow(nodes), 6L)
  expect_identical(nodes$cluster, c(1L, 1L, 1L, 2L, 2L, 3L))
  expect_identical(nodes$clone_count, c(2L, 5L, 1L, 10L, 3L, 4L))
  expect_null(f$hlaInspectorNodes(NULL))
  expect_null(f$hlaInspectorNodes(igraph::make_empty_graph()))

  clusters <- f$hlaInspectorClusters(nodes)
  ## The singleton is not a cluster; most nodes first.
  expect_identical(clusters$clusters, 2L)
  expect_identical(clusters$table$cluster, c(1L, 2L))
  expect_identical(clusters$table$nodes, c(3L, 2L))
  expect_identical(clusters$table$observations, c(8L, 13L))
  expect_identical(clusters$table$lead_cdr3, c("CASSB", "CASSD"))
  one <- f$hlaInspectorClusters(nodes, top = 1L)
  expect_identical(one$more, 1L)

  selection <- f$hlaInspectorSelection(nodes, c("n1", "n4", "n5", "gone"))
  expect_identical(selection$n, 3L)
  expect_identical(selection$clusters, 2L)
  expect_identical(selection$observations, 15L)
  expect_identical(selection$top$cdr3, c("CASSD", "CASSE", "CASSA"))
  expect_null(f$hlaInspectorSelection(nodes, character()))
  expect_null(f$hlaInspectorSelection(nodes, "gone"))
})

test_that("motifs inspector cards say what they count", {
  skip_if_not_installed("igraph")
  f <- hla_inspector_functions()
  html <- as.character(f$hlaInspectorNetworkCard(list(
    chain = "TRB",
    scope = "All cells",
    nodes = 23L,
    edges = 39L,
    clusters = 2L,
    observations = 1222L,
    unit = "cells"
  )))
  expect_match(html, 'data-card="network"', fixed = TRUE)
  expect_match(html, "1,222", fixed = TRUE)
  expect_match(html, ">Cells<", fixed = TRUE)

  nodes <- f$hlaInspectorNodes(hla_inspector_graph_fixture())
  html <- as.character(f$hlaInspectorClustersCard(f$hlaInspectorClusters(
    nodes
  )))
  expect_match(html, "Motif 1 \u00b7 CASSB", fixed = TRUE)
  expect_match(
    as.character(f$hlaInspectorClustersCard(f$hlaInspectorClusters(NULL))),
    "No motif cluster",
    fixed = TRUE
  )

  selection <- f$hlaInspectorSelection(nodes, c("n4", "n6"))
  html <- as.character(f$hlaInspectorSelectionCard(selection, "cells"))
  expect_match(html, "CASSD \u00b7 TRBV7", fixed = TRUE)
  expect_match(html, ">2<[\\s\\S]{0,20} motifs", perl = TRUE)
  expect_match(html, "Motif 3", fixed = TRUE)
  expect_match(
    as.character(f$hlaInspectorSelectionCard(NULL)),
    "lasso or box select",
    fixed = TRUE
  )
})

hla_inspector_server <- function(calls) {
  function(input, output, session) {
    graph <- hla_inspector_graph_fixture()
    hla_motif_graph <- function() {
      calls$n <- calls$n + 1L
      graph
    }
    hla_motif_graph_ok <- function(g) {
      inherits(g, "igraph") && igraph::vcount(g) > 0
    }
    hla_scope_mode <- function() "all"
    hla_active_chain <- function() "TRB"
    getObservationUnit <- function() list(singular = "cell", plural = "cells")
    hla_selected_node_keys <- shiny::reactive(input[["test_keys"]])
    sys.source(
      viewer_test_path("core", "inspector_cards.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("core", "inspector_groups.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("hla_tcr_motifs", "inspector.R"),
      envir = environment()
    )
  }
}

test_that("a closed motifs inspector reads nothing", {
  skip_if_not_installed("igraph")
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(hla_inspector_server(calls), {
    expect_error(output$hla_inspector_UI)
    session$setInputs(hla_inspector_open = FALSE)
    expect_error(output$hla_inspector_UI)
    expect_identical(calls$n, 0L)
  })
})

test_that("an open motifs inspector follows the network and selection", {
  skip_if_not_installed("igraph")
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(hla_inspector_server(calls), {
    session$setInputs(hla_inspector_open = TRUE)
    html <- output$hla_inspector_UI$html
    for (card in c("network", "clusters", "selection")) {
      expect_match(html, paste0('data-card="', card, '"'), fixed = TRUE)
    }
    expect_match(html, "All cells", fixed = TRUE)
    expect_match(html, "lasso or box select", fixed = TRUE)

    session$setInputs(test_keys = c("n2", "n3"))
    html <- output$hla_inspector_UI$html
    expect_match(html, "2 CDR3 nodes|>2<[\\s\\S]{0,20} CDR3 nodes", perl = TRUE)
    expect_match(html, "CASSB \u00b7 TRBV19", fixed = TRUE)
  })
})

test_that("the Motif Network sits in the inspector layout", {
  page <- viewer_ui_test_pages()$hla_tcr_motifs
  query <- htmltools::tagQuery(page)
  expect_equal(query$find("aside#hla_inspector.cn-insp-panel")$length(), 1L)
  expect_equal(
    query$find(
      ".cn-insp-main > .hla-motif-tab #hla_motif_network_cell_view_host"
    )$length(),
    1L
  )
  expect_equal(query$find("#hla_inspector_UI")$length(), 1L)
  server <- paste(
    readLines(viewer_test_path("hla_tcr_motifs", "server.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(server, '"inspector.R"', fixed = TRUE)
})
