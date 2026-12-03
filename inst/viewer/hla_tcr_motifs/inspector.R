##----------------------------------------------------------------------------##
## HLA & TCR motifs inspector: the motif network drawn, its largest motif
## clusters and the selected motifs, as collapsible cards beside the Motif
## Network (cerebroInspectorLayout in UI.R, blocks of core/inspector_cards.R
## and core/inspector_groups.R). Everything is read from the graph the network
## draws (hla_motif_graph()): a node is a CDR3 (within its V gene when the
## graph keys on V), `clone_count` the observations carrying it, `cluster` its
## motif cluster. Nothing here runs while the panel is collapsed.
##----------------------------------------------------------------------------##

## The nodes of a motif graph as a data frame: name, cdr3, v_gene, cluster,
## clone_count. NULL without a drawable graph.
hlaInspectorNodes <- function(graph) {
  if (!inherits(graph, "igraph") || igraph::vcount(graph) < 1L) {
    return(NULL)
  }
  attribute <- function(name, default) {
    value <- igraph::vertex_attr(graph, name)
    if (is.null(value)) rep(default, igraph::vcount(graph)) else value
  }
  data.frame(
    name = as.character(attribute("name", NA_character_)),
    cdr3 = as.character(attribute("cdr3", NA_character_)),
    v_gene = as.character(attribute("v_gene", NA_character_)),
    cluster = as.integer(attribute("cluster", NA_integer_)),
    clone_count = as.integer(attribute("clone_count", 1L)),
    stringsAsFactors = FALSE
  )
}

## The motif clusters, largest (most nodes, then most observations) first: the
## nodes, observations and the CDR3 with most observations of each. At most
## `top`; the rest are counted in `more`. Singletons are not clusters.
hlaInspectorClusters <- function(nodes, top = 8L) {
  empty <- data.frame(
    cluster = integer(),
    nodes = integer(),
    observations = integer(),
    lead_cdr3 = character(),
    stringsAsFactors = FALSE
  )
  if (is.null(nodes) || !nrow(nodes)) {
    return(list(table = empty, clusters = 0L, more = 0L))
  }
  nodes <- nodes[!is.na(nodes$cluster), , drop = FALSE]
  sizes <- table(nodes$cluster)
  ids <- as.integer(names(sizes))[as.integer(sizes) > 1L]
  if (!length(ids)) {
    return(list(table = empty, clusters = 0L, more = 0L))
  }
  rows <- lapply(ids, function(id) {
    members <- nodes[nodes$cluster == id, , drop = FALSE]
    members <- members[
      order(-members$clone_count, members$cdr3),
      ,
      drop = FALSE
    ]
    data.frame(
      cluster = id,
      nodes = nrow(members),
      observations = sum(members$clone_count, na.rm = TRUE),
      lead_cdr3 = members$cdr3[[1L]],
      stringsAsFactors = FALSE
    )
  })
  table <- do.call(rbind, rows)
  table <- table[
    order(-table$nodes, -table$observations, table$cluster),
    ,
    drop = FALSE
  ]
  more <- max(0L, nrow(table) - as.integer(top))
  table <- utils::head(table, top)
  rownames(table) <- NULL
  list(table = table, clusters = length(ids), more = as.integer(more))
}

## The selected nodes (`keys`, node names): how many, in how many clusters,
## their observations, and the CDR3s with most observations.
hlaInspectorSelection <- function(nodes, keys, top = 5L) {
  if (is.null(nodes) || !length(keys)) {
    return(NULL)
  }
  chosen <- nodes[nodes$name %in% keys, , drop = FALSE]
  if (!nrow(chosen)) {
    return(NULL)
  }
  chosen <- chosen[order(-chosen$clone_count, chosen$cdr3), , drop = FALSE]
  list(
    n = nrow(chosen),
    clusters = length(unique(stats::na.omit(chosen$cluster))),
    observations = sum(chosen$clone_count, na.rm = TRUE),
    top = utils::head(chosen, top),
    more = max(0L, nrow(chosen) - as.integer(top))
  )
}

##----------------------------------------------------------------------------##
## Card markup. Every name goes through htmltools tags.
##----------------------------------------------------------------------------##

hlaInspectorDef <- function(label, ...) {
  htmltools::div(
    class = "cn-insp-def",
    htmltools::span(class = "cn-insp-def-label", label),
    htmltools::span(class = "cn-insp-def-value", ...)
  )
}

## `network`: chain, scope, nodes, edges, clusters, observations, unit.
hlaInspectorNetworkCard <- function(network) {
  count <- function(x) inspectorNum(projectionInspectorCount(x))
  inspectorCard(
    "network",
    "Network",
    htmltools::div(
      class = "cn-insp-defs",
      if (length(network$chain)) hlaInspectorDef("Chain", network$chain),
      if (length(network$scope)) hlaInspectorDef("Scope", network$scope),
      hlaInspectorDef("CDR3 nodes", count(network$nodes)),
      hlaInspectorDef("Hamming-1 links", count(network$edges)),
      hlaInspectorDef("Motif clusters", count(network$clusters)),
      hlaInspectorDef(
        paste0(
          toupper(substring(network$unit, 1L, 1L)),
          substring(network$unit, 2L)
        ),
        count(network$observations)
      )
    ),
    footer = "As drawn: current chain, scope and minimum size"
  )
}

hlaInspectorClustersCard <- function(clusters, unit = "observations") {
  table <- clusters$table
  if (!nrow(table)) {
    return(inspectorCard(
      "clusters",
      "Motif clusters",
      inspectorMuted("No motif cluster of two or more CDR3s.")
    ))
  }
  largest <- max(table$nodes)
  inspectorCard(
    "clusters",
    "Motif clusters",
    count = projectionInspectorCount(clusters$clusters),
    htmltools::div(
      class = "cn-insp-rows",
      lapply(seq_len(nrow(table)), function(i) {
        htmltools::div(
          class = "cn-insp-row",
          `data-level` = table$cluster[[i]],
          ## Named as the network's legend names it, then its lead CDR3.
          htmltools::span(
            class = "cn-insp-row-label",
            title = table$lead_cdr3[[i]],
            paste0(
              "Motif ",
              table$cluster[[i]],
              " \u00b7 ",
              table$lead_cdr3[[i]]
            )
          ),
          inspectorNum(projectionInspectorCount(table$nodes[[i]])),
          inspectorNum(projectionInspectorCount(table$observations[[i]])),
          inspectorBar(table$nodes[[i]] / largest)
        )
      })
    ),
    if (clusters$more > 0L) {
      inspectorMuted(sprintf("+%d more", clusters$more))
    },
    footer = htmltools::tagList(
      "Motif \u00b7 lead CDR3 \u00b7 nodes \u00b7 ",
      unit
    )
  )
}

hlaInspectorSelectionCard <- function(selection, unit = "observations") {
  if (is.null(selection)) {
    return(inspectorCard(
      "selection",
      "Selection",
      inspectorMuted(
        "Use lasso or box select on the network to select motifs."
      )
    ))
  }
  top <- selection$top
  inspectorCard(
    "selection",
    "Selection",
    count = projectionInspectorCount(selection$n),
    htmltools::p(
      class = "cn-insp-line cn-insp-lead",
      inspectorNum(projectionInspectorCount(selection$n)),
      if (selection$n == 1L) " CDR3 node" else " CDR3 nodes",
      htmltools::span(
        class = "cn-insp-muted-inline",
        " \u00b7 ",
        inspectorNum(projectionInspectorCount(selection$observations)),
        paste0(" ", unit, " \u00b7 "),
        inspectorNum(selection$clusters),
        if (selection$clusters == 1L) " motif" else " motifs"
      )
    ),
    htmltools::div(
      class = "cn-insp-rows",
      lapply(seq_len(nrow(top)), function(i) {
        label <- top$cdr3[[i]]
        if (!is.na(top$v_gene[[i]]) && nzchar(top$v_gene[[i]])) {
          label <- paste0(label, " \u00b7 ", top$v_gene[[i]])
        }
        htmltools::div(
          class = "cn-insp-row",
          htmltools::span(class = "cn-insp-row-label", title = label, label),
          inspectorNum(projectionInspectorCount(top$clone_count[[i]])),
          inspectorNum(
            if (is.na(top$cluster[[i]])) {
              "\u2013"
            } else {
              paste("Motif", top$cluster[[i]])
            }
          ),
          inspectorBar(top$clone_count[[i]] / max(top$clone_count))
        )
      })
    ),
    if (selection$more > 0L) {
      inspectorMuted(sprintf("+%d more", selection$more))
    },
    footer = htmltools::tagList("CDR3 \u00b7 ", unit, " \u00b7 motif")
  )
}

##----------------------------------------------------------------------------##
## Reactives and output. Each waits for the panel to be open (input
## "hla_inspector_open", set by the browser).
##----------------------------------------------------------------------------##

hla_inspector_is_open <- function() {
  isTRUE(input[["hla_inspector_open"]])
}

hla_inspector_unit <- reactive({
  req(hla_inspector_is_open())
  unit <- tryCatch(getObservationUnit()$plural, error = function(e) NULL)
  if (length(unit) == 1L && !is.na(unit) && nzchar(unit)) unit else "cells"
})

hla_inspector_graph <- reactive({
  req(hla_inspector_is_open())
  graph <- hla_motif_graph()
  req(hla_motif_graph_ok(graph))
  graph
})

hla_inspector_nodes <- reactive({
  hlaInspectorNodes(hla_inspector_graph())
})

hla_inspector_network <- reactive({
  graph <- hla_inspector_graph()
  nodes <- hla_inspector_nodes()
  scope <- tryCatch(hla_scope_mode(), error = function(e) NULL)
  list(
    chain = tryCatch(hla_active_chain(), error = function(e) NULL),
    scope = switch(
      scope %||% "",
      all = "All cells",
      allele = "Allele carriers",
      pair = "Class I / II pair",
      NULL
    ),
    nodes = igraph::vcount(graph),
    edges = igraph::ecount(graph),
    clusters = hlaInspectorClusters(nodes)$clusters,
    observations = sum(nodes$clone_count, na.rm = TRUE),
    unit = hla_inspector_unit()
  )
})

hla_inspector_selection <- reactive({
  req(hla_inspector_is_open())
  hlaInspectorSelection(hla_inspector_nodes(), hla_selected_node_keys())
})

output[["hla_inspector_UI"]] <- renderUI({
  req(hla_inspector_is_open())
  unit <- hla_inspector_unit()
  htmltools::tagList(
    inspectorSafeCard(
      "network",
      "Network",
      hlaInspectorNetworkCard(hla_inspector_network()),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "clusters",
      "Motif clusters",
      hlaInspectorClustersCard(
        hlaInspectorClusters(hla_inspector_nodes()),
        unit
      ),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "selection",
      "Selection",
      hlaInspectorSelectionCard(hla_inspector_selection(), unit),
      quiet = TRUE
    )
  )
})
outputOptions(output, "hla_inspector_UI", suspendWhenHidden = TRUE)
