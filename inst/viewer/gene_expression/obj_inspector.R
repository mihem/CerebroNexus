##----------------------------------------------------------------------------##
## Expression inspector: reactives. Each one waits for the panel to be open
## (input "expression_inspector_open", set by the browser), so a collapsed
## inspector reads nothing.
##----------------------------------------------------------------------------##

expression_inspector_cell_cap <- 20000L

expression_inspector_is_open <- function() {
  isTRUE(input[["expression_inspector_open"]])
}

## The genes the chips offer: the R/G/B genes in RGB mode, else the selected
## genes the data set has; plus the selected genes it lacks.
expression_inspector_genes <- reactive({
  req(expression_inspector_is_open())
  selected <- expression_selected_genes()
  present <- as.character(selected[["genes_to_display_present"]])
  if (identical(expression_projection_display_mode(), "rgb")) {
    rgb <- unlist(selected[["rgb_genes"]], use.names = FALSE)
    rgb <- as.character(rgb[!is.na(rgb) & nzchar(rgb)])
    present <- rgb[rgb %in% present]
  }
  list(
    present = unique(present),
    missing = unique(as.character(selected[["genes_to_display_missing"]]))
  )
})

## The inspected gene: the chip clicked when it is still offered, else the
## first gene offered; NULL without one.
expression_inspector_gene <- reactive({
  present <- expression_inspector_genes()$present
  if (!length(present)) {
    return(NULL)
  }
  chosen <- input[["expression_inspector_gene"]]
  if (length(chosen) == 1L && chosen %in% present) chosen else present[[1L]]
})

## The cells shown (after browser-side group filters), sampled to the cap.
expression_inspector_cells <- reactive({
  req(expression_inspector_is_open())
  cells <- expression_projection_cells_to_show()
  rows <- expression_projection_shown_rows()
  if (!is.null(rows)) {
    cells <- cells[rows]
  }
  inspectorSampleCells(cells, cap = expression_inspector_cell_cap)
})

expression_inspector_values <- reactive({
  gene <- expression_inspector_gene()
  req(gene)
  sample <- expression_inspector_cells()
  req(length(sample$cells) > 0L)
  values <- viewerExpressionValues(data_set(), sample$cells, gene)[[gene]]
  req(length(values) == length(sample$cells))
  values
})

## The value of grouping `group` for each sampled cell.
expression_inspector_group_values <- function(group) {
  metadata <- viewerProjectionFirstFrameMetadata()
  req(!is.null(group), group %in% colnames(metadata))
  metadata[[group]][expression_inspector_cells()$cells]
}

expression_inspector_cluster_group <- reactive({
  req(expression_inspector_is_open())
  groups <- as.character(getGroups())
  chosen <- input[["expression_inspector_cluster_group"]]
  if (length(chosen) == 1L && chosen %in% groups) {
    chosen
  } else {
    inspectorClusterGroupDefault(groups)
  }
})

expression_inspector_sample_group <- reactive({
  req(expression_inspector_is_open())
  groups <- as.character(getGroups())
  chosen <- input[["expression_inspector_sample_group"]]
  if (length(chosen) == 1L && chosen %in% groups) {
    chosen
  } else {
    inspectorSampleGroupDefault(groups)
  }
})

expression_inspector_by_cluster <- reactive({
  group <- expression_inspector_cluster_group()
  req(group)
  inspectorByGroup(
    expression_inspector_values(),
    expression_inspector_group_values(group)
  )
})

expression_inspector_by_sample <- reactive({
  group <- expression_inspector_sample_group()
  req(group)
  values <- expression_inspector_values()
  groups <- expression_inspector_group_values(group)
  list(
    table = inspectorByGroup(values, groups),
    p = inspectorKruskal(values, groups)
  )
})

## The best saved marker row of the gene, from the first marker method.
expression_inspector_marker_hit <- reactive({
  gene <- expression_inspector_gene()
  req(gene)
  method <- tryCatch(getMethodsForMarkerGenes(), error = function(e) NULL)
  if (!length(method)) {
    return(NULL)
  }
  method <- method[[1L]]
  groupings <- tryCatch(
    getGroupsWithMarkerGenes(method),
    error = function(e) NULL
  )
  tables <- stats::setNames(
    lapply(groupings, function(grouping) {
      tryCatch(getMarkerGenes(method, grouping), error = function(e) NULL)
    }),
    groupings
  )
  inspectorMarkerHit(tables, gene, method = method)
})

## Biotype from the organism's gene ID table, when the data set names one.
expression_inspector_biotype <- reactive({
  gene <- expression_inspector_gene()
  req(gene)
  organism <- tryCatch(getExperiment()$organism, error = function(e) NULL)
  if (length(organism) != 1L || is.na(organism)) {
    return(NULL)
  }
  organism <- switch(
    tolower(organism),
    hg = ,
    human = "human",
    mm = ,
    mouse = "mouse",
    NULL
  )
  if (is.null(organism)) {
    return(NULL)
  }
  table <- tryCatch(viewerGeneIdTable(organism), error = function(e) NULL)
  inspectorGeneBiotype(table, gene)
})

## Co-expression candidates: the most expressed genes the data set stores for
## its first grouping with results; without them, the top expressed selected
## genes (the candidates of "Expression levels by gene"). One more than shown,
## so 50 remain once the inspected gene is left out; independent of that gene,
## so switching chips does not read the candidates again.
expression_inspector_coexpression_n <- 50L

expression_inspector_candidates <- reactive({
  req(expression_inspector_is_open())
  groupings <- tryCatch(
    as.character(getGroupsWithMostExpressedGenes()),
    error = function(e) character()
  )
  available <- if (length(groupings)) {
    tryCatch(as.character(getGeneNames()), error = function(e) NULL)
  }
  for (grouping in groupings) {
    stored <- tryCatch(
      viewerGetMostExpressedGenes(grouping),
      error = function(e) NULL
    )
    genes <- inspectorTopStoredGenes(
      stored,
      n = expression_inspector_coexpression_n + 1L,
      available = available
    )
    if (length(genes)) {
      return(list(genes = genes, source = "dataset", grouping = grouping))
    }
  }
  selected <- as.character(
    expression_selected_genes()[["genes_to_display_present"]]
  )
  genes <- tryCatch(
    as.character(expressionTopGeneMeans(data_set(), selected)$gene),
    error = function(e) character()
  )
  list(genes = genes, source = "selected", grouping = NULL)
})

## The candidates' expression in the sampled cells: read once per candidate
## list and cell set.
expression_inspector_candidate_values <- reactive({
  genes <- expression_inspector_candidates()$genes
  if (!length(genes)) {
    return(list())
  }
  values <- viewerExpressionValues(
    data_set(),
    expression_inspector_cells()$cells,
    genes
  )
  values[intersect(genes, names(values))]
})

## Spearman r of the inspected gene with the candidates but itself.
expression_inspector_coexpression <- reactive({
  gene <- expression_inspector_gene()
  req(gene)
  candidates <- expression_inspector_candidates()
  values <- expression_inspector_candidate_values()
  pool <- utils::head(
    setdiff(names(values), gene),
    expression_inspector_coexpression_n
  )
  c(
    list(
      table = inspectorCoexpression(
        expression_inspector_values(),
        values[pool]
      ),
      n = length(pool)
    ),
    candidates[c("source", "grouping")]
  )
})
