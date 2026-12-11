##----------------------------------------------------------------------------##
## Preview of a gene in the Gene(s) list.
##
## The browser holds the expression of the genes plotted, not of the others in
## the list. Pointing at one asks for its values over the plotted cells (as
## the plot gets them, the row cache included); cell_views.js draws the card
## from the sample that comes back.
##----------------------------------------------------------------------------##
observeEvent(input[["expression_gene_preview_request"]], {
  request <- input[["expression_gene_preview_request"]]
  req(
    is.list(request),
    length(request[["gene"]]) == 1L,
    length(request[["key"]]) == 1L
  )
  gene <- as.character(request[["gene"]])
  req(gene %in% getGeneNames())
  cells <- tryCatch(
    expression_projection_cells_to_show(),
    error = function(error) NULL
  )
  req(length(cells) > 0L)
  value <- tryCatch(
    expressionProjectionCachedRow(data_set(), cells, gene),
    error = function(error) NULL
  )
  sampled <- expression_gene_preview_sample(value)
  req(!is.null(sampled), identical(sampled$n, length(cells)))
  session$sendCustomMessage(
    "expression_gene_preview",
    c(
      list(
        gene = gene,
        key = as.character(request[["key"]]),
        dataset_context = viewer_loaded_dataset_context()
      ),
      sampled
    )
  )
})
