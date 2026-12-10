##----------------------------------------------------------------------------##
## Preview of a gene in the Gene or RGB channel lists of the Spatial page.
##
## The browser holds the expression of the gene plotted, not of the others in
## the list. Pointing at one asks for its values over the cells of the section
## shown (a sample of them, with their positions); cell_views.js draws the card
## from what comes back.
##----------------------------------------------------------------------------##
observeEvent(input[["spatial_gene_preview_request"]], {
  request <- input[["spatial_gene_preview_request"]]
  req(
    is.list(request),
    length(request[["gene"]]) == 1L,
    length(request[["section"]]) == 1L,
    length(request[["key"]]) == 1L
  )
  gene <- as.character(request[["gene"]])
  section <- as.character(request[["section"]])
  req(gene %in% getGeneNames(), section %in% availableSpatial())
  coordinates <- tryCatch(
    spatial_grid_section_xy(section),
    error = function(error) NULL
  )
  rows <- tryCatch(
    spatial_grid_section_index(section),
    error = function(error) NULL
  )
  req(is.data.frame(coordinates), length(rows) == nrow(coordinates))
  value <- tryCatch(
    viewerExpressionRow(data_set(), rows, gene),
    error = function(error) NULL
  )
  sampled <- spatial_gene_preview_sample(coordinates, value)
  req(!is.null(sampled))
  session$sendCustomMessage(
    "spatial_gene_preview",
    c(
      list(
        gene = gene,
        section = section,
        key = as.character(request[["key"]]),
        dataset_context = viewer_loaded_dataset_context()
      ),
      sampled
    )
  )
})
