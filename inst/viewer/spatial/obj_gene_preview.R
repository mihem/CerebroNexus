##----------------------------------------------------------------------------##
## Preview of a gene in the Gene or RGB channel lists of the Spatial page.
##
## The browser holds the expression of the gene plotted, not of the others in
## the list. Pointing at one asks for its values over the cells of the section
## shown (a sample of them, with their positions) and, when the page shows an
## embedding beside the sections, over a sample of the cells of every section
## chosen, placed by the embedding; cell_views.js draws the card from what
## comes back, the two on one colour scale.
##----------------------------------------------------------------------------##
## The gene over a sample of the cells of `sections`, at the embedding's
## positions: NULL when the embedding or the values are not there.
spatial_gene_preview_embedding <- function(embedding, sections, gene) {
  coordinates <- tryCatch(getProjection(embedding), error = function(e) NULL)
  if (!(is.data.frame(coordinates) || is.matrix(coordinates))) {
    return(NULL)
  }
  per_section <- max(50L, as.integer(6000L %/% max(1L, length(sections))))
  x <- y <- value <- numeric()
  for (section in sections) {
    rows <- tryCatch(
      spatial_grid_section_index(section),
      error = function(error) NULL
    )
    if (!length(rows)) {
      next
    }
    rows <- as.integer(rows)
    if (length(rows) > per_section) {
      rows <- rows[unique(round(seq(
        1,
        length(rows),
        length.out = per_section
      )))]
    }
    rows <- rows[!is.na(rows) & rows >= 1L & rows <= nrow(coordinates)]
    part <- tryCatch(
      viewerExpressionRow(data_set(), rows, gene),
      error = function(error) NULL
    )
    if (!length(rows) || length(part) != length(rows)) {
      next
    }
    x <- c(x, as.numeric(coordinates[rows, 1L]))
    y <- c(y, as.numeric(coordinates[rows, 2L]))
    value <- c(value, as.numeric(part))
  }
  spatial_gene_preview_sample(
    data.frame(x = x, y = y),
    value,
    max = 100000L
  )
}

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
  ## The embedding the page shows beside the sections (none for one section).
  embedding <- as.character(request[["embedding"]] %||% "")
  chosen <- intersect(
    as.character(unlist(request[["sections"]])),
    availableSpatial()
  )
  beside <- NULL
  if (
    length(embedding) == 1L &&
      embedding %in% availableProjections() &&
      length(chosen) > 1L
  ) {
    beside <- spatial_gene_preview_embedding(
      embedding,
      utils::head(chosen, 6L),
      gene
    )
  }
  if (!is.null(beside)) {
    top <- max(sampled$max, beside$max)
    sampled$max <- top
    beside$max <- top
    beside$label <- embedding
  }
  session$sendCustomMessage(
    "spatial_gene_preview",
    c(
      list(
        gene = gene,
        section = section,
        key = as.character(request[["key"]]),
        dataset_context = viewer_loaded_dataset_context()
      ),
      sampled,
      if (!is.null(beside)) list(embedding = beside)
    )
  )
})
