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
  rows <- integer()
  for (section in sections) {
    section_rows <- tryCatch(
      spatial_grid_section_index(section),
      error = function(error) NULL
    )
    if (!length(section_rows)) {
      next
    }
    section_rows <- as.integer(section_rows)
    if (length(section_rows) > per_section) {
      section_rows <- section_rows[unique(round(seq(
        1,
        length(section_rows),
        length.out = per_section
      )))]
    }
    rows <- c(
      rows,
      section_rows[
        !is.na(section_rows) &
          section_rows >= 1L &
          section_rows <= nrow(coordinates)
      ]
    )
  }
  ## One read for every section's sample, not one for each of them.
  value <- tryCatch(
    viewerExpressionRow(data_set(), rows, gene),
    error = function(error) NULL
  )
  if (!length(rows) || length(value) != length(rows)) {
    return(NULL)
  }
  spatial_gene_preview_sample(
    data.frame(
      x = as.numeric(coordinates[rows, 1L]),
      y = as.numeric(coordinates[rows, 2L])
    ),
    as.numeric(value),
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
    beside <- spatial_gene_preview_embedding(embedding, chosen, gene)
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
