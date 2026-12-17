##----------------------------------------------------------------------------##
## Spatial inspector: reactives. Each one waits for the panel to be open
## (input "spatial_inspector_open", set by the browser), so a collapsed
## inspector reads nothing.
##----------------------------------------------------------------------------##

spatial_inspector_is_open <- function() {
  isTRUE(input[["spatial_inspector_open"]])
}

spatial_inspector_parameters <- reactive({
  req(spatial_inspector_is_open())
  spatial_projection_parameters_plot()
})

## Canonical rows of the cells the plot draws, before the legend hides any:
## the rows R sends, less those of the group filters the browser applies
## itself to a Viewer Pack frame.
spatial_inspector_shown_rows <- reactive({
  req(spatial_inspector_is_open())
  cells <- c(spatial_projection_cells_to_show())
  filters <- spatial_projection_group_filters()
  if (!is.null(spatial_projection_client_filters()) && length(filters)) {
    metadata <- viewerProjectionSubsetRows(
      viewerProjectionFirstFrameMetadata(),
      cells,
      intersect(names(filters), colnames(viewerProjectionFirstFrameMetadata()))
    )
    cells <- cells[projectionInspectorFilterMask(metadata, filters)]
  }
  cells
})

## The colour variable of every cell, in canonical order; NULL while the
## cells are coloured by gene expression.
spatial_inspector_color_values <- reactive({
  parameters <- spatial_inspector_parameters()
  if (!identical(parameters[["plot_type"]], "ImageDimPlot")) {
    return(NULL)
  }
  projectionInspectorColumn(
    viewerProjectionFirstFrameMetadata(),
    parameters[["color_variable"]]
  )
})

spatial_inspector_colors <- reactive({
  values <- spatial_inspector_color_values()
  if (is.null(values) || is.numeric(values)) {
    return(NULL)
  }
  variable <- spatial_inspector_parameters()[["color_variable"]]
  tryCatch(
    if (variable %in% getGroups()) {
      reactive_group_colors(variable)
    } else {
      assignColorsToGroups(viewerProjectionFirstFrameMetadata(), variable)
    },
    error = function(e) NULL
  )
})

spatial_inspector_hidden_groups <- reactive({
  req(spatial_inspector_is_open())
  request <- input[["spatial_projection_hidden_groups"]]
  projectionInspectorHiddenGroups(
    request,
    is.list(request) &&
      viewerDatasetContextEqual(
        request[["dataset_context"]],
        viewer_loaded_dataset_context()
      )
  )
})

## The cells the plot draws: for a categorical colour variable, less those of
## the groups the legend hides.
spatial_inspector_visible_rows <- reactive({
  rows <- spatial_inspector_shown_rows()
  values <- spatial_inspector_color_values()
  hidden <- spatial_inspector_hidden_groups()
  if (is.null(values) || is.numeric(values) || !length(hidden)) {
    return(rows)
  }
  rows[!projectionInspectorLabels(values[rows]) %in% hidden]
})

spatial_inspector_groups <- reactive({
  values <- spatial_inspector_color_values()
  req(!is.null(values))
  if (is.numeric(values)) {
    return(list(
      numeric = TRUE,
      summary = projectionInspectorNumericSummary(
        values[spatial_inspector_shown_rows()]
      )
    ))
  }
  c(
    list(numeric = FALSE),
    projectionInspectorLevelCounts(
      values[spatial_inspector_shown_rows()],
      hidden = spatial_inspector_hidden_groups(),
      colors = spatial_inspector_colors()
    )
  )
})

## The genes the cells are coloured by, for the gene plot types.
spatial_inspector_genes <- reactive({
  parameters <- spatial_inspector_parameters()
  genes <- if (identical(parameters[["plot_type"]], "ImageFeaturePlot")) {
    parameters[["feature_to_display"]]
  } else {
    c(
      parameters[["coexpr_r"]],
      parameters[["coexpr_g"]],
      parameters[["coexpr_b"]]
    )
  }
  genes <- as.character(unlist(genes, use.names = FALSE))
  unique(genes[!is.na(genes) & nzchar(genes)])
})

## The selection, over the cells the plot draws only.
spatial_inspector_selection <- reactive({
  req(spatial_inspector_is_open())
  selection <- spatial_projection_selected_cells()
  if (!is.data.frame(selection) || !nrow(selection)) {
    return(NULL)
  }
  barcodes <- if (!"row" %in% colnames(selection)) {
    as.character(
      viewerProjectionFirstFrameMetadata()[["cell_barcode"]] %||%
        getMetaData()[["cell_barcode"]]
    )
  }
  projectionInspectorSelectionSummary(
    projectionInspectorSelectionRows(selection, barcodes),
    spatial_inspector_visible_rows(),
    values = spatial_inspector_color_values(),
    colors = spatial_inspector_colors(),
    n_reported = nrow(selection)
  )
})

spatial_inspector_view <- reactive({
  parameters <- spatial_inspector_parameters()
  sections <- parameters[["grid_sections"]]
  if (!length(sections)) {
    sections <- parameters[["projection"]]
  }
  roi <- switch(
    parameters[["roi_mode"]] %||% "all",
    single = as.character(parameters[["roi_selection"]]),
    separate = "Each region apart",
    NULL
  )
  sample <- if (!length(parameters[["grid_sections"]])) {
    tryCatch(
      as.character(spatial_projection_selected_sample()),
      error = function(e) NULL
    )
  }
  background <- parameters[["background_image"]]
  list(
    sections = sections,
    sample = if (length(sample) == 1L) sample,
    roi = roi,
    plot_type = parameters[["plot_type"]],
    n_shown = length(spatial_inspector_visible_rows()),
    n_total = nrow(viewerProjectionFirstFrameMetadata()),
    image = if (
      length(background) == 1L &&
        !is.na(background) &&
        nzchar(background) &&
        !identical(background, "none")
    ) {
      "Shown"
    } else {
      "None"
    }
  )
})
