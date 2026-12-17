##----------------------------------------------------------------------------##
## Projection inspector: reactives. Each one waits for the panel to be open
## (input "overview_inspector_open", set by the browser), so a collapsed
## inspector reads nothing.
##----------------------------------------------------------------------------##

overview_inspector_is_open <- function() {
  isTRUE(input[["overview_inspector_open"]])
}

## The "% of cells" the plot draws: the browser clamps it to 10-100.
overview_inspector_percentage <- reactive({
  req(overview_inspector_is_open())
  percentage <- suppressWarnings(as.numeric(current_scatter_percentage()))
  if (length(percentage) != 1L || is.na(percentage)) {
    return(100)
  }
  max(10, min(100, percentage))
})

## Canonical rows of the cells the plot draws, before the legend hides any:
## the rows R sends, less those the browser filters or samples away itself
## (group filters and "% of cells" of a Viewer Pack frame).
overview_inspector_shown_rows <- reactive({
  req(overview_inspector_is_open())
  cells <- overview_projection_cells_to_show()
  keep <- rep(TRUE, length(cells))
  filters <- overview_projection_group_filters()
  if (!is.null(overview_projection_client_filters()) && length(filters)) {
    metadata <- viewerProjectionFirstFrameMetadata()
    metadata <- viewerProjectionSubsetRows(
      metadata,
      cells,
      intersect(names(filters), colnames(metadata))
    )
    keep <- keep & projectionInspectorFilterMask(metadata, filters)
  }
  if (isTRUE(overview_projection_client_percentage())) {
    keep <- keep &
      projectionInspectorPercentageMask(
        length(cells),
        overview_inspector_percentage()
      )
  }
  cells[keep]
})

overview_inspector_parameters <- reactive({
  req(overview_inspector_is_open())
  overview_projection_parameters_plot()
})

overview_inspector_color_variable <- reactive({
  overview_inspector_parameters()[["color_variable"]]
})

## The colour variable of every cell, in canonical order.
overview_inspector_color_values <- reactive({
  projectionInspectorColumn(
    viewerProjectionFirstFrameMetadata(),
    overview_inspector_color_variable()
  )
})

## The colours the plot gives the levels (overview_projection_data_to_plot).
overview_inspector_colors <- reactive({
  variable <- overview_inspector_color_variable()
  values <- overview_inspector_color_values()
  if (is.null(values) || is.numeric(values)) {
    return(NULL)
  }
  if (variable %in% getGroups()) {
    reactive_group_colors(variable)
  } else {
    assignColorsToGroups(viewerProjectionFirstFrameMetadata(), variable)
  }
})

overview_inspector_hidden_groups <- reactive({
  req(overview_inspector_is_open())
  request <- input[["overview_projection_hidden_groups"]]
  projectionInspectorHiddenGroups(
    request,
    is.list(request) &&
      viewerDatasetContextEqual(
        request[["dataset_context"]],
        viewer_loaded_dataset_context()
      )
  )
})

## Canonical rows of the cells the plot draws: for a categorical colour
## variable, less those of the groups the legend hides.
overview_inspector_visible_rows <- reactive({
  rows <- overview_inspector_shown_rows()
  values <- overview_inspector_color_values()
  hidden <- overview_inspector_hidden_groups()
  if (is.null(values) || is.numeric(values) || !length(hidden)) {
    return(rows)
  }
  rows[!projectionInspectorLabels(values[rows]) %in% hidden]
})

overview_inspector_groups <- reactive({
  values <- overview_inspector_color_values()
  req(!is.null(values))
  if (is.numeric(values)) {
    return(list(
      numeric = TRUE,
      summary = projectionInspectorNumericSummary(
        values[overview_inspector_shown_rows()]
      )
    ))
  }
  c(
    list(numeric = FALSE),
    projectionInspectorLevelCounts(
      values[overview_inspector_shown_rows()],
      hidden = overview_inspector_hidden_groups(),
      colors = overview_inspector_colors()
    )
  )
})

## The selection, over the cells the plot draws only.
overview_inspector_selection <- reactive({
  req(overview_inspector_is_open())
  selection <- overview_projection_selected_cells()
  if (!is.data.frame(selection) || !nrow(selection)) {
    return(NULL)
  }
  barcodes <- if (!"row" %in% colnames(selection)) {
    metadata <- viewerProjectionFirstFrameMetadata()
    as.character(
      metadata[["cell_barcode"]] %||% getMetaData()[["cell_barcode"]]
    )
  }
  projectionInspectorSelectionSummary(
    projectionInspectorSelectionRows(selection, barcodes),
    overview_inspector_visible_rows(),
    values = overview_inspector_color_values(),
    colors = overview_inspector_colors(),
    n_reported = nrow(selection)
  )
})

## What the plot shows: projection and axes, cells, appearance.
overview_inspector_view <- reactive({
  parameters <- overview_inspector_parameters()
  projection <- parameters[["projection"]]
  axes <- tryCatch(
    {
      coordinates <- if (is.null(viewerProjectionAsset(projection))) {
        viewerProjectionFirstFrameCoordinates(projection)
      } else {
        viewerProjectionFirstFrameCache()$projections[[projection]]
      }
      names <- colnames(coordinates)
      if (length(names) >= 2L) names[seq_len(min(3L, length(names)))]
    },
    error = function(e) NULL
  )
  appearance <- current_scatter_defaults()
  list(
    projection = projection,
    axes = axes,
    n_shown = length(overview_inspector_visible_rows()),
    n_total = nrow(viewerProjectionFirstFrameMetadata()),
    percentage = overview_inspector_percentage(),
    point_size = appearance$point_size,
    point_opacity = appearance$point_opacity,
    gpu = preferences[["use_webgl"]]
  )
})
