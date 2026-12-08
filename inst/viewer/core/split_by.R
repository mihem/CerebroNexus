##----------------------------------------------------------------------------##
## "Split by": one panel per level of a categorical metadata column.
##
## The browser cuts the frame it already holds into panels (cell_views.js,
## applySplitSpaces()), so only the codes of the split column travel: as the
## Viewer Pack's metadata resource when the frame is the canonical cell order,
## else as a compact integer vector.
##----------------------------------------------------------------------------##
viewer_split_none <- "__none__"
viewer_split_max_panels <- 12L
viewer_split_max_levels <- 500L

viewerSplitLevelCount <- function(values) {
  if (is.factor(values)) {
    nlevels(values)
  } else if (is.character(values)) {
    length(unique(values[!is.na(values) & nzchar(values)]))
  } else {
    length(unique(values[!is.na(values)]))
  }
}

## The columns a frame can be split by: categorical columns with 2 to 500
## levels that are not one value per cell. Registered groups come first.
viewerSplitByChoices <- function(metadata, groups = character()) {
  choices <- c("None" = viewer_split_none)
  columns <- setdiff(colnames(metadata), "cell_barcode")
  n_cells <- nrow(metadata)
  eligible <- vapply(
    columns,
    function(name) {
      values <- metadata[[name]]
      if (!(is.factor(values) || is.character(values) || is.logical(values))) {
        return(FALSE)
      }
      n_levels <- viewerSplitLevelCount(values)
      n_levels >= 2L &&
        n_levels <= viewer_split_max_levels &&
        n_levels < n_cells
    },
    logical(1)
  )
  columns <- columns[eligible]
  groups <- as.character(groups)
  columns <- c(intersect(groups, columns), setdiff(columns, groups))
  c(choices, stats::setNames(columns, columns))
}

viewerSplitByInput <- function(
  input_id,
  choices,
  selected = viewer_split_none
) {
  shiny::selectInput(
    input_id,
    label = "Split by",
    choices = choices,
    selected = selected
  )
}

## Columns and Sync zoom controls shown alongside Split by when a split is
## active. Handled purely client-side by cell_views.js (zero R round trip).
viewerSplitLayoutControls <- function(
  view_id,
  split_input_id,
  condition = NULL,
  columns_selected = "auto",
  sync_zoom_default = TRUE
) {
  if (is.null(condition)) {
    condition <- paste0(
      "input.",
      split_input_id,
      " && input.",
      split_input_id,
      " !== '",
      viewer_split_none,
      "'"
    )
  }
  shiny::conditionalPanel(
    condition = condition,
    shiny::div(
      class = "spatial-grid-controls",
      cerebroColumnsInput(
        paste0(view_id, "_split_columns"),
        most = 8L,
        selected = columns_selected
      ),
      shiny::div(
        class = "cerebro-groups-switches",
        title = "Zoom and pan every split panel together",
        shinyWidgets::materialSwitch(
          inputId = paste0(view_id, "_split_sync_zoom"),
          label = "Sync zoom",
          value = isTRUE(sync_zoom_default),
          status = "primary",
          inline = TRUE
        )
      )
    )
  )
}

viewerSplitSafeNotify <- function(message, id, type = "warning") {
  if (is.null(shiny::getDefaultReactiveDomain())) {
    return(invisible(NULL))
  }
  tryCatch(
    {
      if (is.null(message)) {
        shiny::removeNotification(id = id)
      } else {
        shiny::showNotification(message, id = id, type = type)
      }
    },
    error = function(e) NULL
  )
}

viewerSplitNotifyLimit <- function(
  id,
  n_levels,
  max_panels = viewer_split_max_panels,
  n_series = 1L
) {
  n_levels <- as.integer(n_levels %||% 0L)
  n_series <- max(1L, as.integer(n_series %||% 1L))
  max_panels <- as.integer(max_panels %||% viewer_split_max_panels)
  if (n_levels > 0L && n_levels * n_series > max_panels) {
    msg <- if (n_series > 1L) {
      paste0(
        "Split by shows ",
        max_panels,
        " panels at most; reduce the genes/channels or filter the groups."
      )
    } else {
      paste0(
        "Split by shows the first ",
        max_panels,
        " of ",
        n_levels,
        " groups. Use Group filters in Settings to choose specific groups."
      )
    }
    viewerSplitSafeNotify(msg, id = id, type = "warning")
  } else {
    viewerSplitSafeNotify(NULL, id = id)
  }
}

viewerSplitNotify3D <- function(id, raw_split_by, n_dimensions) {
  active <- is.character(raw_split_by) &&
    length(raw_split_by) == 1L &&
    !is.na(raw_split_by) &&
    nzchar(raw_split_by) &&
    !identical(raw_split_by, viewer_split_none)
  if (active && !identical(as.integer(n_dimensions), 2L)) {
    viewerSplitSafeNotify(
      "Split by is only supported for 2D projections.",
      id = id,
      type = "message"
    )
  } else {
    viewerSplitSafeNotify(NULL, id = id)
  }
}

## `split_by` as it may be used: a column of `choices`, else NULL.
viewerSplitByValue <- function(split_by, choices) {
  if (
    !is.character(split_by) ||
      length(split_by) != 1L ||
      is.na(split_by) ||
      identical(split_by, viewer_split_none) ||
      !split_by %in% choices
  ) {
    return(NULL)
  }
  split_by
}

## The `split` entry of a frame. `codes_asset` is the Viewer Pack's metadata
## codes resource of the column when the frame holds every cell in canonical
## order, else NULL and the codes of `cell_indices` are sent. Missing and empty
## values are not a level: the browser shows them in a last "N/A" panel.
## `frame_order` (the frame's selection keys, flattened) gives the rows of
## `cell_indices` in the order the frame lists its cells: a categorical frame
## lists them by colour level. The codes follow it, so the browser reads them
## by position.
viewerSplitPayload <- function(
  split_by,
  metadata,
  cell_indices,
  codes_asset = NULL,
  max_panels = viewer_split_max_panels,
  frame_order = NULL
) {
  if (is.null(split_by) || !split_by %in% colnames(metadata)) {
    return(NULL)
  }
  if (is.list(codes_asset) && length(codes_asset$levels)) {
    return(list(
      column = split_by,
      levels = I(as.character(codes_asset$levels)),
      resource = codes_asset,
      max_panels = as.integer(max_panels)
    ))
  }
  values <- metadata[[split_by]][cell_indices]
  if (is.logical(values)) {
    values <- as.character(values)
  }
  if (is.character(values)) {
    values[!nzchar(values)] <- NA_character_
  }
  values <- if (is.factor(values)) {
    droplevels(values)
  } else {
    factor(values, levels = sort(unique(values[!is.na(values)])))
  }
  codes <- as.integer(values) - 1L
  codes[is.na(codes)] <- -1L
  if (length(frame_order) == length(codes)) {
    codes <- codes[as.integer(frame_order)]
  }
  list(
    column = split_by,
    levels = I(levels(values)),
    codes = I(codes),
    max_panels = as.integer(max_panels)
  )
}
