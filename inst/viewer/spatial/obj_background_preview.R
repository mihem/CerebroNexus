##----------------------------------------------------------------------------##
## Preview of a picture in the Spatial grid's Background images list.
##
## The grid frame carries only the picture each section shows, so a picture
## not chosen is not in the browser. Pointing at one asks for it here, once per
## picture; the answer is the picture's URL, which cell_views.js draws on the
## preview card.
##----------------------------------------------------------------------------##
observeEvent(input[["spatial_background_preview_request"]], {
  request <- input[["spatial_background_preview_request"]]
  req(
    is.list(request),
    length(request[["token"]]) == 1L,
    length(request[["section"]]) == 1L,
    length(request[["key"]]) == 1L
  )
  token <- as.character(request[["token"]])
  section <- as.character(request[["section"]])
  sections <- availableSpatial()
  req(section %in% sections)
  pick <- spatial_grid_background_picks(token, sections)[[section]]
  req(!is.null(pick))
  options <- if (exists("Cerebro.options")) Cerebro.options else NULL
  configured <- tryCatch(
    spatial_grid_section_background(
      options,
      viewer_current_dataset_key(),
      section,
      spatial_grid_section_record(section),
      pick = pick
    ),
    error = function(error) NULL
  )
  coordinates <- tryCatch(
    spatial_grid_section_xy(section),
    error = function(error) NULL
  )
  req(!is.null(configured), is.data.frame(coordinates))
  image <- spatial_panel_background(
    configured,
    coordinates,
    if (!is.null(options)) options[["cerebro_root"]]
  )
  req(
    is.character(image$background_image),
    length(image$background_image) == 1L
  )
  session$sendCustomMessage(
    "spatial_background_preview",
    list(
      token = token,
      key = as.character(request[["key"]]),
      uri = image$background_image,
      dataset_context = viewer_loaded_dataset_context()
    )
  )
})
