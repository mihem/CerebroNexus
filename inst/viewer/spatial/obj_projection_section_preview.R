##----------------------------------------------------------------------------##
## Preview of a section that is not chosen yet.
##
## The browser holds the cells of the sections shown, so a section still to be
## chosen has no points there. Pointing at it in the Sections list asks for a
## small sample of its positions (cell_views.js draws the card with it).
##----------------------------------------------------------------------------##
observeEvent(input[["spatial_section_preview_request"]], {
  request <- input[["spatial_section_preview_request"]]
  req(
    is.list(request),
    length(request[["section"]]) == 1L,
    length(request[["key"]]) == 1L
  )
  section <- as.character(request[["section"]])
  req(section %in% availableSpatial())
  points <- spatial_section_preview_points(
    tryCatch(spatial_grid_section_xy(section), error = function(error) NULL)
  )
  req(!is.null(points))
  session$sendCustomMessage(
    "spatial_section_preview",
    list(
      section = section,
      key = as.character(request[["key"]]),
      dataset_context = viewer_loaded_dataset_context(),
      x = points$x,
      y = points$y
    )
  )
})
