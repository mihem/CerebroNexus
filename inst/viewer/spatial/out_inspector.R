##----------------------------------------------------------------------------##
## Spatial inspector: the groups of the colour variable, the selection and the
## section, as collapsible cards (blocks of core/inspector_cards.R and
## core/inspector_groups.R). Built only while the panel is open; a card whose
## data is not ready yet is left out.
##----------------------------------------------------------------------------##

output[["spatial_inspector_UI"]] <- renderUI({
  req(spatial_inspector_is_open())
  parameters <- spatial_inspector_parameters()
  plot_type <- parameters[["plot_type"]]
  variable <- if (identical(plot_type, "ImageDimPlot")) {
    parameters[["color_variable"]]
  }
  htmltools::tagList(
    if (plot_type %in% SPATIAL_INSPECTOR_GENE_TYPES) {
      inspectorSafeCard(
        "groups",
        "Groups",
        spatialInspectorGeneCard(plot_type, spatial_inspector_genes()),
        quiet = TRUE
      )
    } else {
      inspectorSafeCard(
        "groups",
        "Groups",
        projectionInspectorGroupsCard(spatial_inspector_groups(), variable),
        quiet = TRUE
      )
    },
    inspectorSafeCard(
      "selection",
      "Selection",
      projectionInspectorSelectionCard(
        spatial_inspector_selection(),
        variable,
        actions = inspectorSelectionActions(
          "spatial_projection",
          variable,
          inspectorSelectionTopLevel(spatial_inspector_selection())
        )
      ),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "section",
      "Section",
      spatialInspectorSectionCard(spatial_inspector_view()),
      quiet = TRUE
    )
  )
})
outputOptions(output, "spatial_inspector_UI", suspendWhenHidden = TRUE)
