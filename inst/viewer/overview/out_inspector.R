##----------------------------------------------------------------------------##
## Projection inspector: the groups of the colour variable, the selection and
## the view, as collapsible cards (blocks of core/inspector_cards.R). Built only
## while the panel is open; a card whose data is not ready yet is left out.
##----------------------------------------------------------------------------##

output[["overview_inspector_UI"]] <- renderUI({
  req(overview_inspector_is_open())
  variable <- overview_inspector_color_variable()
  htmltools::tagList(
    inspectorSafeCard(
      "groups",
      "Groups",
      projectionInspectorGroupsCard(overview_inspector_groups(), variable),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "selection",
      "Selection",
      projectionInspectorSelectionCard(
        overview_inspector_selection(),
        variable,
        actions = inspectorSelectionActions(
          "overview_projection",
          variable,
          inspectorSelectionTopLevel(overview_inspector_selection())
        )
      ),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "view",
      "View",
      projectionInspectorViewCard(overview_inspector_view()),
      quiet = TRUE
    )
  )
})
outputOptions(output, "overview_inspector_UI", suspendWhenHidden = TRUE)
