##----------------------------------------------------------------------------##
## Layout of the UI elements.
##----------------------------------------------------------------------------##
overviewProjectionUI <- function() {
  tagList(
    fluidRow(
      class = "cerebro-viz-row cerebro-viz-top-layout",
      column(
        width = 12,
        offset = 0,
        class = "cerebro-viz-toolbar-col",
        ## One bar above the plot (custom.css, .cn-page-bar): the title and
        ## its info, the main controls as pills, then the layout switch and
        ## the actions. The page's one-line description is in the info.
        div(
          class = "cn-page-bar",
          cerebroVizPageHeader(
            "Projection",
            "overview_projection_info",
            "Explore cells in dimensional-reduction space and colour them by registered groups."
          ),
          div(
            class = "cerebro-viz-toolbar",
            div(
              class = "cerebro-viz-primary",
              uiOutput("overview_projection_main_parameters_UI")
            ),
            cerebroToolbarActions(
              cerebroSettingsButton(
                "overview_projection_more_button",
                "overview_projection_more"
              ),
              cerebroShareButton("overview_projection")
            ),
            cerebroSettingsDrawer(
              "overview_projection_more",
              cerebroSettingsSection(
                "Appearance",
                tagList(
                  uiOutput("overview_projection_additional_parameters_UI"),
                  uiOutput("overview_projection_show_group_label_UI"),
                  uiOutput("overview_projection_point_border_UI"),
                  uiOutput("overview_projection_keep_square_UI")
                ),
                cerebroInfoButton(
                  "overview_projection_additional_parameters_info"
                )
              ),
              cerebroSettingsSection(
                "Data",
                uiOutput("overview_projection_data_parameters_UI")
              ),
              cerebroSettingsSection(
                "Group filters",
                uiOutput("overview_projection_group_filters_UI"),
                cerebroInfoButton("overview_projection_group_filters_info")
              )
            )
          )
        )
      ),
      ## plot
      column(
        width = 12,
        offset = 0,
        class = "cerebro-viz-col",
        ## The plot, and beside it the projection inspector: collapsed to its
        ## toggle by default (cerebroInspectorLayout, out_inspector.R).
        cerebroInspectorLayout(
          "overview_inspector",
          title = "Projection inspector",
          main = tagList(
            cerebroCellViewOutput("overview_projection", card = TRUE),
            ## The selection status floats over the bottom of the plot: a
            ## quiet hint before a selection, the selection and its actions
            ## after (custom.css, .cn-plot-actionbar).
            div(
              class = "cn-plot-actionbar",
              cerebroSelectionStatus(
                "overview_projection",
                "overview_number_of_selected_cells",
                portable = FALSE
              )
            )
          )
        )
      )
    )
  )
}
