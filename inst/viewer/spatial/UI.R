##----------------------------------------------------------------------------##
## Tab: Spatial
##----------------------------------------------------------------------------##
## Drawing and image placement live in the app-wide cell-view engine. Spatial
## keeps only its page-specific scroll indicator (viewer_spatial_page_script,
## made in shiny_UI.R).

tab_spatial <- tabItem(
  tabName = "spatial",
  ## necessary to ensure alignment of table headers and content
  shinyjs::inlineCSS(
    "
    #spatial_details_selected_cells_table .table th {
      text-align: center;
    }
    #spatial_details_selected_cells_table .dt-middle {
      vertical-align: middle;
    }

    "
  ),
  viewer_spatial_page_script,

  fluidRow(
    class = "cerebro-viz-row cerebro-viz-top-layout",
    column(
      width = 12,
      offset = 0,
      class = "cerebro-viz-toolbar-col",
      div(
        class = "cn-page-bar",
        cerebroVizPageHeader(
          "Spatial",
          "spatial_projection_info",
          "Explore spatial organization, expression, and tissue context."
        ),
        div(
          class = "cerebro-viz-toolbar",
          div(
            class = "cerebro-viz-primary",
            ## Sample, FOV and ROI first, rendered beside (not inside) the main
            ## controls so that both arrive with the first output flush.
            uiOutput("spatial_projection_scene_UI"),
            uiOutput("spatial_projection_main_parameters_UI"),
            div(
              class = "cerebro-spatial-background-row",
              ## A grid panel shows its own section's image (func_spatial_helpers.R).
              conditionalPanel(
                condition = "!(input.spatial_projection_sections && input.spatial_projection_sections.length > 1)",
                uiOutput("spatial_projection_background_selector_UI")
              ),
              ## The grid chooses one picture per section, grouped by section.
              conditionalPanel(
                condition = "input.spatial_projection_sections && input.spatial_projection_sections.length > 1",
                uiOutput("spatial_projection_grid_background_UI")
              ),
              cerebroToolbarActions(
                cerebroSettingsButton(
                  "spatial_projection_more_button",
                  "spatial_projection_more"
                ),
                cerebroShareButton("spatial_projection")
              )
            )
          ),
          cerebroSettingsDrawer(
            "spatial_projection_more",
            cerebroSettingsSection(
              "Appearance",
              tagList(
                uiOutput("spatial_projection_scatter_parameters_UI"),
                uiOutput("spatial_projection_show_group_label_UI"),
                uiOutput("spatial_projection_show_region_outline_UI"),
                uiOutput("spatial_projection_point_border_UI"),
                uiOutput("spatial_projection_picture_outline_UI"),
                uiOutput("spatial_projection_keep_square_UI")
              ),
              cerebroInfoButton(
                "spatial_projection_additional_parameters_info"
              )
            ),
            cerebroSettingsSection(
              "Data",
              uiOutput("spatial_projection_data_parameters_UI")
            ),
            ## The image is chosen in the toolbar; this adjusts the one on screen,
            ## in the browser, like the same section of Linked views.
            shiny::tagAppendAttributes(
              cerebroSettingsSection(
                "Background image",
                viewerBackgroundImageEditor(
                  "sp",
                  div(
                    id = "spatial_projection_image_ui",
                    viewerBackgroundImageBar(
                      "sp",
                      list(),
                      NULL,
                      copy_preset = TRUE
                    )
                  ),
                  image_select = FALSE,
                  page_scope = TRUE
                )
              ),
              style = "display:none"
            ),
            cerebroSettingsSection(
              "Group filters",
              uiOutput("spatial_projection_group_filters_UI"),
              cerebroInfoButton("spatial_projection_group_filters_info")
            )
          )
        )
      )
    ),
    column(
      width = 12,
      offset = 0,
      class = "cerebro-viz-col",
      ## The plot, and beside it the spatial inspector: collapsed to its
      ## toggle by default (cerebroInspectorLayout, out_inspector.R).
      cerebroInspectorLayout(
        "spatial_inspector",
        title = "Spatial inspector",
        main = div(
          class = "spatial-viz-surface",
          conditionalPanel(
            condition = paste(
              "input.spatial_projection_plot_type == 'ImageFeaturePlot' &&",
              "!!input.spatial_projection_feature_to_display &&",
              "!(input.spatial_projection_sections && input.spatial_projection_sections.length > 1)"
            ),
            tags$div(
              class = "spatial-moran-overlay",
              tags$strong("Moran's I:"),
              textOutput("spatial_projection_morans_i", inline = TRUE),
              actionLink(
                "spatial_projection_morans_i_info",
                label = NULL,
                icon = icon("circle-info"),
                title = "What is Moran's I?",
                style = "color: #999;"
              )
            )
          ),
          cerebroCellViewOutput("spatial_projection", card = TRUE),
          div(
            class = "cn-plot-actionbar",
            cerebroSelectionStatus(
              "spatial_projection",
              "spatial_number_of_selected_cells",
              portable = FALSE
            )
          )
        )
      )
    )
  ),
  uiOutput("spatial_selected_cells_plot_UI"),
  uiOutput("spatial_selected_cells_table_UI")
)
