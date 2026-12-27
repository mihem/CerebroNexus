##----------------------------------------------------------------------------##
## Tab: Immune Repertoire (unified TCR/BCR)
##
## High-frequency analysis controls stay above the visualization. Low-frequency
## analysis, display, and filtering controls share the app-wide settings drawer.
##----------------------------------------------------------------------------##

## The Clonal UMAP renders through the shared renderer, grouped or not: a
## grouping column only turns its single canvas into one panel per group.
tab_immune_repertoire <- tabItem(
  tabName = "immune_repertoire",
  cerebroVizPageHeader(
    "Immune repertoire",
    "ir_visualizations_info",
    "Explore clonotype abundance, diversity, overlap, and clonal structure."
  ),
  tags$style(HTML(
    "
    .ir-linked-summary,#ir_explicit_summary {display:flex;align-items:center;gap:12px;flex-wrap:wrap}
    #ir_explicit_groups {display:block;flex:1 0 100%;width:100%;order:99}
    .ir-linked-summary {padding:6px 0;font-size:12px;border-top:1px solid #eee9df}
    .ir-linked-summary .form-group {margin:0}
    .ir-linked-meta {flex:1;min-width:180px}
    #ir_linked_count {color:#925309}
    #ir_explicit_summary {margin:10px 0}
    #ir_explicit_summary div {padding:10px 14px;background:#fff3df;color:#714212;border-radius:8px;font-size:12px}
    #ir_explicit_summary strong {display:block;font-size:17px}
  "
  )),
  fluidRow(
    class = "cerebro-viz-row cerebro-viz-top-layout",
    column(
      width = 12,
      offset = 0,
      class = "cerebro-viz-toolbar-col",
      div(
        class = "cerebro-viz-toolbar",
        div(
          class = "cerebro-viz-primary",
          uiOutput("ir_main_params_UI")
        ),
        cerebroToolbarActions(
          cerebroSettingsButton("ir_more_button", "ir_more"),
          conditionalPanel(
            condition = "input.ir_tabs == 'Clonal UMAP'",
            cerebroShareButton("ir_clonalUMAP_projection")
          )
        ),
        tagAppendAttributes(
          cerebroSettingsDrawer(
            "ir_more",
            uiOutput("ir_appearance_section_UI"),
            cerebroSettingsSection(
              "Analysis",
              uiOutput("ir_more_analysis_UI"),
              cerebroInfoButton("ir_more_analysis_info")
            ),
            cerebroSettingsSection(
              "Group filters",
              uiOutput("ir_group_filters_UI"),
              cerebroInfoButton("ir_group_filters_info")
            )
          ),
          `data-cerebro-drawer-sticky-in-page` = ""
        ),
        uiOutput("ir_explicit_groups"),
        uiOutput("ir_selection_status_UI")
      )
    ),
    column(
      width = 12,
      offset = 0,
      class = "cerebro-viz-col",
      uiOutput("ir_help_panel"),
      uiOutput("ir_visualizations_UI"),
      conditionalPanel(
        condition = "!input.ir_tabs || input.ir_tabs == 'Clonal UMAP'",
        cerebroCellViewOutput("ir_clonalUMAP_projection")
      )
    )
  )
)
