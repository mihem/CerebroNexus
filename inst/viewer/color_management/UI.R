##----------------------------------------------------------------------------##
## Tab: Color management
##----------------------------------------------------------------------------##

tab_color_management <- tabItem(
  tabName = "color_management",
  div(
    class = "cn-page-bar",
    cerebroVizPageHeader(
      "Colour management",
      "color_assignments_info",
      "Set the group colours used throughout CerebroNexus."
    ),
    ## Narrows the cards to the levels whose name or colour matches
    ## (www/colour-page.js).
    div(
      class = "cerebro-viz-toolbar",
      div(
        class = "cerebro-viz-primary cn-colour-filter-field",
        tags$i(class = "fas fa-magnifying-glass", `aria-hidden` = "true"),
        tags$input(
          type = "search",
          id = "cn-colour-filter",
          class = "cn-colour-filter",
          placeholder = "Filter groups or colours",
          `aria-label` = "Filter groups or colours",
          autocomplete = "off"
        )
      )
    )
  ),
  uiOutput("color_assignments_UI", class = "cerebro-result-slot")
)
