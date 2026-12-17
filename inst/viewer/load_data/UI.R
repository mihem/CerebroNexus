##----------------------------------------------------------------------------##
## Tab: Load data
##----------------------------------------------------------------------------##
tab_load_data <- tabItem(
  tabName = "loadData",
  ## The page's name is the sidebar's highlighted item: shown, as on every
  ## page, only with the sidebar collapsed (custom.css); the data set's name
  ## below is the heading people read.
  tags$h1("Data info", class = "cn-data-info-title"),
  ## Dataset selection is global; this page contains its metadata and upload UI.
  uiOutput("load_data_select_file_UI"),
  uiOutput("load_data_overview")
)
