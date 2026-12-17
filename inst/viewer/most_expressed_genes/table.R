##----------------------------------------------------------------------------##
## Table or info text when data is missing.
##----------------------------------------------------------------------------##

## See select_group.R.
most_expressed_genes_available_groups <- reactive({
  most_expressed_genes_groups()
})

## The metric the selector opens on: `current` (the bound one) while the
## grouping variable has it, else the first stored one. The selector is drawn
## with it, and page code reads it (below) until the selector binds.
most_expressed_genes_default_metric <- function(
  choices = most_expressed_genes_metric_choices(),
  current = NULL
) {
  if (length(current) == 1L && current %in% choices) {
    current
  } else {
    viewerFirstChoice(choices)
  }
}

## The controls as the first view reads them: bound, or until bound the value
## their renderUI selects, so the table does not wait for each level of
## controls to reach the browser and back.
most_expressed_genes_group <- viewerControlValue(
  input,
  "most_expressed_genes_selected_group",
  function() {
    most_expressed_genes_default_group(most_expressed_genes_available_groups())
  }
)
most_expressed_genes_metric <- viewerControlValue(
  input,
  "most_expressed_genes_metric_type",
  most_expressed_genes_default_metric
)
most_expressed_genes_show_all <- viewerControlValue(
  input,
  "most_expressed_genes_table_filter_switch",
  function() cerebroResultTableDefaults$show_all
)

most_expressed_genes_selected_tables <- reactive({
  selected_group <- most_expressed_genes_group()
  req(
    selected_group,
    selected_group %in% most_expressed_genes_available_groups()
  )
  list(
    pct = if (selected_group %in% getGroupsWithMostExpressedGenes()) {
      tryCatch(
        viewerGetMostExpressedGenes(selected_group),
        error = function(e) NULL
      )
    },
    mean_expr = if (selected_group %in% getGroupsWithMeanExpression()) {
      tryCatch(getMeanExpression(selected_group), error = function(e) NULL)
    }
  )
})

most_expressed_genes_selected_table <- reactive({
  metric_type <- most_expressed_genes_metric()
  req(metric_type)
  most_expressed_genes_selected_tables()[[metric_type]]
})

most_expressed_genes_subgroup <- viewerControlValue(
  input,
  "most_expressed_genes_table_select_group_level",
  function() {
    results_df <- most_expressed_genes_selected_table()
    cerebroResultSubgroupDefault(
      results_df,
      is.data.frame(results_df) &&
        identical(colnames(results_df)[[1L]], most_expressed_genes_group())
    )
  }
)

## The metrics stored for the selected grouping variable.
most_expressed_genes_metric_choices <- reactive({
  ## Build available metric choices based on data availability
  metric_choices <- c()
  tables <- most_expressed_genes_selected_tables()
  pct_data <- tables$pct

  if (!is.null(pct_data) && is.data.frame(pct_data) && nrow(pct_data) > 0) {
    metric_choices <- c(metric_choices, "Stored expression score (pct)" = "pct")
  }

  mean_data <- tables$mean_expr

  if (!is.null(mean_data) && is.data.frame(mean_data) && nrow(mean_data) > 0) {
    metric_choices <- c(metric_choices, "Mean expression" = "mean_expr")
  }
  metric_choices
})

## The same choices for another grouping variable leave the controls where
## they are: only a change of the choices rebuilds them, as Marker genes'
## controls stay while its grouping changes (the table alone updates, without
## the controls and its empty table flashing in again).
## Held in a list: no stored metric (NULL) is a value of its own, not "not
## yet known".
most_expressed_genes_metric_shape <- local({
  shape <- reactiveVal(NULL)
  observe({
    choices <- list(most_expressed_genes_metric_choices())
    if (!identical(choices, isolate(shape()))) {
      shape(choices)
    }
  })
  shape
})

##----------------------------------------------------------------------------##
## UI element for output.
##----------------------------------------------------------------------------##
##----------------------------------------------------------------------------##
## UI element that shows either a table with a switch to toggle sub-filtering
## of results and the corresponding selector, or a text message if data is
## missing.
##----------------------------------------------------------------------------##
output[["most_expressed_genes_table_or_text_UI"]] <- renderUI({
  if (!length(most_expressed_genes_available_groups())) {
    return(p(
      "Expression summaries are not included in this data set. Choose a data set with stored expression summaries."
    ))
  }
  shape <- most_expressed_genes_metric_shape()
  req(is.list(shape))
  metric_choices <- shape[[1L]]

  ## If no data available, show message
  if (length(metric_choices) == 0) {
    return(fluidRow(
      column(
        12,
        tags$p(
          "This grouping variable has no stored expression summary. Choose another grouping variable."
        )
      )
    ))
  }

  fluidRow(
    column(
      12,
      class = "cn-meg-metric",
      selectInput(
        inputId = "most_expressed_genes_metric_type",
        label = "Expression metric:",
        choices = metric_choices,
        selected = most_expressed_genes_default_metric(
          metric_choices,
          isolate(input[["most_expressed_genes_metric_type"]])
        )
      ),
      conditionalPanel(
        "input.most_expressed_genes_metric_type === 'pct'",
        most_expressed_genes_metric_description("pct")
      ),
      conditionalPanel(
        "input.most_expressed_genes_metric_type === 'mean_expr'",
        most_expressed_genes_metric_description("mean_expr")
      )
    ),
    column(
      12,
      class = "cn-table-switches",
      shinyWidgets::materialSwitch(
        inputId = "most_expressed_genes_table_filter_switch",
        label = "All subgroups (no pre-filtering)",
        value = cerebroResultTableDefaults$show_all,
        status = "primary",
        inline = TRUE
      )
    ),
    column(12, uiOutput("most_expressed_genes_filter_subgroups_UI")),
    column(12, DT::dataTableOutput("most_expressed_genes_table"))
  )
})

##----------------------------------------------------------------------------##
## UI element for metric description.
##----------------------------------------------------------------------------##
most_expressed_genes_metric_description <- function(metric_type) {
  if (metric_type == "pct") {
    tagList(
      tags$p(
        style = "color: #888; font-size: 12px; margin-top: -10px; margin-bottom: 5px;",
        "Gene-ranking values as stored in this data set. The definition and scale of pct depend on the generating method; check the data set's analysis documentation. Values are shown without percentage conversion."
      )
    )
  } else {
    tagList(
      tags$p(
        style = "color: #888; font-size: 12px; margin-top: -10px; margin-bottom: 5px;",
        "Average expression level per gene. Calculated from normalized read counts across all cells in each group."
      ),
      tags$p(
        style = "color: #888; font-size: 12px; text-align: center; font-style: italic; margin-bottom: 15px;",
        "Mean Expression = Σ(counts) / (Total cells in group)"
      )
    )
  }
}

##----------------------------------------------------------------------------##
## UI element for sub-filtering of results (if toggled).
##----------------------------------------------------------------------------##
output[["most_expressed_genes_filter_subgroups_UI"]] <- renderUI({
  req(!is.null(most_expressed_genes_show_all()))
  req(!is.null(most_expressed_genes_metric()))
  selected_group <- most_expressed_genes_group()
  req(selected_group %in% most_expressed_genes_available_groups())
  results_df <- most_expressed_genes_selected_table()
  ## don't proceed if input is not a data frame
  req(is.data.frame(results_df))
  cerebroResultSubgroupUI(
    results_df,
    most_expressed_genes_show_all(),
    identical(colnames(results_df)[[1L]], selected_group),
    "most_expressed_genes_table_select_group_level"
  )
})

##----------------------------------------------------------------------------##
## Table with results.
##----------------------------------------------------------------------------##
## The value column under the name the table shows it with.
most_expressed_genes_named <- function(results_df, metric_type) {
  if (identical(metric_type, "pct") && "pct" %in% colnames(results_df)) {
    ## getMostExpressedGenes() and convertSeuratToCerebro() store different
    ## quantities and scales as pct. Without metric provenance, neither the
    ## values nor their range identify a unit.
    dplyr::rename(results_df, "Stored score" = pct)
  } else if (
    !identical(metric_type, "pct") &&
      "mean_expr" %in% colnames(results_df)
  ) {
    dplyr::rename(results_df, "Mean expression" = mean_expr)
  } else {
    results_df
  }
}

## Overview above the table: subgroup rail, figures of the shown rows and the
## "Showing" chip (cerebroResultOverview() in utility_functions.R).
output[["most_expressed_genes_overview_UI"]] <- renderUI({
  selected_group <- most_expressed_genes_group()
  req(selected_group %in% most_expressed_genes_available_groups())
  metric_type <- most_expressed_genes_metric()
  req(metric_type)
  results_df <- most_expressed_genes_selected_table()
  req(is.data.frame(results_df), nrow(results_df) > 0L)
  grouped <- identical(colnames(results_df)[[1L]], selected_group)
  show_all <- isTRUE(most_expressed_genes_show_all())
  subgroup <- if (grouped && !show_all) most_expressed_genes_subgroup()
  cerebroResultOverview(
    most_expressed_genes_named(results_df, metric_type),
    grouped,
    show_all,
    subgroup,
    function(shown) cerebroExpressionStats(shown, grouped, show_all),
    "genes",
    "most_expressed_genes_table_select_group_level",
    ## Unfiltered, a gene has one row per subgroup: count rows, not genes.
    noun_all = "rows"
  )
})

output[["most_expressed_genes_table"]] <- viewerLazyRender(function() {
  DT::renderDataTable({
    selected_group <- most_expressed_genes_group()
    req(selected_group %in% most_expressed_genes_available_groups())
    req(!is.null(most_expressed_genes_metric()))
    metric_type <- most_expressed_genes_metric()
    results_df <- most_expressed_genes_selected_table()
    ## don't proceed if input is not a data frame
    req(is.data.frame(results_df))
    grouped <- identical(colnames(results_df)[[1L]], selected_group)
    if (!isTRUE(most_expressed_genes_show_all()) && grouped) {
      req(most_expressed_genes_subgroup())
    }
    results_df <- cerebroFilterResultRows(
      results_df,
      most_expressed_genes_show_all(),
      grouped,
      most_expressed_genes_subgroup()
    )
    results_df <- most_expressed_genes_named(results_df, metric_type)
    table <- cerebroResultTable(
      results_df,
      paste0(
        ifelse(
          metric_type == "pct",
          "stored_expression_score_",
          "mean_expression_"
        ),
        selected_group
      ),
      hide_long_columns = FALSE,
      number_formatting = !identical(metric_type, "pct")
    )
    ## The stored score has no unit to format by (above): shown with four
    ## significant digits instead of seventeen; the data keep every digit.
    if (
      identical(metric_type, "pct") &&
        "Stored score" %in% colnames(results_df) &&
        is.numeric(results_df[["Stored score"]])
    ) {
      table <- DT::formatSignif(table, "Stored score", digits = 4)
    }
    table
  })
})
outputOptions(output, "most_expressed_genes_table_or_text_UI", priority = 10)
outputOptions(
  output,
  "most_expressed_genes_filter_subgroups_UI",
  suspendWhenHidden = FALSE
)
outputOptions(output, "most_expressed_genes_table", suspendWhenHidden = FALSE)

##----------------------------------------------------------------------------##
## Info box that gets shown when pressing the "info" button.
##----------------------------------------------------------------------------##
cerebroRegisterInfo(
  input,
  "most_expressed_genes_info",
  most_expressed_genes_info
)

##----------------------------------------------------------------------------##
## Text in info box.
##----------------------------------------------------------------------------##
most_expressed_genes_info <- list(
  title = "Most expressed genes",
  text = HTML(
    "
    Table showing gene expression statistics for each group. These lists can help to identify/verify the dominant cell types.
    <h4>Expression metrics</h4>
    <b>Stored expression score (pct)</b><br>
    Values are shown as stored, without percentage conversion. The generating methods use pct for different quantities: getMostExpressedGenes stores a gene's fraction of total transcript counts (0–1), while convertSeuratToCerebro can store the percentage of cells with nonzero expression (0–100). These quantities are not interchangeable. The table does not identify which definition was used; consult the data set's analysis documentation before interpreting the values.<br>
    <br>
    <b>Mean expression</b><br>
    The average normalized expression level of each gene across all cells in each group. Higher values indicate genes with stronger overall expression in the group.<br>
    <h4>Overview</h4>
    Above the table, while it is filtered to one subgroup, a row of buttons lists every subgroup with its number of genes; a click shows that subgroup. Boxes below give the number of genes shown, the gene with the highest value of the selected metric and, when all subgroups are shown, their number. All figures are read from the rows the table shows. A chip states how many genes are shown, and for which subgroup.
    <h4>Options</h4>
    <b>All subgroups (no pre-filtering)</b><br>
    When active, the subgroup section element will disappear and instead the table will be shown for all subgroups. Subgroups can still be selected through the dedicated column filter, which also allows to select multiple subgroups at once. While using the column filter is more elegant, it can become laggy with very large tables, hence to option to filter the table beforehand. Please note that this feature only works if the first column was recognized as holding assignments to one of the grouping variables, e.g. 'sample' or 'clusters', otherwise your choice here will be ignored and the whole table shown without pre-filtering.<br>
    <br>
    <em>Columns can be re-ordered by dragging their respective header.</em>"
  )
)
