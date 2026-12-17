## Compact feedback for custom gene names that are absent from the data set.
output[["expression_genes_displayed"]] <- renderUI({
  req(expression_selected_genes())
  missing <- expression_selected_genes()[["genes_to_display_missing"]]
  count <- length(expression_selected_genes()[["genes_to_display_present"]])
  ## The plot's dimensions are only read when a separate layout could fall back.
  n_dimensions <- function() {
    as.integer(expression_projection_parameters_plot()[["n_dimensions"]])
  }
  ## The same rule that draws the view (expressionSummaryMode()).
  fallback <- identical(
    input[["expression_projection_genes_in_separate_panels"]],
    "separate"
  ) &&
    count >= 2L &&
    !identical(
      expressionSummaryMode("separate", count, n_dimensions()),
      "separate"
    )
  tagList(
    if (fallback) {
      div(
        class = "cerebro-gene-validation cerebro-gene-fallback",
        title = "Separate panels need a two-dimensional projection.",
        sprintf(
          "Showing the mean of %d genes (panels need a 2D projection)",
          count
        )
      )
    },
    if (length(missing)) {
      div(
        class = "cerebro-gene-validation",
        icon("triangle-exclamation"),
        tags$span("Not found in this data set:"),
        tags$strong(paste(missing, collapse = ", "))
      )
    }
  )
})
