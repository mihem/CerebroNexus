## ---- Remember the last selected tab ----------------------------------- ##
## The visualizations tabsetPanel is rebuilt by renderUI when the data set
## changes. Without this, the rebuild resets the selection to the first tab
## (Abundance). We remember the user's current tab so the rebuild can restore
## it (see visualizations.R).
ir_last_tab <- reactiveVal(NULL)
observeEvent(input$ir_tabs, {
  if (!is.null(input$ir_tabs) && nzchar(input$ir_tabs)) {
    ir_last_tab(input$ir_tabs)
  }
})

## The sub-tabs this dataset shows: those the Builder kept (every one when the
## App has no choice) that its sample count supports.
ir_visible_tabs <- reactive({
  tabs <- viewerImmuneRepertoireVisibleTabs(
    Cerebro.options,
    viewer_requested_dataset_context()$dataset_key,
    n_samples()
  )
  if (!exists("ir_mapped", mode = "function")) {
    return(tabs)
  }
  if (!length(availableProjections())) {
    tabs <- setdiff(tabs, "Clonal UMAP")
  }
  if (ir_mapped()) {
    tabs <- intersect(
      tabs,
      c("Clonal UMAP", "Abundance", "Diversity", "Homeostasis", "Clone Sharing")
    )
    if (
      "Clone Sharing" %in%
        tabs &&
        !any(vapply(
          getGroups(),
          function(group) {
            length(getGroupLevels(group)) > 1L
          },
          logical(1)
        ))
    ) {
      tabs <- setdiff(tabs, "Clone Sharing")
    }
  } else {
    if (n_samples() < 2L) {
      tabs <- setdiff(tabs, "Paired Scatter")
    }
    if ("Isotype" %in% tabs && !"BCR" %in% ir_receptor_types()) {
      tabs <- setdiff(tabs, "Isotype")
    }
  }
  if (is.null(active_receptor_plan())) tabs else c(tabs, "Assignments")
})

## The first visible sub-tab: Clonal projection unless the Builder left it out.
## The sample count is read only when the first chosen tab depends on it, so
## the packed Clonal projection landing never waits for the repertoire.
ir_default_tab <- function() ir_visible_tabs()[[1L]]

## The tab the strip opens on: the remembered tab while this dataset shows it
## (`visible`, the visible sub-tabs), else the first visible one. The strip
## (visualizations.R) can be built with it, and the clonal projection reads it
## through viewerControlValue() (ir_tab) and is drawn before the strip reaches
## the browser. The visible tabs are read only for a remembered tab, so the
## first landing never waits for the sample count (see ir_default_tab()).
ir_opening_tab <- function(visible = NULL) {
  last_tab <- isolate(ir_last_tab())
  if (!is.null(last_tab) && last_tab %in% (visible %||% ir_visible_tabs())) {
    last_tab
  } else {
    ir_default_tab()
  }
}

ir_tab <- viewerControlValue(input, "ir_tabs", function() {
  if (!has_scRepertoire() || !ir_repertoire_available()) {
    return(NULL)
  }
  ir_opening_tab()
})

## ---- Attach tooltips to tab links via JS ------------------------------ ##
observe({
  tab <- input$ir_tabs
  if (is.null(tab)) {
    return()
  }
  # Build JS to add title attributes to all tab links in ir_tabs
  js_lines <- vapply(
    names(ir_tab_help),
    function(name) {
      tip <- ir_tab_help[[name]]$short
      # Escape quotes for JS
      tip <- gsub("'", "\\\\'", tip)
      sprintf(
        "$('#ir_tabs a[data-value=\"%s\"]').attr('title', '%s');",
        name,
        tip
      )
    },
    character(1)
  )
  shinyjs::runjs(paste(js_lines, collapse = "\n"))
})
