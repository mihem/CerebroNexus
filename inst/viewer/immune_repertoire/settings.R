## A dropdown in the app's own style (selectize), as on every other page. A
## "None" or "Default" choice has the value "", which selectize would take
## for a placeholder and leave out of the list: such a field keeps it, and
## shows it when it is the value it opens on (selectize draws no item for an
## empty value by itself).
IR_SELECT_EMPTY_INIT <- I(
  "function () { if (this.getValue() === '' && this.options['']) this.addItem('', true); }"
)
ir_select_input <- function(inputId, label, choices, selected = NULL) {
  if ("" %in% as.character(unlist(choices, use.names = FALSE))) {
    selectizeInput(
      inputId,
      label,
      choices = choices,
      selected = selected,
      options = list(
        allowEmptyOption = TRUE,
        onInitialize = IR_SELECT_EMPTY_INIT
      )
    )
  } else {
    selectInput(inputId, label, choices = choices, selected = selected)
  }
}

## Keep a control's current value when the toolbar is rebuilt for another tab.
ir_keep_selection <- function(previous, choices, default) {
  values <- unname(as.character(unlist(choices)))
  if (length(previous) == 1L && !is.na(previous) && previous %in% values) {
    previous
  } else {
    default
  }
}

## ---- Group by is remembered per kind of tab ---------------------------- ##
## One control serves several tabs, rebuilt for each of them. Paired Scatter and
## Compare use the groups as the units they compare ("Compare by:"); the other
## tabs only split their results by them. A grouping chosen for one kind must
## not carry over to the other: Clone Sharing grouped by a column would leave
## Compare with that column's levels as its samples. Each kind keeps its own.
ir_groupby_kind <- function(tab) {
  if (!is.null(tab) && tab %in% c("Paired Scatter", "Compare")) {
    "compare"
  } else {
    "results"
  }
}

ir_groupby_memory <- reactiveVal(list())

## The grouping the control had for this tab's kind the last time it was used.
ir_remembered_groupby <- function(tab, memory = isolate(ir_groupby_memory())) {
  value <- memory[[ir_groupby_kind(tab)]]
  if (is.null(value)) "" else value
}

observeEvent(
  input$ir_groupBy,
  {
    kind <- ir_groupby_kind(isolate(input$ir_tabs))
    memory <- isolate(ir_groupby_memory())
    if (!identical(memory[[kind]], input$ir_groupBy)) {
      memory[[kind]] <- input$ir_groupBy
      ir_groupby_memory(memory)
    }
  },
  ignoreNULL = TRUE
)

## ---- Main parameters (left column, box 1) ----------------------------- ##
## Core controls needed to select a plot: the global cloneCall / chain /
## group-by (shown only on tabs they apply to) plus the current tab's
## function-specific analysis parameters (IR_PARAM_SPEC). The Compare sample
## selector lives here too, scoped to its tab.
output$ir_main_params_UI <- shiny::bindEvent(
  renderUI({
    if (!has_scRepertoire()) {
      return(ir_scRepertoire_missing_ui())
    }
    ## The tab the strip opens on (ir_tab(), tabs.R) before the strip has
    ## reported it: the toolbar is drawn with the plot, not a round trip later.
    tab <- ir_tab() %||% ir_default_tab()
    packed_landing <- identical(tab, "Clonal UMAP")
    summary <- getImmuneRepertoireSummary()
    summary_chains <- as.character(summary$chains)
    encoded <- if (packed_landing || length(summary_chains)) {
      NULL
    } else {
      ir_encoded()
    }
    if (!isTRUE(summary$available)) {
      return(div(
        class = "alert alert-warning",
        "No immune repertoire data available. Import data with TCR/BCR annotations first."
      ))
    }

    # The validated sidecar descriptor supplies these without materialization.
    chains_present <- if (length(summary_chains)) {
      summary_chains
    } else {
      encoded$chains
    }
    tcr_present <- intersect(chains_present, c("TRA", "TRB", "TRG", "TRD"))
    bcr_present <- intersect(chains_present, c("IGH", "IGK", "IGL"))
    # Build a flat named vector of chain choices. A nested list mixing a
    # top-level scalar ("both") with sub-lists (TCR/BCR optgroups) renders
    # incorrectly under selectize (only the scalar survives), so keep it flat.
    chain_choices <- c("All chains" = "both")
    if (length(tcr_present) > 0) {
      chain_choices <- c(chain_choices, setNames(tcr_present, tcr_present))
    }
    if (length(bcr_present) > 0) {
      chain_choices <- c(chain_choices, setNames(bcr_present, bcr_present))
    }

    # Grouping options come from the data set's declared grouping variables,
    # read for every repertoire row at its cell (see ir_row_values), so users can
    # group by ANY metadata column (sample, condition, treatment, cell type, ...)
    # rather than only columns embedded in the IR table itself.
    available_groups <- character(0)
    if (ir_global_control_visible("ir_groupBy", tab)) {
      # Column names only: the first-frame metadata has every column but the
      # cell names, which a thin CRB reads from its H5 file and checks when
      # the full table is hydrated (seconds for 398K cells).
      metadata_cols <- tryCatch(
        colnames(viewerProjectionFirstFrameMetadata()),
        error = function(e) character()
      )
      data_cols <- union(names(encoded$columns), metadata_cols)
      groups <- tryCatch(getGroups(), error = function(e) character(0))
      available_groups <- intersect(groups, data_cols)
    }

    # Global control visibility comes from IR_GLOBAL_CONTROL_HIDDEN
    # (param_spec.R), so the UI and help dialogs cannot drift.
    # Collect only the controls that apply to the current tab, then flow them into
    # rows so a hidden control never leaves a blank gap.
    controls <- list()
    if (ir_global_control_visible("ir_cloneCall", tab)) {
      controls <- c(
        controls,
        list(ir_select_input(
          "ir_cloneCall",
          "Clone call:",
          choices = IR_CLONE_CALLS,
          ## Rebuilding the toolbar for another tab must keep the user's
          ## choice; resetting it also recomputed the new tab twice.
          selected = ir_keep_selection(
            isolate(input$ir_cloneCall),
            IR_CLONE_CALLS,
            IR_GLOBAL_DEFAULTS$ir_cloneCall
          )
        ))
      )
    }
    if (ir_global_control_visible("ir_chain", tab)) {
      controls <- c(
        controls,
        list(ir_select_input(
          "ir_chain",
          "Chain",
          choices = chain_choices,
          selected = ir_keep_selection(
            isolate(input$ir_chain),
            chain_choices,
            IR_GLOBAL_DEFAULTS$ir_chain
          )
        ))
      )
    }
    if (ir_global_control_visible("ir_groupBy", tab)) {
      # group.by is the single grouping control: None compares the loaded samples
      # (the repertoire list elements); a metadata column makes that column's
      # levels the comparison units. scRepertoire rbinds + re-splits internally
      # (.groupList), so this fully defines what a plot compares.
      prev_gb <- ir_remembered_groupby(tab)
      default_gb <- if (!is.null(prev_gb) && prev_gb %in% available_groups) {
        prev_gb
      } else {
        IR_GLOBAL_DEFAULTS$ir_groupBy
      }
      group_label <- if (
        !is.null(tab) && tab %in% c("Paired Scatter", "Compare")
      ) {
        "Compare by:"
      } else {
        "Group results by"
      }
      controls <- c(
        controls,
        list(ir_select_input(
          "ir_groupBy",
          group_label,
          choices = c("None" = "", available_groups),
          selected = default_gb
        ))
      )
    }
    tagList(
      tags$style(
        "#ir_chain + .selectize-control .selectize-dropdown-content { max-height: none; }"
      ),
      # Global controls, flowed two-per-row so no hidden control leaves a gap.
      ir_flow_controls(controls),
      # High-frequency analysis parameters for the current tab.
      uiOutput("ir_primary_param_panel"),
      # Compare sample selector only on its own tab.
      conditionalPanel(
        condition = "input.ir_tabs == 'Compare'",
        uiOutput("ir_compare_settings")
      ),
      if (identical(tab, "Clone Sharing")) {
        ir_select_input(
          "ir_sharing_unit",
          "Sharing unit:",
          choices = ir_sharing_unit_choices(),
          selected = ir_keep_selection(
            isolate(input$ir_sharing_unit),
            ir_sharing_unit_choices(),
            if ("sample" %in% ir_sharing_unit_choices()) "sample" else NULL
          )
        )
      }
    )
  }),
  ir_tab(),
  data_set()
)

## ---- Deferred settings drawer ----------------------------------------- ##
## The drawer lives in the DOM while closed, so suspendWhenHidden alone does
## not prevent its renderUI outputs from running. Wait for the drawer's client
## open event before constructing any of its controls. In particular, this
## keeps the hundreds of group-filter choices out of the default landing path.
ir_settings_requested <- reactive({
  !is.null(input[["ir_more_render_request"]])
})

## ---- Appearance controls (settings drawer) ---------------------------- ##
## Only render the section when the active plot has effective controls.
output$ir_appearance_section_UI <- renderUI({
  req(ir_settings_requested())
  if (!has_scRepertoire() || !ir_repertoire_available()) {
    return(NULL)
  }
  tab <- input$ir_tabs
  has_display <- exists("ir_display_params_for") &&
    length(ir_display_params_for(tab)) > 0
  has_cell_options <- identical(tab, "Clonal UMAP")
  if (!has_display && !has_cell_options) {
    return(NULL)
  }
  tagList(
    cerebroSettingsSection(
      "Appearance",
      uiOutput("ir_additional_params_UI"),
      cerebroInfoButton("ir_additional_parameters_info")
    ),
    if (has_cell_options) {
      cerebroSettingsSection(
        "Data",
        uiOutput("ir_data_panel", class = "cerebro-settings-contents")
      )
    }
  )
})

## Scatter point controls and shared Canvas checkboxes.
output$ir_additional_params_UI <- renderUI({
  req(ir_settings_requested())
  if (!has_scRepertoire() || !ir_repertoire_available()) {
    return(NULL)
  }
  tagList(
    uiOutput("ir_display_panel", class = "cerebro-settings-contents"),
    uiOutput("ir_cell_view_options_UI", class = "cerebro-settings-contents")
  )
})

## ---- Helper: flow controls across the shared top parameter area -------- ##
ir_flow_controls <- function(controls) {
  ir_flow_controls_inline(controls)
}

## ---- Helper: lay controls out side-by-side, wrapping only when needed -- ##
## For the wide right-hand visualization area (not the narrow left column):
## controls sit in one row and share the width, wrapping to the next line only
## when they no longer fit. Each item has a sensible minimum width.
ir_flow_controls_inline <- function(controls, min_width = "160px") {
  controls <- Filter(Negate(is.null), controls)
  if (length(controls) == 0) {
    return(NULL)
  }
  items <- lapply(controls, function(ctrl) {
    div(
      class = "ir-flow-control-item",
      style = sprintf("flex: 1 1 %s; min-width: %s;", min_width, min_width),
      ctrl
    )
  })
  div(
    class = "ir-flow-controls",
    style = "display: flex; flex-wrap: wrap; gap: 0 12px; align-items: flex-end;",
    do.call(tagList, items)
  )
}

## ---- Compare sample selector (Compare tab only) ---------------------- ##
output$ir_compare_settings <- renderUI({
  available_samples <- ir_compare_groups()
  if (length(available_samples) < 2) {
    return(helpText(
      "Clonal comparison needs at least two groups. Use 'Group by'",
      "above to divide the data."
    ))
  }
  fluidRow(
    column(
      12,
      # Tag/token multi-select (selectize). This UI is rendered inside a hidden
      # conditionalPanel (Compare tab not active), so selectize.js initialises
      # while the container is display:none — measuring zero width and rendering
      # its dropdown/tokens wrong, and historically dropping non-selected
      # choices. The inline script below re-syncs and refreshes the selectize
      # instance the first time the control becomes visible (Shiny fires
      # `shiny:visualchange` on visibility changes), which fixes the layout and
      # restores all choices without falling back to the plain listbox.
      selectInput(
        "ir_compare_samples",
        "Groups to compare (select ≥ 2):",
        choices = available_samples,
        multiple = TRUE,
        selected = available_samples[1:min(2, length(available_samples))],
        selectize = TRUE
      ),
      tags$script(HTML(
        "(function() {
           var el = document.getElementById('ir_compare_samples');
           if (!el) return;
           function refresh() {
             if (el.selectize && el.offsetParent !== null) {
               el.selectize.sync();
               el.selectize.refreshOptions(false);
             }
           }
           $(el).on('shiny:visualchange', refresh);
           // Also refresh once shortly after render in case it is already shown.
           setTimeout(refresh, 0);
         })();"
      ))
    )
  )
})

## ---- Function-specific parameter panels (driven by IR_PARAM_SPEC) ----- ##
## The top bar gets plot-defining controls; low-frequency controls listed in
## IR_MORE_PARAM_IDS render in the drawer. Dynamic choices are shared so the
## two surfaces cannot drift.
ir_analysis_spec <- function(tab, more = FALSE) {
  if (
    is.null(tab) || !exists("IR_PARAM_SPEC") || is.null(IR_PARAM_SPEC[[tab]])
  ) {
    return(list())
  }
  spec <- IR_PARAM_SPEC[[tab]]

  # Append the generic "Order groups" control on tabs whose scRepertoire
  # function accepts order.by (declared once in param_spec.R).
  if (
    exists("IR_ORDER_BY_TABS") &&
      exists("IR_ORDER_BY_PARAM") &&
      tab %in% IR_ORDER_BY_TABS
  ) {
    spec <- c(spec, list(IR_ORDER_BY_PARAM))
  }

  is_more <- vapply(
    spec,
    function(p) p$id %in% IR_MORE_PARAM_IDS,
    logical(1)
  )
  spec[is_more == more]
}

ir_analysis_panel <- function(more = FALSE) {
  spec <- ir_analysis_spec(ir_tab(), more)
  if (length(spec) == 0) {
    if (more) {
      return(helpText("No additional analysis settings for this plot."))
    }
    return(NULL)
  }

  controls <- lapply(spec, function(p) {
    # Dynamic UI can be rebuilt when related repertoire outputs invalidate.
    # Preserve a live selection when it is still valid instead of resetting
    # the control to its specification default. isolate() deliberately avoids
    # making the panel depend on the inputs it creates.
    current <- isolate(input[[p$id]])
    if (identical(p$type, "numeric")) {
      valid <- is.numeric(current) &&
        length(current) == 1L &&
        is.finite(current) &&
        (is.null(p$min) || current >= p$min) &&
        (is.null(p$max) || current <= p$max)
      return(numericInput(
        p$id,
        p$label,
        value = if (valid) current else p$value,
        min = p$min,
        max = p$max,
        step = p$step
      ))
    }
    if (identical(p$type, "checkbox")) {
      value <- if (
        is.logical(current) && length(current) == 1L && !is.na(current)
      ) {
        current
      } else {
        p$value
      }
      return(checkboxInput(p$id, p$label, value = isTRUE(value)))
    }
    if (identical(p$type, "text")) {
      value <- if (
        is.character(current) && length(current) == 1L && !is.na(current)
      ) {
        current
      } else {
        p$value
      }
      return(textInput(p$id, p$label, value = value))
    }
    # select
    choices <- p$choices
    selected <- p$value
    if (identical(choices, "<<groups>>")) {
      groups <- tryCatch(getGroups(), error = function(e) character(0))
      choices <- c("None" = "", groups)
    } else if (identical(choices, "<<receptors>>")) {
      # TCR / BCR — only the receptor classes present in the data.
      choices <- ir_receptor_types()
      if (is.null(selected) || !selected %in% choices) {
        selected <- if (length(choices) > 0) choices[1] else NULL
      }
    } else if (identical(choices, "<<projections>>")) {
      # cell projections (UMAP/tSNE) available in the data set; default first.
      choices <- tryCatch(availableProjections(), error = function(e) {
        character(0)
      })
      if (is.null(selected) || !selected %in% choices) {
        selected <- if (length(choices) > 0) choices[1] else NULL
      }
    }
    choice_values <- unname(as.character(unlist(choices, use.names = FALSE)))
    if (
      !is.null(current) &&
        length(current) > 0L &&
        all(as.character(current) %in% choice_values)
    ) {
      selected <- current
    }
    ir_select_input(
      p$id,
      p$label,
      choices = choices,
      selected = selected
    )
  })

  if (more) {
    do.call(tagList, controls)
  } else {
    ir_flow_controls(controls)
  }
}

output$ir_primary_param_panel <- shiny::bindEvent(
  renderUI({
    panel <- ir_analysis_panel(more = FALSE)
    if (identical(ir_tab(), "Clonal UMAP")) {
      tagList(
        panel,
        viewerSplitLayoutControls(
          "ir_clonalUMAP_projection",
          "ir_p_umap_group_by",
          condition = "input.ir_p_umap_group_by && input.ir_p_umap_group_by !== ''"
        )
      )
    } else {
      panel
    }
  }),
  ir_tab(),
  data_set()
)

output$ir_more_analysis_UI <- renderUI({
  req(ir_settings_requested())
  if (!has_scRepertoire() || !ir_repertoire_available()) {
    return(NULL)
  }
  ir_analysis_panel(more = TRUE)
})

## ---- Reactive: number of samples -------------------------------------- ##
n_samples <- reactive({
  # Sample count is structural and does not require metadata annotation.
  # Keeping it on the raw sidecar prevents grouping inputs from invalidating
  # and rebuilding the visualization tabset.
  samples <- getImmuneRepertoireSummary()$samples
  if (length(samples)) {
    return(length(samples))
  }
  length(ir_encoded()$samples)
})

## ---- Scatter display options ------------------------------------------ ##
## The effective display controls of the current tab. The settings drawer
## owns the section and scrolling, so this stays flat. "Show % of cells" is
## the Data section's, as on the other pages; the rest is Appearance's.
ir_percent_param_id <- "ir_d_percentage_cells_to_show"
ir_display_controls <- function(part = c("appearance", "data")) {
  part <- match.arg(part)
  req(ir_settings_requested())
  tab <- input$ir_tabs
  if (!exists("ir_display_params_for")) {
    return(NULL)
  }
  spec <- ir_display_params_for(tab)
  display <- current_page_display_defaults("ir")
  spec <- lapply(spec, function(p) {
    if (identical(p$id, "ir_d_point_size")) {
      p$value <- display$scatter_point_size
    }
    if (identical(p$id, "ir_d_alpha")) {
      p$value <- display$scatter_opacity
    }
    p
  })
  if (length(spec) == 0) {
    return(NULL)
  }
  if (identical(tab, "Clonal UMAP")) {
    ## Later edits reach the bound sliders in the browser (cell_views.js).
    appearance <- isolate(current_scatter_defaults())
    spec <- lapply(spec, function(p) {
      if (identical(p$id, "ir_d_point_size")) {
        p$value <- appearance$point_size
        p$max <- 20
        p$step <- 1
      }
      if (identical(p$id, "ir_d_alpha")) {
        p$value <- appearance$point_opacity
        p$step <- 0.1
      }
      if (identical(p$id, "ir_d_percentage_cells_to_show")) {
        p$value <- appearance$percentage_cells_to_show
      }
      p
    })
  }

  controls <- lapply(spec, function(p) {
    if (identical(p$type, "slider")) {
      return(sliderInput(
        p$id,
        p$label,
        min = p$min,
        max = p$max,
        step = p$step,
        value = p$value
      ))
    }
    if (identical(p$type, "numeric")) {
      return(numericInput(
        p$id,
        p$label,
        value = p$value,
        min = p$min,
        max = p$max,
        step = p$step
      ))
    }
    if (identical(p$type, "select")) {
      return(ir_select_input(
        p$id,
        p$label,
        choices = p$choices,
        selected = p$value
      ))
    }
    # text
    textInput(p$id, p$label, value = p$value)
  })
  in_data <- vapply(
    spec,
    function(p) identical(p$id, ir_percent_param_id),
    logical(1)
  )
  do.call(tagList, controls[if (part == "data") in_data else !in_data])
}
output$ir_display_panel <- renderUI(ir_display_controls("appearance"))
output$ir_data_panel <- renderUI(ir_display_controls("data"))

output$ir_cell_view_options_UI <- renderUI({
  req(ir_settings_requested())
  if (!identical(input$ir_tabs, "Clonal UMAP")) {
    return(NULL)
  }
  ## Grouped panels draw no group labels; border and square apply to both.
  group_by <- ir_param("ir_p_umap_group_by")
  grouped <- !is.null(group_by) && nzchar(group_by)
  tagList(
    if (!grouped) {
      checkboxInput(
        "ir_clonalUMAP_group_labels",
        "Group labels",
        value = current_page_display_defaults("ir")$group_labels
      )
    },
    checkboxInput(
      "ir_clonalUMAP_point_border",
      "Draw border around cells",
      value = current_page_display_defaults("ir")$draw_border
    ),
    checkboxInput(
      "ir_clonalUMAP_keep_square",
      "Keep plots square",
      value = isolate(input[["ir_clonalUMAP_keep_square"]]) %||%
        current_page_display_defaults("ir")$keep_square
    )
  )
})

## ---- Group filters (settings drawer) ---------------------------------- ##
## Shared group-filter chips for the Clonal UMAP. Other tabs show a short note.
output$ir_group_filters_UI <- renderUI({
  req(ir_settings_requested())
  if (!has_scRepertoire() || !ir_repertoire_available()) {
    return(NULL)
  }
  if (!identical(input$ir_tabs, "Clonal UMAP")) {
    if (!"Clonal UMAP" %in% ir_visible_tabs()) {
      return(helpText("These tabs have no group filters."))
    }
    return(helpText("Group filters apply to the Clonal projection tab."))
  }
  groups <- tryCatch(getGroups(), error = function(e) character(0))
  if (length(groups) == 0) {
    return(helpText("No grouping columns available to filter by."))
  }
  filters <- lapply(groups, function(g) {
    lvls <- tryCatch(getGroupLevels(g), error = function(e) character(0))
    colors <- tryCatch(
      unname(reactive_colors()[[g]][lvls]),
      error = function(e) NULL
    )
    if (is.null(colors) || length(colors) != length(lvls)) {
      colors <- cerebro_group_colors(length(lvls))
    }
    groupFilterControl(
      paste0("ir_group_filter_", g),
      g,
      lvls,
      colors
    )
  })
  div(
    class = "cerebro-group-filters",
    div(class = "cv-filters-row", filters)
  )
})

## ---- Cells to show in the Clonal UMAP (from Group filters) ------------- ##
## Reads the per-group controls and returns the canonical (metadata) rows of
## the cells that pass every active filter. Returns NULL when no filtering is
## in effect (every level of every group still selected) so the renderer shows
## all cells. Overrides the NULL default defined in data.R.
ir_umap_cells_to_show <- reactive({
  groups <- tryCatch(getGroups(), error = function(e) character(0))
  if (length(groups) == 0) {
    return(NULL)
  }

  ## Missing inputs mean that the drawer has not mounted, hence no filter is
  ## active. Compare selections with the lightweight catalogued levels before
  ## hydrating the 1.46M-row metadata table.
  active_filters <- list()
  for (g in groups) {
    sel <- input[[paste0("ir_group_filter_", g)]]
    if (is.null(sel)) {
      next
    }
    all_lvls <- tryCatch(getGroupLevels(g), error = function(e) character(0))
    if (length(sel) < length(all_lvls)) {
      active_filters[[g]] <- sel
    }
  }
  if (!length(active_filters)) {
    return(NULL)
  }

  ## Rows rather than barcodes: the first-frame metadata has every group
  ## column without the cell names, and the rows key the projection's memo and
  ## select its cells without comparing a million strings.
  md <- tryCatch(
    viewerProjectionFirstFrameMetadata(),
    error = function(e) NULL
  )
  if (!is.data.frame(md)) {
    return(NULL)
  }
  which(cerebroGroupFilterMask(md, active_filters))
})

## ---- Info dialogs: explain the parameters shown on the current tab ---- ##
## The drawer info buttons explain the controls visible on the current tab.
## Text comes from IR_PARAM_DESC so it cannot drift from the UI.

## Render a list of param ids as styled help cards (bold name + plain text).
ir_param_help_cards <- function(ids) {
  ids <- ids[ids %in% names(IR_PARAM_DESC)]
  if (length(ids) == 0) {
    return(tags$p(
      style = "color:#888;",
      "No adjustable parameters on this tab."
    ))
  }
  cards <- lapply(ids, function(id) {
    label <- IR_PARAM_LABELS[[id]] %||% id
    div(
      class = "ir-help-card",
      div(class = "ir-help-card-title", label),
      div(class = "ir-help-card-body", IR_PARAM_DESC[[id]])
    )
  })
  ## Card styling lives in www/custom.css (.ir-help-card*), driven by theme
  ## tokens; no inline <style> needed here.
  div(class = "ir-help-cards", do.call(tagList, cards))
}

## Lookup: input id -> human label (from IR_PARAM_SPEC / display params).
IR_PARAM_LABELS <- local({
  labs <- list()
  for (tab in names(IR_PARAM_SPEC)) {
    for (p in IR_PARAM_SPEC[[tab]]) {
      labs[[p$id]] <- sub(":\\s*$", "", p$label)
    }
  }
  for (p in IR_DISPLAY_SCATTER) {
    labs[[p$id]] <- sub(":\\s*$", "", p$label)
  }
  labs[[IR_ORDER_BY_PARAM$id]] <- sub(":\\s*$", "", IR_ORDER_BY_PARAM$label)
  labs
})

observeEvent(input$ir_more_analysis_info, {
  tab <- input$ir_tabs
  ids <- vapply(
    ir_analysis_spec(tab, more = TRUE),
    function(p) p$id,
    character(1)
  )
  showModal(modalDialog(
    title = paste0("Analysis settings", if (!is.null(tab)) paste0(" — ", tab)),
    ir_param_help_cards(ids),
    easyClose = TRUE,
    footer = modalButton("Close"),
    size = "l"
  ))
})

## Additional parameters info: the display options for this tab.
observeEvent(input$ir_additional_parameters_info, {
  tab <- input$ir_tabs
  ids <- if (exists("ir_display_params_for")) {
    vapply(ir_display_params_for(tab), function(p) p$id, character(1))
  } else {
    character(0)
  }
  showModal(modalDialog(
    title = "Additional parameters — display options",
    ir_param_help_cards(ids),
    easyClose = TRUE,
    footer = modalButton("Close"),
    size = "l"
  ))
})

## Group filters info.
observeEvent(input$ir_group_filters_info, {
  showModal(modalDialog(
    title = "Group filters",
    tags$p(
      "Restrict the Clonal UMAP to a subset of cells by metadata column ",
      "(sample, condition, cell type, ...). Deselect levels to hide those ",
      "cells; with everything selected, all cells are shown."
    ),
    easyClose = TRUE,
    footer = modalButton("Close"),
    size = "l"
  ))
})

## Keep drawer controls alive while the drawer is closed.
## Nested in ir_main_params_UI, which is shown whenever the page is: an output
## that is not in the page until its parent renders cannot be reported shown
## with the page change (viewer-shell.js), and a suspended one waited for the
## browser to bind and report it, a round trip after the toolbar.
outputOptions(output, "ir_primary_param_panel", suspendWhenHidden = FALSE)
outputOptions(output, "ir_additional_params_UI", suspendWhenHidden = FALSE)
outputOptions(output, "ir_appearance_section_UI", suspendWhenHidden = FALSE)
outputOptions(output, "ir_group_filters_UI", suspendWhenHidden = FALSE)
outputOptions(output, "ir_display_panel", suspendWhenHidden = FALSE)
outputOptions(output, "ir_data_panel", suspendWhenHidden = FALSE)
outputOptions(output, "ir_cell_view_options_UI", suspendWhenHidden = FALSE)
outputOptions(output, "ir_more_analysis_UI", suspendWhenHidden = FALSE)
