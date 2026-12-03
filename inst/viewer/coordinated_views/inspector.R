##----------------------------------------------------------------------------##
## Linked views inspector: the groups of the panels' colouring, the selection
## made in any panel, and what the workspace holds, as collapsible cards beside
## the panel grid (cerebroInspectorLayout in UI.R, blocks of
## core/inspector_cards.R and core/inspector_groups.R).
##
## The panels draw in the browser; the server knows the selection
## (coordviews_selected_rows) and the colouring the browser reports in
## "coordviews_color_mode" (cell_views.js). The legend's hidden groups and the
## group filters stay in the browser, so the cards count every cell of the
## data set and say so. Nothing here runs while the panel is collapsed.
##----------------------------------------------------------------------------##

## The colour mode values of cell_views.js.
LINKED_INSPECTOR_FIELD_PREFIX <- "__field__"
LINKED_INSPECTOR_GENE_MODES <- c(
  "__gene__" = "Mean expression",
  "__gene_panels__" = "Separate panels",
  "__rgb__" = "RGB co-expression"
)

## What the panels are coloured by, from the browser's report: a metadata
## column (`kind` "column"), gene expression ("gene"), or nothing known yet
## ("none"). A report for another data set counts as none.
linkedInspectorColorMode <- function(request, same_dataset = TRUE) {
  none <- list(kind = "none", name = NULL, label = NULL)
  if (!is.list(request) || !isTRUE(same_dataset)) {
    return(none)
  }
  mode <- request[["mode"]]
  if (length(mode) != 1L || is.na(mode) || !nzchar(mode)) {
    return(none)
  }
  mode <- as.character(mode)
  if (mode %in% names(LINKED_INSPECTOR_GENE_MODES)) {
    return(list(
      kind = "gene",
      name = mode,
      label = unname(LINKED_INSPECTOR_GENE_MODES[[mode]])
    ))
  }
  if (startsWith(mode, LINKED_INSPECTOR_FIELD_PREFIX)) {
    mode <- substring(mode, nchar(LINKED_INSPECTOR_FIELD_PREFIX) + 1L)
  }
  if (!nzchar(mode)) {
    return(none)
  }
  list(kind = "column", name = mode, label = mode)
}

## The selection over every cell of the data set: how many, their share of
## the data set, and for a categorical `values` (every cell, canonical order)
## each level's share of the selection beside its share of the data set.
linkedInspectorSelectionSummary <- function(
  rows,
  values = NULL,
  colors = NULL
) {
  n_total <- length(values)
  rows <- unique(as.integer(rows))
  rows <- rows[!is.na(rows) & rows >= 1L]
  if (n_total) {
    rows <- rows[rows <= n_total]
  }
  categorical <- !is.null(values) && !is.numeric(values)
  list(
    n = length(rows),
    n_total = n_total,
    shares = if (categorical && length(rows)) {
      projectionInspectorSelectionShares(
        values[rows],
        values,
        colors = colors
      )
    }
  )
}

##----------------------------------------------------------------------------##
## Card markup. Every name goes through htmltools tags.
##----------------------------------------------------------------------------##

linkedInspectorCaption <- function(mode) {
  htmltools::p(
    class = "cn-insp-caption",
    "Colour by ",
    htmltools::tags$strong(mode$label %||% "\u2013")
  )
}

## `groups`: NULL, list(numeric = TRUE, summary) or the level counts of
## projectionInspectorLevelCounts(), over every cell of the data set.
linkedInspectorGroupsCard <- function(groups, mode, genes = character()) {
  caption <- linkedInspectorCaption(mode)
  if (identical(mode$kind, "gene")) {
    return(inspectorCard(
      "groups",
      "Groups",
      caption,
      if (length(genes)) {
        htmltools::p(
          class = "cn-insp-line",
          "Genes: ",
          inspectorNum(paste(genes, collapse = ", "))
        )
      },
      inspectorMuted(
        "Colour the panels by a grouping variable to count its groups here."
      )
    ))
  }
  if (is.null(groups)) {
    return(inspectorCard(
      "groups",
      "Groups",
      if (!identical(mode$kind, "none")) caption,
      inspectorMuted(
        if (identical(mode$kind, "none")) {
          "Waiting for the panels\u2019 colouring."
        } else {
          "This colouring is not a column of the cells\u2019 meta data."
        }
      )
    ))
  }
  if (isTRUE(groups$numeric)) {
    stats <- groups$summary
    if (is.null(stats)) {
      return(inspectorCard(
        "groups",
        "Groups",
        caption,
        inspectorMuted("No cell has a value.")
      ))
    }
    stat <- function(label, value) {
      htmltools::div(
        htmltools::span(class = "cn-insp-label", label),
        inspectorNum(inspectorFormatNumber(value))
      )
    }
    return(inspectorCard(
      "groups",
      "Groups",
      caption,
      htmltools::div(
        class = "cn-insp-stats",
        stat("Min", stats$min),
        stat("Median", stats$median),
        stat("Max", stats$max)
      ),
      htmltools::p(
        class = "cn-insp-line",
        "Cells with a value: ",
        inspectorNum(projectionInspectorCount(stats$n)),
        if (stats$n_missing > 0L) {
          htmltools::span(
            class = "cn-insp-muted-inline",
            paste0(" (", projectionInspectorCount(stats$n_missing), " without)")
          )
        }
      )
    ))
  }
  table <- groups$table
  top <- if (nrow(table)) max(table$pct) else 0
  inspectorCard(
    "groups",
    "Groups",
    count = projectionInspectorCount(groups$groups),
    caption,
    if (!nrow(table)) {
      inspectorMuted("No cells.")
    } else {
      htmltools::div(
        class = "cn-insp-rows",
        lapply(seq_len(nrow(table)), function(i) {
          htmltools::div(
            class = "cn-insp-row",
            `data-level` = table$level[[i]],
            projectionInspectorLevel(table$level[[i]], table$color[[i]]),
            inspectorNum(projectionInspectorCount(table$n[[i]])),
            inspectorNum(inspectorFormatPercent(table$pct[[i]])),
            inspectorBar(
              if (top > 0) table$pct[[i]] / top else 0,
              color = projectionInspectorColor(table$color[[i]])
            )
          )
        })
      )
    },
    if (groups$more > 0L) {
      inspectorMuted(sprintf(
        "+%d more (%s cells)",
        groups$more,
        projectionInspectorCount(groups$more_cells)
      ))
    },
    ## tagList, not paste0: a C locale would garble the dot.
    footer = htmltools::tagList(
      "Cells \u00b7 % of all ",
      projectionInspectorCount(groups$total),
      " cells"
    )
  )
}

linkedInspectorSelectionCard <- function(
  selection,
  variable = NULL,
  actions = NULL
) {
  if (is.null(selection) || !selection$n) {
    return(inspectorCard(
      "selection",
      "Selection",
      inspectorMuted(
        "Use lasso or box select in any panel to select cells."
      )
    ))
  }
  shares <- selection$shares
  inspectorCard(
    "selection",
    "Selection",
    count = projectionInspectorCount(selection$n),
    htmltools::p(
      class = "cn-insp-line cn-insp-lead",
      inspectorNum(projectionInspectorCount(selection$n)),
      " cells selected",
      if (selection$n_total > 0L) {
        htmltools::span(
          class = "cn-insp-muted-inline",
          " \u00b7 ",
          inspectorNum(inspectorFormatPercent(
            100 * selection$n / selection$n_total
          )),
          " of all cells"
        )
      }
    ),
    if (is.data.frame(shares) && nrow(shares)) {
      htmltools::tagList(
        htmltools::p(
          class = "cn-insp-caption",
          "Share by ",
          htmltools::tags$strong(variable, .noWS = "after"),
          ": selection vs. all cells"
        ),
        htmltools::div(
          class = "cn-insp-rows",
          lapply(seq_len(nrow(shares)), function(i) {
            htmltools::div(
              class = "cn-insp-row",
              `data-level` = shares$level[[i]],
              projectionInspectorLevel(shares$level[[i]], shares$color[[i]]),
              inspectorNum(inspectorFormatPercent(shares$pct_selected[[i]])),
              inspectorNum(inspectorFormatPercent(shares$pct_shown[[i]])),
              inspectorBar(
                shares$pct_selected[[i]] / 100,
                color = projectionInspectorColor(shares$color[[i]]),
                mark = shares$pct_shown[[i]] / 100
              )
            )
          })
        ),
        if (attr(shares, "more") > 0L) {
          inspectorMuted(sprintf("+%d more", attr(shares, "more")))
        }
      )
    },
    actions,
    footer = if (is.data.frame(shares) && nrow(shares)) {
      "Selection % \u00b7 all cells % (tick)"
    }
  )
}

## `data`: n_cells, projections, spatial (names).
linkedInspectorDataCard <- function(data) {
  row <- function(label, ...) {
    htmltools::div(
      class = "cn-insp-def",
      htmltools::span(class = "cn-insp-def-label", label),
      htmltools::span(class = "cn-insp-def-value", ...)
    )
  }
  names_row <- function(label, names) {
    if (length(names)) {
      row(
        label,
        inspectorNum(length(names)),
        htmltools::span(
          class = "cn-insp-muted-inline",
          paste0(" \u00b7 ", paste(names, collapse = ", "))
        )
      )
    }
  }
  inspectorCard(
    "data",
    "Data set",
    htmltools::div(
      class = "cn-insp-defs",
      if (length(data$n_cells)) {
        row("Cells", inspectorNum(projectionInspectorCount(data$n_cells)))
      },
      names_row("Projections", data$projections),
      names_row("Spatial sections", data$spatial)
    )
  )
}

##----------------------------------------------------------------------------##
## Reactives and output. Each waits for the panel to be open (input
## "coordviews_inspector_open", set by the browser).
##----------------------------------------------------------------------------##

coordviews_inspector_is_open <- function() {
  isTRUE(input[["coordviews_inspector_open"]])
}

coordviews_inspector_mode <- reactive({
  req(coordviews_inspector_is_open())
  request <- input[["coordviews_color_mode"]]
  linkedInspectorColorMode(
    request,
    is.list(request) &&
      viewerDatasetContextEqual(
        request[["dataset_context"]],
        viewer_loaded_dataset_context()
      )
  )
})

## The colour variable of every cell, in canonical order; NULL for gene
## expression or a colouring that is not a metadata column.
coordviews_inspector_values <- reactive({
  mode <- coordviews_inspector_mode()
  if (!identical(mode$kind, "column")) {
    return(NULL)
  }
  projectionInspectorColumn(viewerProjectionFirstFrameMetadata(), mode$name)
})

## The colours the panels give the levels.
coordviews_inspector_colors <- reactive({
  mode <- coordviews_inspector_mode()
  values <- coordviews_inspector_values()
  if (is.null(values) || is.numeric(values)) {
    return(NULL)
  }
  tryCatch(
    if (mode$name %in% getGroups()) {
      reactive_group_colors(mode$name)
    } else {
      assignColorsToGroups(viewerProjectionFirstFrameMetadata(), mode$name)
    },
    error = function(e) NULL
  )
})

coordviews_inspector_groups <- reactive({
  values <- coordviews_inspector_values()
  if (is.null(values)) {
    return(NULL)
  }
  if (is.numeric(values)) {
    return(list(
      numeric = TRUE,
      summary = projectionInspectorNumericSummary(values)
    ))
  }
  c(
    list(numeric = FALSE),
    projectionInspectorLevelCounts(
      values,
      colors = coordviews_inspector_colors()
    )
  )
})

coordviews_inspector_genes <- reactive({
  mode <- coordviews_inspector_mode()
  if (!identical(mode$kind, "gene")) {
    return(character())
  }
  ids <- if (identical(mode$name, "__rgb__")) {
    c("coordviews_gene_r", "coordviews_gene_g", "coordviews_gene_b")
  } else {
    "coordviews_gene"
  }
  genes <- unlist(lapply(ids, function(id) input[[id]]), use.names = FALSE)
  genes <- as.character(genes)
  unique(genes[!is.na(genes) & nzchar(genes)])
})

coordviews_inspector_selection <- reactive({
  req(coordviews_inspector_is_open())
  rows <- coordviews_selected_rows()
  if (!length(rows)) {
    return(NULL)
  }
  ## Without a categorical colouring, numbers stand in for the cells: the
  ## card then counts the selection without shares.
  values <- coordviews_inspector_values() %||%
    numeric(nrow(viewerProjectionFirstFrameMetadata()))
  linkedInspectorSelectionSummary(
    rows,
    values = values,
    colors = coordviews_inspector_colors()
  )
})

coordviews_inspector_data <- reactive({
  req(coordviews_inspector_is_open())
  list(
    n_cells = nrow(viewerProjectionFirstFrameMetadata()),
    projections = tryCatch(
      as.character(availableProjections()),
      error = function(e) character()
    ),
    spatial = tryCatch(
      as.character(availableSpatial()),
      error = function(e) character()
    )
  )
})

output[["coordviews_inspector_UI"]] <- renderUI({
  req(coordviews_inspector_is_open())
  mode <- coordviews_inspector_mode()
  htmltools::tagList(
    inspectorSafeCard(
      "groups",
      "Groups",
      linkedInspectorGroupsCard(
        coordviews_inspector_groups(),
        mode,
        genes = coordviews_inspector_genes()
      ),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "selection",
      "Selection",
      linkedInspectorSelectionCard(
        coordviews_inspector_selection(),
        mode$label,
        actions = inspectorSelectionActions(
          variable = mode$label,
          level = inspectorSelectionTopLevel(coordviews_inspector_selection()),
          skip = "linked"
        )
      ),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "data",
      "Data set",
      linkedInspectorDataCard(coordviews_inspector_data()),
      quiet = TRUE
    )
  )
})
outputOptions(output, "coordviews_inspector_UI", suspendWhenHidden = TRUE)
