##----------------------------------------------------------------------------##
## Trajectory inspector: the trajectory shown, its states in pseudotime order,
## and the selection along it, as collapsible cards beside the plot
## (cerebroInspectorLayout in UI.R, blocks of core/inspector_cards.R and
## core/inspector_groups.R). Counts are over the cells of the trajectory (those
## with a pseudotime, as trajectory_cells_reactive() gives them); the group
## filters and "% of cells" of the plot are left aside and the cards say so.
## Nothing here runs while the panel is collapsed.
##----------------------------------------------------------------------------##

## One row per state: cells, share of the trajectory's cells, median
## pseudotime and colour, in order of median pseudotime. At most `max_rows`
## rows; the rest are counted in `more`.
trajectoryInspectorStates <- function(
  state,
  pseudotime,
  colors = NULL,
  max_rows = 12L
) {
  labels <- projectionInspectorLabels(state)
  n_total <- length(labels)
  if (!n_total) {
    return(list(
      table = data.frame(
        level = character(),
        n = integer(),
        pct = numeric(),
        median = numeric(),
        color = character(),
        stringsAsFactors = FALSE
      ),
      states = 0L,
      total = 0L,
      more = 0L
    ))
  }
  counts <- table(labels)
  levels <- names(counts)
  medians <- vapply(
    levels,
    function(level) {
      values <- pseudotime[labels == level]
      values <- values[!is.na(values)]
      if (length(values)) stats::median(values) else NA_real_
    },
    numeric(1)
  )
  table <- data.frame(
    level = levels,
    n = as.integer(counts),
    pct = 100 * as.integer(counts) / n_total,
    median = unname(medians),
    color = if (length(colors)) {
      unname(as.character(colors[levels]))
    } else {
      NA_character_
    },
    stringsAsFactors = FALSE
  )
  table <- table[
    order(table$median, table$level, na.last = TRUE),
    ,
    drop = FALSE
  ]
  states <- nrow(table)
  more <- max(0L, states - as.integer(max_rows))
  if (more > 0L) {
    table <- table[seq_len(max_rows), , drop = FALSE]
  }
  rownames(table) <- NULL
  list(
    table = table,
    states = as.integer(states),
    total = as.integer(n_total),
    more = as.integer(more)
  )
}

## Which trajectory cells (canonical rows `cell_index`, names `barcodes` when
## given) a selection holds: by row when reported by row, else by name.
trajectoryInspectorSelectedMask <- function(
  selection,
  cell_index,
  barcodes = NULL
) {
  mask <- rep(FALSE, length(cell_index))
  if (!is.data.frame(selection) || !nrow(selection)) {
    return(mask)
  }
  if ("row" %in% colnames(selection)) {
    rows <- as.integer(selection[["row"]])
    return(cell_index %in% rows[!is.na(rows)])
  }
  if ("selection_key" %in% colnames(selection) && length(barcodes)) {
    return(
      as.character(barcodes) %in% as.character(selection[["selection_key"]])
    )
  }
  mask
}

## The selected cells of the trajectory: how many, their share of it, their
## pseudotime, and each state's share of them beside its share of the
## trajectory.
trajectoryInspectorSelectionSummary <- function(
  mask,
  state,
  pseudotime,
  colors = NULL
) {
  list(
    n = sum(mask),
    n_trajectory = length(mask),
    pseudotime = projectionInspectorNumericSummary(pseudotime[mask]),
    shares = if (any(mask)) {
      projectionInspectorSelectionShares(state[mask], state, colors = colors)
    }
  )
}

##----------------------------------------------------------------------------##
## Card markup. Every name goes through htmltools tags.
##----------------------------------------------------------------------------##

trajectoryInspectorStats <- function(stats) {
  stat <- function(label, value) {
    htmltools::div(
      htmltools::span(class = "cn-insp-label", label),
      inspectorNum(inspectorFormatNumber(value))
    )
  }
  htmltools::div(
    class = "cn-insp-stats",
    stat("Min", stats$min),
    stat("Median", stats$median),
    stat("Max", stats$max)
  )
}

trajectoryInspectorDef <- function(label, ...) {
  htmltools::div(
    class = "cn-insp-def",
    htmltools::span(class = "cn-insp-def-label", label),
    htmltools::span(class = "cn-insp-def-value", ...)
  )
}

## `summary`: method, name, n (cells with a pseudotime), n_total (cells of the
## data set), pseudotime (projectionInspectorNumericSummary), states.
trajectoryInspectorTrajectoryCard <- function(summary) {
  inspectorCard(
    "trajectory",
    "Trajectory",
    htmltools::div(
      class = "cn-insp-defs",
      trajectoryInspectorDef("Method", summary$method),
      trajectoryInspectorDef("Name", summary$name),
      trajectoryInspectorDef(
        "Cells",
        inspectorNum(projectionInspectorCount(summary$n)),
        if (length(summary$n_total) && summary$n_total > 0L) {
          htmltools::span(
            class = "cn-insp-muted-inline",
            " / ",
            inspectorNum(projectionInspectorCount(summary$n_total)),
            " \u00b7 ",
            inspectorNum(inspectorFormatPercent(
              100 * summary$n / summary$n_total
            ))
          )
        }
      ),
      trajectoryInspectorDef("States", inspectorNum(summary$states))
    ),
    if (!is.null(summary$pseudotime)) {
      htmltools::tagList(
        htmltools::p(class = "cn-insp-caption", "Pseudotime"),
        trajectoryInspectorStats(summary$pseudotime)
      )
    }
  )
}

trajectoryInspectorStatesCard <- function(states) {
  table <- states$table
  top <- if (nrow(table)) max(table$pct) else 0
  inspectorCard(
    "states",
    "States",
    count = projectionInspectorCount(states$states),
    if (!nrow(table)) {
      inspectorMuted("No cell of this trajectory has a state.")
    } else {
      htmltools::div(
        class = "cn-insp-rows",
        lapply(seq_len(nrow(table)), function(i) {
          htmltools::div(
            class = "cn-insp-row",
            `data-level` = table$level[[i]],
            projectionInspectorLevel(table$level[[i]], table$color[[i]]),
            inspectorNum(projectionInspectorCount(table$n[[i]])),
            inspectorNum(inspectorFormatNumber(table$median[[i]])),
            inspectorBar(
              if (top > 0) table$pct[[i]] / top else 0,
              color = projectionInspectorColor(table$color[[i]])
            )
          )
        })
      )
    },
    if (states$more > 0L) {
      inspectorMuted(sprintf("+%d more", states$more))
    },
    footer = htmltools::tagList(
      "Cells \u00b7 median pseudotime, in pseudotime order; of ",
      projectionInspectorCount(states$total),
      " trajectory cells"
    )
  )
}

trajectoryInspectorSelectionCard <- function(selection, actions = NULL) {
  if (is.null(selection) || !selection$n) {
    return(inspectorCard(
      "selection",
      "Selection",
      inspectorMuted(
        "Use lasso or box select on the plot to select cells."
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
      if (selection$n_trajectory > 0L) {
        htmltools::span(
          class = "cn-insp-muted-inline",
          " \u00b7 ",
          inspectorNum(inspectorFormatPercent(
            100 * selection$n / selection$n_trajectory
          )),
          " of the trajectory"
        )
      }
    ),
    if (!is.null(selection$pseudotime)) {
      htmltools::tagList(
        htmltools::p(class = "cn-insp-caption", "Pseudotime of the selection"),
        trajectoryInspectorStats(selection$pseudotime)
      )
    },
    if (is.data.frame(shares) && nrow(shares)) {
      htmltools::tagList(
        htmltools::p(
          class = "cn-insp-caption",
          "Share by ",
          htmltools::tags$strong("state", .noWS = "after"),
          ": selection vs. trajectory"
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
      "Selection % \u00b7 trajectory % (tick)"
    }
  )
}

##----------------------------------------------------------------------------##
## Reactives and output. Each waits for the panel to be open (input
## "trajectory_inspector_open", set by the browser).
##----------------------------------------------------------------------------##

trajectory_inspector_is_open <- function() {
  isTRUE(input[["trajectory_inspector_open"]])
}

trajectory_inspector_cells <- reactive({
  req(trajectory_inspector_is_open())
  trajectory_cells_reactive()
})

## The state colours the plot uses when it is coloured by state.
trajectory_inspector_state_colors <- reactive({
  cells <- trajectory_inspector_cells()
  state <- cells[["state"]]
  if (is.null(state) || !length(state)) {
    return(NULL)
  }
  cells[["state"]] <- if (is.numeric(state)) factor(state) else state
  colors <- tryCatch(
    assignColorsToGroups(cells, "state"),
    error = function(e) NULL
  )
  if (is.null(colors)) {
    levels <- unique(as.character(cells[["state"]]))
    colors <- stats::setNames(cerebro_group_colors(length(levels)), levels)
  }
  colors
})

trajectory_inspector_summary <- reactive({
  cells <- trajectory_inspector_cells()
  list(
    method = trajectory_selected_method(),
    name = trajectory_selected_name(),
    n = nrow(cells),
    n_total = nrow(viewerProjectionFirstFrameMetadata()),
    pseudotime = projectionInspectorNumericSummary(cells[["pseudotime"]]),
    states = length(unique(stats::na.omit(cells[["state"]])))
  )
})

trajectory_inspector_states <- reactive({
  cells <- trajectory_inspector_cells()
  req(!is.null(cells[["state"]]))
  trajectoryInspectorStates(
    cells[["state"]],
    cells[["pseudotime"]],
    colors = trajectory_inspector_state_colors()
  )
})

trajectory_inspector_selection <- reactive({
  req(trajectory_inspector_is_open())
  selection <- trajectory_projection_selected_cells()
  if (!is.data.frame(selection) || !nrow(selection)) {
    return(NULL)
  }
  cells <- trajectory_inspector_cells()
  barcodes <- if (!"row" %in% colnames(selection)) {
    viewerCellBarcodesAt(cells[["cell_index"]])
  }
  mask <- trajectoryInspectorSelectedMask(
    selection,
    cells[["cell_index"]],
    barcodes
  )
  state <- cells[["state"]] %||% rep(NA, nrow(cells))
  trajectoryInspectorSelectionSummary(
    mask,
    state,
    cells[["pseudotime"]],
    colors = trajectory_inspector_state_colors()
  )
})

output[["trajectory_inspector_UI"]] <- renderUI({
  req(trajectory_inspector_is_open())
  htmltools::tagList(
    inspectorSafeCard(
      "trajectory",
      "Trajectory",
      trajectoryInspectorTrajectoryCard(trajectory_inspector_summary()),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "states",
      "States",
      trajectoryInspectorStatesCard(trajectory_inspector_states()),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "selection",
      "Selection",
      trajectoryInspectorSelectionCard(
        trajectory_inspector_selection(),
        actions = inspectorSelectionActions("trajectory_projection")
      ),
      quiet = TRUE
    )
  )
})
outputOptions(output, "trajectory_inspector_UI", suspendWhenHidden = TRUE)
