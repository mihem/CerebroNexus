##----------------------------------------------------------------------------##
## Inspector summaries several pages share: the levels of a grouping among the
## cells a plot shows, a selection's share of each level, and a level's row
## (name behind a dot of its plot colour). Pure functions, sourced with the
## server (shiny_server.R) like core/inspector_cards.R, so a page's inspector
## does not depend on the Projection page having been opened. Named after
## Projection, whose inspector introduced them.
##----------------------------------------------------------------------------##

## The level of each value as the legend names it; missing values as "NA".
projectionInspectorLabels <- function(values) {
  labels <- as.character(values)
  labels[is.na(labels)] <- "NA"
  labels
}

## One row per level of the cells shown (n, percentage of the cells shown,
## colour), most cells first; levels the legend hides are left out and counted
## apart. At most `max_rows` rows; the rest are counted in `more`.
projectionInspectorLevelCounts <- function(
  values,
  hidden = character(),
  colors = NULL,
  max_rows = 12L
) {
  empty <- data.frame(
    level = character(),
    n = integer(),
    pct = numeric(),
    color = character(),
    stringsAsFactors = FALSE
  )
  if (is.null(values) || !length(values)) {
    return(list(
      table = empty,
      groups = 0L,
      total = 0L,
      more = 0L,
      more_cells = 0L,
      hidden_groups = 0L,
      hidden_cells = 0L
    ))
  }
  labels <- projectionInspectorLabels(values)
  level_order <- if (is.factor(values)) {
    c(levels(values), if (anyNA(values)) "NA")
  } else {
    sort(unique(labels))
  }
  counts <- table(factor(labels, levels = unique(level_order)))
  counts <- counts[counts > 0L]
  is_hidden <- names(counts) %in% as.character(hidden)
  visible <- counts[!is_hidden]
  total <- sum(visible)
  visible <- visible[order(-as.integer(visible))]
  levels_shown <- names(visible)
  color <- if (length(colors)) {
    unname(as.character(colors[levels_shown]))
  } else {
    rep(NA_character_, length(levels_shown))
  }
  table <- data.frame(
    level = levels_shown,
    n = as.integer(visible),
    pct = if (total > 0) 100 * as.integer(visible) / total else numeric(),
    color = color,
    stringsAsFactors = FALSE
  )
  rows <- nrow(table)
  more <- max(0L, rows - as.integer(max_rows))
  more_cells <- 0L
  if (more > 0L) {
    more_cells <- sum(table$n[-seq_len(max_rows)])
    table <- table[seq_len(max_rows), , drop = FALSE]
  }
  rownames(table) <- NULL
  list(
    table = table,
    groups = as.integer(rows),
    total = as.integer(total),
    more = as.integer(more),
    more_cells = as.integer(more_cells),
    hidden_groups = as.integer(sum(is_hidden)),
    hidden_cells = as.integer(sum(counts[is_hidden]))
  )
}

## Min, median and max of a numeric colour variable over the cells shown, and
## how many of them have a value. NULL without numeric values.
projectionInspectorNumericSummary <- function(values) {
  if (is.null(values) || !is.numeric(values)) {
    return(NULL)
  }
  present <- values[!is.na(values)]
  if (!length(present)) {
    return(NULL)
  }
  list(
    min = min(present),
    median = stats::median(present),
    max = max(present),
    n = length(present),
    n_missing = length(values) - length(present)
  )
}

## For each level, its share of the selected cells beside its share of the
## cells shown (both in percent), largest share of the selection first. The
## top `top` levels; the rest are counted in attr "more".
projectionInspectorSelectionShares <- function(
  selected,
  shown,
  colors = NULL,
  top = 8L
) {
  empty <- data.frame(
    level = character(),
    n = integer(),
    pct_selected = numeric(),
    pct_shown = numeric(),
    color = character(),
    stringsAsFactors = FALSE
  )
  attr(empty, "more") <- 0L
  if (!length(selected) || is.numeric(selected)) {
    return(empty)
  }
  selected <- projectionInspectorLabels(selected)
  shown <- projectionInspectorLabels(shown)
  selected_counts <- table(selected)
  shown_counts <- table(shown)
  levels <- names(selected_counts)
  out <- data.frame(
    level = levels,
    n = as.integer(selected_counts),
    pct_selected = 100 * as.integer(selected_counts) / length(selected),
    pct_shown = if (length(shown)) {
      100 * as.numeric(shown_counts[levels]) / length(shown)
    } else {
      NA_real_
    },
    color = if (length(colors)) {
      unname(as.character(colors[levels]))
    } else {
      NA_character_
    },
    stringsAsFactors = FALSE
  )
  out$pct_shown[is.na(out$pct_shown)] <- 0
  out <- out[order(-out$n, out$level), , drop = FALSE]
  more <- max(0L, nrow(out) - as.integer(top))
  if (more > 0L) {
    out <- out[seq_len(top), , drop = FALSE]
  }
  rownames(out) <- NULL
  attr(out, "more") <- as.integer(more)
  out
}

## A metadata column, or NULL when the table lacks it.
projectionInspectorColumn <- function(metadata, column) {
  if (
    !is.data.frame(metadata) ||
      length(column) != 1L ||
      is.na(column) ||
      !column %in% colnames(metadata)
  ) {
    return(NULL)
  }
  metadata[[column]]
}

## Cell counts as the cards print them.
projectionInspectorCount <- function(n) {
  format(as.integer(n), big.mark = ",", scientific = FALSE, trim = TRUE)
}

## A colour as CSS, or the muted grey the composition card uses for none.
projectionInspectorColor <- function(color) {
  if (
    length(color) != 1L ||
      is.na(color) ||
      !grepl("^(#[0-9A-Fa-f]{3,8}|[a-zA-Z]+|rgba?\\([0-9., ]+\\))$", color)
  ) {
    "#aeb5bb"
  } else {
    color
  }
}

## A level's name behind a dot of its plot colour.
projectionInspectorLevel <- function(level, color) {
  htmltools::span(
    class = "cn-insp-row-label",
    htmltools::span(
      class = "cn-insp-dot",
      style = paste0("background:", projectionInspectorColor(color))
    ),
    level
  )
}

##----------------------------------------------------------------------------##
## The selection over the cells a plot shows, and the Groups and Selection
## cards of a page whose plot draws a known set of cells (Projection, Spatial).
##----------------------------------------------------------------------------##

## The names of the groups the legend hides, from a page's
## <plot_id>_hidden_groups input, when it is for the loaded data set.
projectionInspectorHiddenGroups <- function(request, same_dataset = TRUE) {
  if (!is.list(request) || !isTRUE(same_dataset)) {
    return(character())
  }
  groups <- unlist(request[["groups"]], use.names = FALSE)
  unique(as.character(groups))
}

## The canonical rows of a selection: its rows when reported by row, else
## those its cell names (`barcodes` names the canonical rows) match. NULL when
## the selection identifies its cells by coordinates only.
projectionInspectorSelectionRows <- function(selection, barcodes = NULL) {
  if (!is.data.frame(selection) || !nrow(selection)) {
    return(NULL)
  }
  if ("row" %in% colnames(selection)) {
    rows <- as.integer(selection[["row"]])
    return(unique(rows[!is.na(rows) & rows >= 1L]))
  }
  if ("selection_key" %in% colnames(selection) && length(barcodes)) {
    rows <- match(as.character(selection[["selection_key"]]), barcodes)
    return(unique(rows[!is.na(rows)]))
  }
  NULL
}

## Which rows of `metadata` (the cells of a frame) the browser draws under
## group `filters` (a list: column name, allowed levels). It filters by the
## Viewer Pack codes of each level, and a missing value has none, so a cell
## without a value is never drawn under a filter of its column. A filter whose
## column the table lacks is ignored.
projectionInspectorFilterMask <- function(metadata, filters) {
  n <- if (is.data.frame(metadata)) nrow(metadata) else 0L
  keep <- rep(TRUE, n)
  for (column in names(filters)) {
    if (!column %in% colnames(metadata)) {
      next
    }
    values <- metadata[[column]]
    keep <- keep &
      !is.na(values) &
      as.character(values) %in% as.character(filters[[column]])
  }
  keep
}

## The selection over the cells the plot draws (`visible`, canonical rows):
## how many selected cells it shows, how many it does not, and for a
## categorical `values` (every cell, canonical order) each level's share of
## the selection beside its share of the cells drawn. `selected` NULL: a
## selection of `n_reported` cells known by coordinates only, all drawn.
projectionInspectorSelectionSummary <- function(
  selected,
  visible,
  values = NULL,
  colors = NULL,
  n_reported = length(selected)
) {
  if (is.null(selected)) {
    n <- min(as.integer(n_reported), length(visible))
    return(list(
      n = n,
      n_shown = length(visible),
      n_not_shown = 0L,
      shares = NULL
    ))
  }
  drawn <- selected[selected %in% visible]
  categorical <- !is.null(values) && !is.numeric(values)
  list(
    n = length(drawn),
    n_shown = length(visible),
    n_not_shown = length(selected) - length(drawn),
    shares = if (categorical && length(drawn)) {
      projectionInspectorSelectionShares(
        values[drawn],
        values[visible],
        colors = colors
      )
    }
  )
}

projectionInspectorGroupsCard <- function(groups, variable) {
  caption <- htmltools::p(
    class = "cn-insp-caption",
    "Colour by ",
    htmltools::tags$strong(variable)
  )
  if (isTRUE(groups$numeric)) {
    stats <- groups$summary
    if (is.null(stats)) {
      return(inspectorCard(
        "groups",
        "Groups",
        caption,
        inspectorMuted("No cell shown has a value.")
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
            paste0(
              " (",
              projectionInspectorCount(stats$n_missing),
              " without)"
            )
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
      inspectorMuted("No cells in the groups shown.")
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
    if (groups$hidden_groups > 0L) {
      inspectorMuted(sprintf(
        "%d %s hidden in the legend (%s cells), not counted.",
        groups$hidden_groups,
        if (groups$hidden_groups == 1L) "group" else "groups",
        projectionInspectorCount(groups$hidden_cells)
      ))
    },
    ## tagList, not paste0: paste0 would turn the dot into "<c2><b7>" in a C
    ## locale.
    footer = htmltools::tagList(
      "Cells \u00b7 % of ",
      projectionInspectorCount(groups$total),
      " cells shown"
    )
  )
}

projectionInspectorSelectionCard <- function(
  selection,
  variable = NULL,
  actions = NULL
) {
  if (
    is.null(selection) || (!selection$n && !isTRUE(selection$n_not_shown > 0L))
  ) {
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
      if (selection$n_shown > 0L) {
        htmltools::span(
          class = "cn-insp-muted-inline",
          " \u00b7 ",
          inspectorNum(inspectorFormatPercent(
            100 * selection$n / selection$n_shown
          )),
          " of cells shown"
        )
      }
    ),
    if (isTRUE(selection$n_not_shown > 0L)) {
      inspectorMuted(sprintf(
        "%s selected %s not shown, not counted.",
        projectionInspectorCount(selection$n_not_shown),
        if (selection$n_not_shown == 1L) "cell is" else "cells are"
      ))
    },
    if (is.data.frame(shares) && nrow(shares)) {
      htmltools::tagList(
        htmltools::p(
          class = "cn-insp-caption",
          "Share by ",
          htmltools::tags$strong(variable, .noWS = "after"),
          ": selection vs. shown"
        ),
        htmltools::div(
          class = "cn-insp-rows",
          lapply(seq_len(nrow(shares)), function(i) {
            htmltools::div(
              class = "cn-insp-row",
              `data-level` = shares$level[[i]],
              projectionInspectorLevel(shares$level[[i]], shares$color[[i]]),
              inspectorNum(inspectorFormatPercent(
                shares$pct_selected[[i]]
              )),
              inspectorNum(inspectorFormatPercent(
                shares$pct_shown[[i]]
              )),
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
    projectionInspectorSelectionNote(shares),
    actions,
    footer = if (is.data.frame(shares) && nrow(shares)) {
      "Selection % \u00b7 shown % (tick)"
    }
  )
}

## The level most of a selection belongs to (its shares come largest first),
## or NULL.
inspectorSelectionTopLevel <- function(selection) {
  shares <- selection$shares
  if (!is.data.frame(shares) || !nrow(shares) || !"level" %in% names(shares)) {
    return(NULL)
  }
  level <- as.character(shares$level[[1L]])
  if (is.na(level) || !nzchar(level)) NULL else level
}

## What to do next with a selection, as buttons under the Selection card.
## www/selection-actions.js runs them in the browser with the cells of the
## view `view` (a cell view id; NULL for Linked views): Marker genes of the
## level most of the selection belongs to, Gene expression and Linked views
## with the same cells selected, and the cells' IDs as a CSV file. `skip`
## leaves out the page's own action.
inspectorSelectionActions <- function(
  view = NULL,
  variable = NULL,
  level = NULL,
  skip = character()
) {
  button <- function(action, icon, label, ...) {
    htmltools::tags$button(
      type = "button",
      class = "cn-insp-action",
      `data-selection-action` = action,
      `data-view` = view,
      ...,
      htmltools::tags$i(class = icon, `aria-hidden` = "true"),
      htmltools::span(label)
    )
  }
  htmltools::div(
    class = "cn-insp-actions",
    role = "group",
    `aria-label` = "Next steps for the selection",
    if (!"markers" %in% skip && length(level)) {
      button(
        "markers",
        "fas fa-list-ul",
        paste("Marker genes of", level),
        `data-group-var` = variable,
        `data-level` = level
      )
    },
    if (!"expression" %in% skip) {
      button("expression", "fas fa-signal", "Gene expression of these cells")
    },
    if (!"linked" %in% skip) {
      button("linked", "fas fa-link", "Show in Linked views")
    },
    button("download", "fas fa-download", "Download cell IDs")
  )
}

## One sentence that reads a selection's shares (projectionInspectorSelection-
## Shares(), largest first): which level makes it up and how many times its
## share of the cells shown that is. NULL when no level stands out (under half
## the selection, or not 1.2 times its share).
projectionInspectorSelectionNote <- function(shares) {
  if (!is.data.frame(shares) || !nrow(shares)) {
    return(NULL)
  }
  top <- shares[1L, , drop = FALSE]
  selected <- top$pct_selected[[1L]]
  shown <- top$pct_shown[[1L]]
  if (!is.finite(selected) || !is.finite(shown) || shown <= 0) {
    return(NULL)
  }
  ratio <- selected / shown
  if (selected < 50 || ratio < 1.2) {
    return(NULL)
  }
  htmltools::p(
    class = "cn-insp-note",
    if (selected >= 99.95) {
      sprintf("Only %s, ", top$level[[1L]])
    } else {
      sprintf(
        "Mostly %s (%s), ",
        top$level[[1L]],
        inspectorFormatPercent(selected)
      )
    },
    sprintf("%.1f\u00d7 their share of the cells shown.", ratio)
  )
}
