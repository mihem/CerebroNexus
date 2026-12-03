##----------------------------------------------------------------------------##
## Tab: Marker genes
##----------------------------------------------------------------------------##

## Overview above the marker table: a subgroup rail, a summary line and a
## volcano strip of the rows the table shows. It reads only columns the stored
## table has; a method whose table lacks a gene, fold-change or adjusted
## p-value column gets no overview, and the table is unchanged either way.
markerOverviewColumn <- function(results_df, candidates) {
  hit <- candidates[candidates %in% colnames(results_df)]
  if (length(hit)) hit[[1L]] else NULL
}

markerOverviewColumns <- function(results_df) {
  if (!is.data.frame(results_df)) {
    return(NULL)
  }
  columns <- list(
    gene = markerOverviewColumn(
      results_df,
      c("gene", "genes", "feature", "gene_name", "symbol")
    ),
    logfc = markerOverviewColumn(
      results_df,
      c("avg_log2FC", "avg_logFC", "log2FC", "logFC", "log2FoldChange")
    ),
    padj = markerOverviewColumn(
      results_df,
      c("p_val_adj", "padj", "FDR", "adj.P.Val", "qval")
    ),
    pct1 = markerOverviewColumn(results_df, c("pct.1", "pct_1")),
    pct2 = markerOverviewColumn(results_df, c("pct.2", "pct_2")),
    surface = markerOverviewColumn(results_df, "on_cell_surface")
  )
  numeric_ok <- function(column) {
    is.null(column) || is.numeric(results_df[[column]])
  }
  if (
    is.null(columns$gene) ||
      is.null(columns$logfc) ||
      is.null(columns$padj) ||
      !is.numeric(results_df[[columns$logfc]]) ||
      !is.numeric(results_df[[columns$padj]]) ||
      !numeric_ok(columns$pct1) ||
      !numeric_ok(columns$pct2)
  ) {
    return(NULL)
  }
  columns
}

## One row per marker with the overview's fields; the group is the table's
## first column when the table is grouped. Rows without a fold change or an
## adjusted p-value are left out.
markerOverviewRows <- function(results_df, columns, grouped) {
  value <- function(column) {
    if (is.null(column)) rep(NA, nrow(results_df)) else results_df[[column]]
  }
  rows <- data.frame(
    group = if (isTRUE(grouped)) {
      as.character(results_df[[1L]])
    } else {
      rep(NA_character_, nrow(results_df))
    },
    gene = as.character(value(columns$gene)),
    logfc = as.numeric(value(columns$logfc)),
    padj = as.numeric(value(columns$padj)),
    pct1 = as.numeric(value(columns$pct1)),
    pct2 = as.numeric(value(columns$pct2)),
    surface = as.logical(value(columns$surface)),
    stringsAsFactors = FALSE
  )
  rows[
    !is.na(rows$logfc) & !is.na(rows$padj) & !is.na(rows$gene),
    ,
    drop = FALSE
  ]
}

## -log10 of the adjusted p-value. A stored 0 sits just above the most
## significant non-zero value instead of at infinity.
markerOverviewSignificance <- function(padj) {
  positive <- padj[padj > 0]
  ceiling_value <- if (length(positive)) {
    -log10(min(positive)) * 1.05
  } else {
    1
  }
  ifelse(padj > 0, -log10(padj), ceiling_value)
}

markerFormatP <- function(x) {
  formatC(x, format = "e", digits = 2)
}

markerOverviewSummary <- function(rows, columns) {
  top_fc <- rows[which.max(rows$logfc), , drop = FALSE]
  top_p <- rows[which.min(rows$padj), , drop = FALSE]
  item <- function(label, value, detail = NULL) {
    cerebroResultStat(label, value, detail, prefix = "cn-mk")
  }
  div(
    class = "cn-mk-summary",
    item("Markers", format(nrow(rows), big.mark = ",")),
    item(
      paste("Max", columns$logfc),
      formatC(top_fc$logfc, format = "f", digits = 3),
      top_fc$gene
    ),
    item(paste("Min", columns$padj), markerFormatP(top_p$padj), top_p$gene),
    if (!is.null(columns$surface)) {
      item(
        "On cell surface",
        format(sum(rows$surface %in% TRUE), big.mark = ",")
      )
    }
  )
}

## The volcano strip: fold change across, significance up. Drawn as inline SVG
## so it needs no plotting library; each point carries its row key for the
## gene panel.
markerOverviewVolcano <- function(
  rows,
  columns,
  width = 720,
  height = 220,
  max_points = 3000L,
  labels = 6L
) {
  rows$significance <- markerOverviewSignificance(rows$padj)
  rows <- rows[order(-rows$significance, -abs(rows$logfc)), , drop = FALSE]
  shown <- utils::head(rows, max_points)
  ## Room for the axis titles: x below the ticks, y turned along the left.
  margin <- c(top = 12, right = 14, bottom = 40, left = 58)
  x_range <- range(c(0, shown$logfc))
  if (diff(x_range) == 0) {
    x_range <- x_range + c(-1, 1)
  }
  y_range <- c(0, max(shown$significance, 1))
  x_of <- function(x) {
    margin[["left"]] +
      (x - x_range[[1L]]) /
        diff(x_range) *
        (width - margin[["left"]] - margin[["right"]])
  }
  y_of <- function(y) {
    height -
      margin[["bottom"]] -
      (y - y_range[[1L]]) /
        diff(y_range) *
        (height - margin[["top"]] - margin[["bottom"]])
  }
  esc <- htmltools::htmlEscape
  points <- sprintf(
    '<circle class="cn-mk-pt" cx="%.1f" cy="%.1f" r="3" data-vx="%s" data-vy="%s" data-key="%s"><title>%s  %s %.3f  %s %s</title></circle>',
    x_of(shown$logfc),
    y_of(shown$significance),
    format(shown$logfc, digits = 15, trim = TRUE),
    format(shown$significance, digits = 15, trim = TRUE),
    esc(markerOverviewKey(shown$group, shown$gene), attribute = TRUE),
    esc(shown$gene),
    esc(columns$logfc),
    shown$logfc,
    esc(columns$padj),
    markerFormatP(shown$padj)
  )
  top <- markerOverviewLabelRows(
    shown,
    x_of(shown$logfc),
    y_of(shown$significance),
    labels,
    right = width - margin[["right"]]
  )
  ## A label that would run past the right edge sits left of its point.
  label_x <- x_of(top$logfc)
  flip <- label_x + 5 + 7 * nchar(top$gene) > width - margin[["right"]]
  label_text <- sprintf(
    '<text class="cn-mk-pt-label" x="%.1f" y="%.1f" text-anchor="%s" data-vx="%s" data-vy="%s">%s</text>',
    ifelse(flip, label_x - 5, label_x + 5),
    y_of(top$significance) - 4,
    ifelse(flip, "end", "start"),
    format(top$logfc, digits = 15, trim = TRUE),
    format(top$significance, digits = 15, trim = TRUE),
    esc(top$gene)
  )
  x_ticks <- pretty(x_range, n = 5)
  x_ticks <- x_ticks[x_ticks >= x_range[[1L]] & x_ticks <= x_range[[2L]]]
  y_ticks <- pretty(y_range, n = 3)
  y_ticks <- y_ticks[y_ticks <= y_range[[2L]]]
  grid_ticks <- y_ticks[y_ticks > 0]
  axes <- c(
    sprintf(
      '<line class="cn-mk-axis" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f" data-vy="0"/>',
      margin[["left"]],
      width - margin[["right"]],
      y_of(0),
      y_of(0)
    ),
    if (length(grid_ticks)) {
      sprintf(
        '<line class="cn-mk-grid" x1="%.1f" x2="%.1f" y1="%.1f" y2="%.1f" data-vy="%s"/>',
        margin[["left"]],
        width - margin[["right"]],
        y_of(grid_ticks),
        y_of(grid_ticks),
        format(grid_ticks, digits = 15, trim = TRUE)
      )
    },
    sprintf(
      '<text class="cn-mk-tick" x="%.1f" y="%.1f" text-anchor="middle" data-vx="%s">%s</text>',
      x_of(x_ticks),
      height - margin[["bottom"]] + 15,
      format(x_ticks, digits = 15, trim = TRUE),
      format(x_ticks)
    ),
    sprintf(
      '<text class="cn-mk-tick" x="%.1f" y="%.1f" text-anchor="end" data-vy="%s">%s</text>',
      margin[["left"]] - 6,
      y_of(y_ticks) + 3,
      format(y_ticks, digits = 15, trim = TRUE),
      format(y_ticks)
    ),
    ## Axis titles name the columns plotted, as the table heads them.
    sprintf(
      '<text class="cn-mk-axis-title" x="%.1f" y="%.1f" text-anchor="middle" data-axis="x">%s</text>',
      (margin[["left"]] + width - margin[["right"]]) / 2,
      height - 4,
      esc(columns$logfc)
    ),
    sprintf(
      '<text class="cn-mk-axis-title" x="%.1f" y="%.1f" text-anchor="middle" transform="rotate(-90 %.1f %.1f)" data-axis="y">%s</text>',
      14,
      (margin[["top"]] + height - margin[["bottom"]]) / 2,
      14,
      (margin[["top"]] + height - margin[["bottom"]]) / 2,
      esc(sprintf("\u2212log10(%s)", columns$padj))
    )
  )
  svg <- sprintf(
    paste0(
      '<svg class="cn-mk-volcano-svg" viewBox="0 0 %d %d" role="img" aria-label="%s"',
      ' data-x-range="%s" data-y-max="%s" data-margin="%s">%s%s%s</svg>'
    ),
    as.integer(width),
    as.integer(height),
    esc(
      sprintf(
        "%s against -log10 %s for %d markers",
        columns$logfc,
        columns$padj,
        nrow(rows)
      ),
      attribute = TRUE
    ),
    ## The data ranges and margins, for the page script to lay the plot out
    ## again at the size of its well (UI.R, layoutVolcano()).
    paste(format(x_range, digits = 15, trim = TRUE), collapse = " "),
    format(y_range[[2L]], digits = 15, trim = TRUE),
    paste(margin[c("top", "right", "bottom", "left")], collapse = " "),
    paste(axes, collapse = ""),
    paste(points, collapse = ""),
    paste(label_text, collapse = "")
  )
  div(
    class = "cn-mk-volcano",
    div(
      class = "cn-mk-volcano-head",
      tags$span(
        class = "cn-mk-volcano-title",
        "Volcano plot"
      ),
      if (nrow(rows) > nrow(shown)) {
        tags$span(
          class = "cn-mk-volcano-note",
          sprintf(
            "%s most significant of %s shown",
            format(nrow(shown), big.mark = ","),
            format(nrow(rows), big.mark = ",")
          )
        )
      }
    ),
    HTML(svg)
  )
}

## The most significant points that get a gene label, skipping any whose
## label would overlap one already placed. A label runs right of its point,
## or left of it where it would pass `right` (labels run ~7 px per character).
markerOverviewLabelRows <- function(shown, x, y, labels, right = Inf) {
  width <- 7 * nchar(shown$gene)
  flip <- x + 5 + width > right
  left <- ifelse(flip, x - 5 - width, x + 5)
  placed <- integer()
  for (i in seq_len(nrow(shown))) {
    if (length(placed) >= labels) {
      break
    }
    clash <- any(
      left[placed] < left[[i]] + width[[i]] + 4 &
        left[[i]] < left[placed] + width[placed] + 4 &
        abs(y[placed] - y[[i]]) < 12
    )
    if (!clash) {
      placed <- c(placed, i)
    }
  }
  shown[placed, , drop = FALSE]
}

## A row's key in the overview: its gene, prefixed by its group when the
## table is grouped (the same gene can be a marker of several groups).
markerOverviewKey <- function(group, gene) {
  ifelse(is.na(group), gene, paste0(group, "\t", gene))
}

## Subgroup rail: one button per subgroup with its marker count; it drives the
## existing subgroup selector, which stays the single source of the filter.
markerOverviewRail <- function(results_df, current) {
  cerebroResultRail(results_df, current, prefix = "cn-mk")
}

## Rows for the gene panel, as JSON the page script reads on demand.
markerOverviewData <- function(rows, columns, group_column) {
  rows$rank <- rank(rows$padj, ties.method = "min")
  rows$key <- markerOverviewKey(rows$group, rows$gene)
  payload <- list(
    columns = columns[!vapply(columns, is.null, logical(1))],
    group_column = group_column,
    total = nrow(rows),
    rows = lapply(seq_len(nrow(rows)), function(i) {
      row <- as.list(rows[i, , drop = FALSE])
      row[vapply(row, function(x) is.na(x), logical(1))] <- NULL
      row
    })
  )
  json <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    digits = NA,
    null = "null"
  )
  ## Keep "</script>" in a gene name from closing the element.
  tags$script(
    type = "application/json",
    class = "cn-mk-data",
    HTML(gsub("</", "<\\/", json, fixed = TRUE))
  )
}

## How many rows the marker table shows, and for which subgroup.
markerOverviewShowing <- function(n, grouped, subgroup) {
  cerebroResultShowing(n, grouped, subgroup, noun = "markers", prefix = "cn-mk")
}

markerOverviewUI <- function(results_df, grouped, show_all, subgroup) {
  columns <- markerOverviewColumns(results_df)
  if (is.null(columns) || !nrow(results_df)) {
    return(NULL)
  }
  filtered <- isTRUE(grouped) && !isTRUE(show_all) && length(subgroup) == 1L
  shown_df <- if (filtered) {
    results_df[as.character(results_df[[1L]]) == subgroup, , drop = FALSE]
  } else {
    results_df
  }
  rows <- markerOverviewRows(shown_df, columns, grouped)
  if (!nrow(rows)) {
    return(NULL)
  }
  div(
    class = "cn-mk-overview",
    if (filtered) markerOverviewRail(results_df, subgroup),
    div(
      class = "cn-mk-overview-body",
      markerOverviewSummary(rows, columns),
      markerOverviewVolcano(rows, columns)
    ),
    markerOverviewData(
      rows,
      columns,
      if (isTRUE(grouped)) colnames(results_df)[[1L]] else NULL
    ),
    markerOverviewShowing(
      nrow(shown_df),
      grouped,
      if (filtered) subgroup
    )
  )
}

marker_genes_page <- cerebroResultPageServer(
  input,
  output,
  session,
  "marker_genes",
  methods = getMethodsForMarkerGenes,
  groups = getGroupsWithMarkerGenes,
  results = getMarkerGenes,
  messages = list(
    no_methods = "No marker-gene methods available.",
    not_included = "Marker-gene results are not included in this data set. Choose a data set that includes marker-gene results.",
    no_groups = "No marker results. Choose another method.",
    no_results = "No marker results for this grouping. Choose another method or grouping."
  ),
  statuses = list(
    no_markers_found = "No marker genes meet the saved thresholds. Choose another method or grouping."
  )
)

output[["marker_genes_overview_UI"]] <- renderUI({
  result <- marker_genes_page$result()
  req(is.data.frame(result), nrow(result) > 0L)
  grouped <- colnames(result)[[1L]] %in% getGroups()
  show_all <- isTRUE(marker_genes_page$show_all())
  subgroup <- if (grouped && !show_all) marker_genes_page$subgroup()
  markerOverviewUI(result, grouped, show_all, subgroup)
})

## "Show in Gene expression" in the gene panel opens that tab; the page script
## puts the gene in its selector once the selector is ready.
observeEvent(
  input[["marker_genes_open_gene"]],
  {
    gene <- as.character(input[["marker_genes_open_gene"]][["gene"]])
    req(length(gene) == 1L, !is.na(gene), nzchar(gene))
    updateTabItems(session, "sidebar", selected = "geneExpression")
  },
  ignoreInit = TRUE
)

cerebroRegisterInfo(input, "marker_genes_info", marker_genes_info)

marker_genes_info <- list(
  title = "Marker genes",
  text = HTML(paste0(
    "
    Shown here are the marker genes identified for each group - resembling bulk RNA-seq. These genes should help to functionally interpret the role of a given group of cells or find new markers to purify it.<br>
    CerebroNexus performs this analysis with the 'FindAllMarkers()' function by Seurat, which compares each group to all other groups combined. Only genes that pass thresholds for log-fold change, the percentage of cells that express the gene, p-value, and adjusted p-values are reported. Statistical analysis can be done using different tests Finally, if data is available, the last column reports for each gene if it is associated with gene ontology term GO:0009986 which is an indicator that the respective gene is present on the cell surface (which could make it more interesting to purify a given population).<br>
    Results from other methods and tools can be manually added to the Cerebro object in which case the description above might not be applicable.
    <h4>Overview</h4>
    Above the table, buttons switch between subgroups and show how many markers each has. The strip plots each marker's fold change against its adjusted p-value on a -log10 scale; the most significant genes are labelled. Click a point or a table row to open the gene panel with that row's values and a shortcut to the gene in the Gene expression tab.
    <h4>Options</h4>
    <b>All subgroups (no pre-filtering)</b><br>
    When active, the subgroup section element will disappear and instead the table will be shown for all subgroups. Subgroups can still be selected through the dedicated column filter, which also allows to select multiple subgroups at once. While using the column filter is more elegant, it can become laggy with very large tables, hence to option to filter the table beforehand. Please note that this feature only works if the first column was recognized as holding assignments to one of the grouping variables, e.g. 'sample' or 'clusters', otherwise your choice here will be ignored and the whole table shown without pre-filtering.<br>",
    cerebroTableOptionsHelp(short_labels = TRUE)
  ))
)
