##----------------------------------------------------------------------------##
## Expression inspector: gene chips and five collapsible cards. Built only
## while the panel is open; every name goes through htmltools tags. The card
## blocks (inspectorCard() and the rest) are in core/inspector_cards.R.
##----------------------------------------------------------------------------##

## "Sampled 20,000 of N cells" when the statistics use a sample.
inspectorSampleNote <- function(sample) {
  if (!isTRUE(sample$sampled)) {
    return(NULL)
  }
  sprintf(
    "Sampled %s of %s cells",
    format(length(sample$cells), big.mark = ","),
    format(sample$n_total, big.mark = ",")
  )
}

inspectorFooter <- function(...) {
  parts <- unlist(list(...))
  if (!length(parts)) NULL else paste(parts, collapse = " \u00b7 ")
}

## The app's selectize control, compact (custom.css .cn-insp-select). The
## card is rebuilt with the current grouping selected, and renderUI unbinds
## the old control before binding the new one, so the value survives a
## re-render without a second binding. Its menu stays inside the card (a
## menu on the page body would outlive every re-render) and the panel
## scrolls to it.
inspectorGroupSelect <- function(id, groups, selected) {
  div(
    class = "cn-insp-select",
    selectizeInput(
      id,
      label = NULL,
      choices = groups,
      selected = selected,
      width = "100%"
    )
  )
}

inspectorChips <- function(genes, active) {
  div(
    class = "cn-insp-genes",
    lapply(genes$present, function(gene) {
      tags$button(
        type = "button",
        class = if (identical(gene, active)) {
          "cn-insp-gene is-active"
        } else {
          "cn-insp-gene"
        },
        `data-input` = "expression_inspector_gene",
        `data-value` = gene,
        `aria-pressed` = if (identical(gene, active)) "true" else "false",
        gene
      )
    }),
    lapply(genes$missing, function(gene) {
      tags$button(
        type = "button",
        class = "cn-insp-gene is-missing",
        `data-input` = "expression_inspector_gene",
        `data-value` = gene,
        disabled = NA,
        gene,
        span(class = "cn-insp-gene-note", "not in this data set")
      )
    })
  )
}

inspectorIntensityCard <- function(values, sample) {
  stats <- inspectorIntensity(values)
  stops <- tryCatch(
    {
      palette <- current_expression_color_defaults()$palette
      inspectorGradientCss(
        expressionColorScale(palette),
        reverse = expressionReverseColorScale(palette)
      )
    },
    error = function(e) NULL
  )
  inspectorCard(
    "intensity",
    "Expression intensity",
    div(
      class = "cn-insp-gradient",
      style = if (!is.null(stops)) paste0("background:", stops)
    ),
    div(
      class = "cn-insp-stats",
      div(
        span(class = "cn-insp-label", "Min"),
        inspectorNum(inspectorFormatNumber(stats$min))
      ),
      div(
        span(class = "cn-insp-label", "Median"),
        inspectorNum(inspectorFormatNumber(stats$median))
      ),
      div(
        span(class = "cn-insp-label", "Max"),
        inspectorNum(inspectorFormatNumber(stats$max))
      )
    ),
    p(
      class = "cn-insp-line",
      "Cells with expr > 0: ",
      inspectorNum(format(stats$n_pos, big.mark = ",")),
      " (",
      inspectorNum(inspectorFormatPercent(stats$pct_pos)),
      ")"
    ),
    footer = inspectorFooter(inspectorSampleNote(sample))
  )
}

inspectorTargetCard <- function(gene, biotype, hit) {
  identity <- p(
    class = "cn-insp-identity",
    span(class = "cn-insp-symbol", gene),
    if (length(biotype)) {
      span(class = "cn-insp-biotype", gsub("_", " ", biotype, fixed = TRUE))
    }
  )
  if (is.null(hit)) {
    return(inspectorCard(
      "target",
      "Target gene",
      identity,
      inspectorMuted("Not a marker gene in the saved results.")
    ))
  }
  row <- function(label, value) {
    div(
      class = "cn-insp-kv",
      span(class = "cn-insp-label", label),
      inspectorNum(value)
    )
  }
  inspectorCard(
    "target",
    "Target gene",
    identity,
    p(
      class = "cn-insp-line",
      "Marker of ",
      tags$strong(if (is.na(hit$level)) hit$grouping else hit$level),
      if (!is.na(hit$level)) {
        span(class = "cn-insp-muted-inline", paste0(" (", hit$grouping, ")"))
      }
    ),
    div(
      class = "cn-insp-kvs",
      row("Adj. p-value", inspectorFormatP(hit$padj)),
      row("Avg log2FC", inspectorFormatNumber(hit$logfc)),
      row("Pct in group", inspectorFormatPercent(hit$pct1)),
      row("Pct outside", inspectorFormatPercent(hit$pct2))
    ),
    tags$button(
      type = "button",
      id = "expression_inspector_open_markers",
      class = "cn-insp-link action-button",
      "Open in Marker genes"
    ),
    footer = inspectorFooter(paste("Method:", hit$method))
  )
}

inspectorMore <- function(table) {
  more <- attr(table, "more")
  if (length(more) && more > 0L) {
    p(class = "cn-insp-muted", sprintf("+%d more", more))
  }
}

inspectorClusterCard <- function(table, groups, group, sample) {
  top <- max(table$mean, 0)
  inspectorCard(
    "by-cluster",
    "Expression by cluster",
    inspectorGroupSelect("expression_inspector_cluster_group", groups, group),
    if (!nrow(table)) {
      inspectorMuted("No cells in the groups shown.")
    } else {
      div(
        class = "cn-insp-rows",
        lapply(seq_len(nrow(table)), function(i) {
          div(
            class = if (i == 1L) "cn-insp-row is-top" else "cn-insp-row",
            span(class = "cn-insp-row-label", table$level[[i]]),
            inspectorBar(if (top > 0) table$mean[[i]] / top else 0),
            inspectorNum(inspectorFormatNumber(table$mean[[i]])),
            inspectorNum(inspectorFormatPercent(table$pct_pos[[i]]))
          )
        }),
        inspectorMore(table)
      )
    },
    footer = inspectorFooter(
      "Mean \u00b7 % cells > 0",
      inspectorSampleNote(sample)
    )
  )
}

inspectorSampleCard <- function(by_sample, groups, group, sample) {
  table <- by_sample$table
  axis <- max(table$q3, table$median, 0)
  position <- function(x) if (axis > 0) 100 * x / axis else 0
  inspectorCard(
    "by-sample",
    "Expression by sample group",
    inspectorGroupSelect("expression_inspector_sample_group", groups, group),
    if (!nrow(table)) {
      inspectorMuted("No cells in the groups shown.")
    } else {
      div(
        class = "cn-insp-rows",
        lapply(seq_len(nrow(table)), function(i) {
          div(
            class = "cn-insp-row",
            span(class = "cn-insp-row-label", table$level[[i]]),
            div(
              class = "cn-insp-box",
              span(
                class = "cn-insp-box-iqr",
                style = sprintf(
                  "left:%.1f%%;width:%.1f%%",
                  position(table$q1[[i]]),
                  position(table$q3[[i]]) - position(table$q1[[i]])
                )
              ),
              span(
                class = "cn-insp-box-median",
                style = sprintf("left:%.1f%%", position(table$median[[i]]))
              )
            ),
            inspectorNum(inspectorFormatNumber(table$median[[i]])),
            span(
              class = "cn-insp-iqr",
              "[",
              inspectorNum(inspectorFormatNumber(table$q1[[i]])),
              ", ",
              inspectorNum(inspectorFormatNumber(table$q3[[i]])),
              "]"
            )
          )
        }),
        inspectorMore(table)
      )
    },
    footer = inspectorFooter(
      "Median \u00b7 IQR",
      if (!is.na(by_sample$p)) {
        paste("Kruskal\u2013Wallis p =", inspectorFormatP(by_sample$p))
      },
      inspectorSampleNote(sample)
    )
  )
}

inspectorCoexpressionCard <- function(coexpression, sample) {
  table <- coexpression$table
  inspectorCard(
    "coexpression",
    "Gene co-expression",
    if (!nrow(table)) {
      inspectorMuted(
        if (identical(coexpression$source, "dataset")) {
          "No gene varies with this one in the cells shown."
        } else {
          "Select more genes to compare their co-expression with this one."
        }
      )
    } else {
      div(
        class = "cn-insp-rows",
        lapply(seq_len(nrow(table)), function(i) {
          r <- table$r[[i]]
          div(
            class = "cn-insp-row",
            span(class = "cn-insp-row-label", table$gene[[i]]),
            span(
              class = paste(
                "cn-insp-num cn-insp-r",
                if (r >= 0) "is-positive" else "is-negative"
              ),
              sprintf("%+.2f", r)
            ),
            inspectorNum(inspectorFormatNumber(table$mean[[i]])),
            inspectorNum(inspectorFormatPercent(table$pct_pos[[i]]))
          )
        })
      )
    },
    footer = inspectorFooter(
      paste0(
        "Top ",
        coexpression$n,
        if (identical(coexpression$source, "dataset")) {
          paste0(" most expressed genes (", coexpression$grouping, ")")
        } else {
          " expressed selected genes"
        },
        " \u00b7 Spearman \u00b7 n = ",
        format(length(sample$cells), big.mark = ","),
        " cells"
      ),
      inspectorSampleNote(sample)
    )
  )
}

output[["expression_inspector_UI"]] <- renderUI({
  req(expression_inspector_is_open())
  genes <- expression_inspector_genes()
  gene <- expression_inspector_gene()
  if (is.null(gene)) {
    return(tagList(
      if (length(genes$missing)) inspectorChips(genes, NULL),
      inspectorMuted("Select a gene to inspect its expression.")
    ))
  }
  sample <- expression_inspector_cells()
  groups <- tryCatch(as.character(getGroups()), error = function(e) character())
  tagList(
    inspectorChips(genes, gene),
    inspectorSafeCard(
      "intensity",
      "Expression intensity",
      inspectorIntensityCard(expression_inspector_values(), sample)
    ),
    inspectorSafeCard(
      "target",
      "Target gene",
      inspectorTargetCard(
        gene,
        expression_inspector_biotype(),
        expression_inspector_marker_hit()
      )
    ),
    inspectorSafeCard(
      "by-cluster",
      "Expression by cluster",
      inspectorClusterCard(
        expression_inspector_by_cluster(),
        groups,
        expression_inspector_cluster_group(),
        sample
      )
    ),
    inspectorSafeCard(
      "by-sample",
      "Expression by sample group",
      inspectorSampleCard(
        expression_inspector_by_sample(),
        groups,
        expression_inspector_sample_group(),
        sample
      )
    ),
    inspectorSafeCard(
      "coexpression",
      "Gene co-expression",
      inspectorCoexpressionCard(expression_inspector_coexpression(), sample)
    )
  )
})
outputOptions(output, "expression_inspector_UI", suspendWhenHidden = TRUE)

observeEvent(input[["expression_inspector_open_markers"]], {
  updateTabItems(session, "sidebar", selected = "markerGenes")
})
