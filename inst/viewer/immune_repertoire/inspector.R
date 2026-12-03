##----------------------------------------------------------------------------##
## Immune repertoire inspector: the receptor's cells, their clone expansion,
## the largest clonotypes and the Clonal projection's selection, as collapsible
## cards beside the page's figures (cerebroInspectorLayout in UI.R, blocks of
## core/inspector_cards.R and core/inspector_groups.R).
##
## The cards describe what the Clonal projection draws: the receptor of its
## toolbar, clones by CTgene, a cell's first row of the receptor with a clone
## (ir_clonal_frame_cells() in encode.R), expansion levels by clone size over
## those cells (IR_CLONE_BINS) in the projection's colours. Nothing here runs
## while the panel is collapsed.
##----------------------------------------------------------------------------##

## The cells of `receptor` (canonical rows) with their clone of `clone_col`:
## a cell's first row of the receptor with a clone, as the Clonal projection
## takes it. `size` is the clone's number of such cells, `level` its expansion
## level (a position in `bins`, as findInterval(left.open = TRUE) cuts it).
irInspectorReceptorCells <- function(
  encoded,
  receptor,
  clone_col = "CTgene",
  bins = c(0, 1, 5, 20, 100, Inf)
) {
  empty <- data.frame(
    cell = integer(),
    clone = integer(),
    size = integer(),
    level = integer()
  )
  clone <- encoded$clones[[clone_col]]$both
  if (is.null(clone) || !length(clone)) {
    return(empty)
  }
  blank <- encoded$blank[[clone_col]]
  if (is.null(blank)) {
    blank <- NA_integer_
  }
  bit <- if (identical(receptor, "BCR")) 2L else 1L
  rows <- which(
    bitwAnd(as.integer(encoded$receptor), bit) > 0L &
      !is.na(clone) &
      (is.na(blank) | clone != blank) &
      !is.na(encoded$cell)
  )
  rows <- rows[!duplicated(encoded$cell[rows])]
  if (!length(rows)) {
    return(empty)
  }
  clones <- clone[rows]
  ids <- match(clones, unique(clones))
  size <- tabulate(ids)[ids]
  data.frame(
    cell = as.integer(encoded$cell[rows]),
    clone = as.integer(clones),
    size = as.integer(size),
    level = findInterval(size, bins, left.open = TRUE)
  )
}

## Cells per expansion level, every level (`labels`) listed, with `colors`.
irInspectorExpansion <- function(level, labels, colors = NULL) {
  n <- tabulate(level, nbins = length(labels))
  total <- sum(n)
  data.frame(
    level = labels,
    n = as.integer(n),
    pct = if (total > 0) 100 * n / total else rep(0, length(labels)),
    color = if (length(colors)) {
      unname(as.character(colors[labels]))
    } else {
      NA_character_
    },
    stringsAsFactors = FALSE
  )
}

## The `top` clones with the most cells: id, cells, share of the cells.
irInspectorTopClones <- function(clone, top = 8L) {
  if (!length(clone)) {
    return(data.frame(clone = integer(), n = integer(), pct = numeric()))
  }
  counts <- table(clone)
  counts <- counts[order(-as.integer(counts), as.integer(names(counts)))]
  counts <- utils::head(counts, top)
  data.frame(
    clone = as.integer(names(counts)),
    n = as.integer(counts),
    pct = 100 * as.integer(counts) / length(clone)
  )
}

## The selection (canonical rows) among the cells shown: how many, how many
## carry the receptor, their expansion levels beside all the receptor's cells,
## and their largest clones.
irInspectorSelectionSummary <- function(
  selected,
  receptor_cells,
  labels,
  colors = NULL
) {
  selected <- unique(as.integer(selected))
  selected <- selected[!is.na(selected)]
  carried <- receptor_cells[receptor_cells$cell %in% selected, , drop = FALSE]
  list(
    n = length(selected),
    n_receptor = nrow(carried),
    shares = if (nrow(carried)) {
      shares <- projectionInspectorSelectionShares(
        factor(labels[carried$level], levels = labels),
        factor(labels[receptor_cells$level], levels = labels),
        colors = colors
      )
      ## In expansion order, not by share.
      shares[order(match(shares$level, labels)), , drop = FALSE]
    },
    top = irInspectorTopClones(carried$clone, top = 3L)
  )
}

##----------------------------------------------------------------------------##
## Card markup. Every name goes through htmltools tags.
##----------------------------------------------------------------------------##

irInspectorDef <- function(label, ...) {
  htmltools::div(
    class = "cn-insp-def",
    htmltools::span(class = "cn-insp-def-label", label),
    htmltools::span(class = "cn-insp-def-value", ...)
  )
}

## `summary`: receptor, samples, n_cells (receptor cells), n_total (cells of
## the data set), clonotypes, expanded (cells of clones larger than one).
irInspectorRepertoireCard <- function(summary) {
  share <- function(n, of) {
    if (length(of) && of > 0L) {
      htmltools::span(
        class = "cn-insp-muted-inline",
        " \u00b7 ",
        inspectorNum(inspectorFormatPercent(100 * n / of))
      )
    }
  }
  inspectorCard(
    "repertoire",
    "Repertoire",
    htmltools::div(
      class = "cn-insp-defs",
      irInspectorDef("Receptor", summary$receptor),
      if (length(summary$samples)) {
        irInspectorDef("Samples", inspectorNum(summary$samples))
      },
      irInspectorDef(
        paste("Cells with", summary$receptor),
        inspectorNum(projectionInspectorCount(summary$n_cells)),
        if (length(summary$n_total)) {
          htmltools::tagList(
            " / ",
            inspectorNum(projectionInspectorCount(summary$n_total)),
            share(summary$n_cells, summary$n_total)
          )
        }
      ),
      irInspectorDef(
        "Clonotypes",
        inspectorNum(projectionInspectorCount(summary$clonotypes))
      ),
      irInspectorDef(
        "In expanded clones",
        inspectorNum(projectionInspectorCount(summary$expanded)),
        share(summary$expanded, summary$n_cells)
      )
    ),
    footer = "Clones by CTgene, as the Clonal projection"
  )
}

irInspectorExpansionCard <- function(expansion, receptor) {
  top <- if (nrow(expansion)) max(expansion$pct) else 0
  inspectorCard(
    "expansion",
    "Clone expansion",
    htmltools::div(
      class = "cn-insp-rows",
      lapply(seq_len(nrow(expansion)), function(i) {
        htmltools::div(
          class = "cn-insp-row",
          `data-level` = expansion$level[[i]],
          projectionInspectorLevel(expansion$level[[i]], expansion$color[[i]]),
          inspectorNum(projectionInspectorCount(expansion$n[[i]])),
          inspectorNum(inspectorFormatPercent(expansion$pct[[i]])),
          inspectorBar(
            if (top > 0) expansion$pct[[i]] / top else 0,
            color = projectionInspectorColor(expansion$color[[i]])
          )
        )
      })
    ),
    footer = htmltools::tagList(
      "Cells \u00b7 % of ",
      projectionInspectorCount(sum(expansion$n)),
      " cells with ",
      receptor
    )
  )
}

## `top`: irInspectorTopClones() with a `name` per clone (NA when unknown).
irInspectorClonesCard <- function(top, n_clonotypes = NULL) {
  if (!nrow(top)) {
    return(inspectorCard(
      "clones",
      "Largest clonotypes",
      inspectorMuted("No clonotypes.")
    ))
  }
  largest <- max(top$pct)
  inspectorCard(
    "clones",
    "Largest clonotypes",
    count = if (length(n_clonotypes)) projectionInspectorCount(n_clonotypes),
    htmltools::div(
      class = "cn-insp-rows",
      lapply(seq_len(nrow(top)), function(i) {
        name <- top$name[[i]]
        if (is.null(name) || is.na(name) || !nzchar(name)) {
          name <- paste0("Clone ", top$clone[[i]])
        }
        htmltools::div(
          class = "cn-insp-row",
          htmltools::span(
            class = "cn-insp-row-label",
            title = name,
            name
          ),
          inspectorNum(projectionInspectorCount(top$n[[i]])),
          inspectorNum(inspectorFormatPercent(top$pct[[i]])),
          inspectorBar(if (largest > 0) top$pct[[i]] / largest else 0)
        )
      })
    ),
    footer = "Cells \u00b7 % of the receptor's cells"
  )
}

irInspectorSelectionCard <- function(
  selection,
  receptor,
  actions = NULL
) {
  if (is.null(selection) || !selection$n) {
    return(inspectorCard(
      "selection",
      "Selection",
      inspectorMuted(
        "Use lasso or box select on the Clonal projection to select cells."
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
      " cells selected \u00b7 ",
      inspectorNum(projectionInspectorCount(selection$n_receptor)),
      paste(" with", receptor)
    ),
    if (is.data.frame(shares) && nrow(shares)) {
      htmltools::tagList(
        htmltools::p(
          class = "cn-insp-caption",
          "Expansion: selection vs. all cells with ",
          receptor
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
        )
      )
    },
    if (nrow(selection$top)) {
      htmltools::tagList(
        htmltools::p(class = "cn-insp-caption", "Largest clonotypes selected"),
        htmltools::div(
          class = "cn-insp-rows",
          lapply(seq_len(nrow(selection$top)), function(i) {
            name <- selection$top$name[[i]]
            if (is.null(name) || is.na(name) || !nzchar(name)) {
              name <- paste0("Clone ", selection$top$clone[[i]])
            }
            htmltools::div(
              class = "cn-insp-row",
              htmltools::span(
                class = "cn-insp-row-label",
                title = name,
                name
              ),
              inspectorNum(projectionInspectorCount(selection$top$n[[i]])),
              inspectorNum(inspectorFormatPercent(selection$top$pct[[i]])),
              inspectorBar(selection$top$pct[[i]] / 100)
            )
          })
        )
      )
    },
    actions,
    footer = if (is.data.frame(shares) && nrow(shares)) {
      "Selection % \u00b7 all cells % (tick)"
    }
  )
}

##----------------------------------------------------------------------------##
## Reactives and output. Each waits for the panel to be open (input
## "ir_inspector_open", set by the browser).
##----------------------------------------------------------------------------##

ir_inspector_is_open <- function() {
  isTRUE(input[["ir_inspector_open"]])
}

## The Clonal projection's receptor (its toolbar, else the first present).
ir_inspector_receptor <- reactive({
  req(ir_inspector_is_open())
  ir_param("ir_p_umap_receptor", {
    choices <- ir_receptor_types()
    if (length(choices)) unname(choices[[1L]]) else NULL
  })
})

## The encoding the Clonal projection reads (while another process still
## encodes the repertoire, the Pack's index of the receptor's cells).
ir_inspector_encoded <- reactive({
  receptor <- ir_inspector_receptor()
  req(receptor)
  tryCatch(ir_encoded(), validation = function(error) {
    ir_clonal_umap_packed(receptor, "CTgene", error)
  })
})

ir_inspector_cells <- reactive({
  encoded <- ir_inspector_encoded()
  req(!is.null(encoded))
  irInspectorReceptorCells(
    encoded,
    ir_inspector_receptor(),
    "CTgene",
    IR_CLONE_BINS
  )
})

## Names of `ids` of CTgene, NA when the encoding cannot name them.
ir_inspector_clone_names <- function(ids) {
  if (!length(ids)) {
    return(character())
  }
  names <- tryCatch(
    as.character(ir_clone_names(ir_inspector_encoded(), "CTgene", "both", ids)),
    error = function(e) NULL
  )
  if (length(names) != length(ids)) rep(NA_character_, length(ids)) else names
}

ir_inspector_summary <- reactive({
  cells <- ir_inspector_cells()
  encoded <- ir_inspector_encoded()
  list(
    receptor = ir_inspector_receptor(),
    samples = if (length(encoded$samples)) length(encoded$samples),
    n_cells = nrow(cells),
    n_total = tryCatch(
      nrow(viewerProjectionFirstFrameMetadata()),
      error = function(e) NULL
    ),
    clonotypes = length(unique(cells$clone)),
    expanded = sum(cells$size > 1L)
  )
})

ir_inspector_top <- reactive({
  top <- irInspectorTopClones(ir_inspector_cells()$clone)
  top$name <- ir_inspector_clone_names(top$clone)
  top
})

ir_inspector_selection <- reactive({
  req(ir_inspector_is_open())
  selection <- viewerPersistentSelection(
    input[["ir_clonalUMAP_projection_persistent_selection"]],
    viewer_loaded_dataset_context()
  )
  if (!is.data.frame(selection) || !nrow(selection)) {
    return(NULL)
  }
  barcodes <- if (!"row" %in% colnames(selection)) {
    as.character(
      viewerProjectionFirstFrameMetadata()[["cell_barcode"]] %||%
        getMetaData()[["cell_barcode"]]
    )
  }
  rows <- projectionInspectorSelectionRows(selection, barcodes)
  if (is.null(rows)) {
    return(NULL)
  }
  out <- irInspectorSelectionSummary(
    rows,
    ir_inspector_cells(),
    IR_CLONE_LABELS,
    colors = IR_EXPANSION_COLORS
  )
  out$top$name <- ir_inspector_clone_names(out$top$clone)
  out
})

output[["ir_inspector_UI"]] <- renderUI({
  req(ir_inspector_is_open())
  receptor <- ir_inspector_receptor()
  htmltools::tagList(
    inspectorSafeCard(
      "repertoire",
      "Repertoire",
      irInspectorRepertoireCard(ir_inspector_summary()),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "expansion",
      "Clone expansion",
      irInspectorExpansionCard(
        irInspectorExpansion(
          ir_inspector_cells()$level,
          IR_CLONE_LABELS,
          IR_EXPANSION_COLORS
        ),
        receptor
      ),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "clones",
      "Largest clonotypes",
      irInspectorClonesCard(
        ir_inspector_top(),
        ir_inspector_summary()$clonotypes
      ),
      quiet = TRUE
    ),
    inspectorSafeCard(
      "selection",
      "Selection",
      irInspectorSelectionCard(
        ir_inspector_selection(),
        receptor,
        actions = inspectorSelectionActions("ir_clonalUMAP_projection")
      ),
      quiet = TRUE
    )
  )
})
outputOptions(output, "ir_inspector_UI", suspendWhenHidden = TRUE)
