# Shared receptor definitions and Linked views membership.
ir_explicit_plan <- active_receptor_plan
ir_mapped <- reactive({
  !is.null(data_set()$getParameters()[["receptor_group_plan"]])
})
ir_call <- reactive({
  p <- active_receptor_plan()
  if (ir_mapped()) p$field else p$call %||% input$ir_cloneCall %||% "gene"
})

# Adapt exact groups to the same integer arrays as the native plots. Never
# manufacture CTgene, a donor or an isotype. Keep only the eligible rows.
ir_encode_mapped <- function(md, plan) {
  id <- md[[plan$field]]
  rows <- which(!is.na(id))
  stopifnot(length(rows) == plan$denominator, length(id) == plan$total)
  eligible <- as.character(id[rows])
  keys <- unique(eligible)
  code <- match(eligible, keys)
  named <- function(x) stats::setNames(list(x), plan$field)
  list(
    version = IR_ENCODING_VERSION,
    cell = rows,
    sample = rep.int(1L, length(rows)),
    samples = "All eligible cells",
    receptor = rep.int(if (plan$receptor == "TCR") 1L else 2L, length(rows)),
    receptors = plan$receptor,
    chains = plan$definition$chains,
    clones = named(list(both = code)),
    blank = named(NA_integer_),
    names = named(list(both = keys)),
    columns = list(),
    sharing = list(both = code),
    isotype_levels = character()
  )
}

ir_explicit_members <- reactive({
  plan <- req(ir_explicit_plan())
  md <- ir_cell_metadata()
  encoded <- req(ir_encoded())
  if (isTRUE(plan$native)) {
    col <- plan$definition$fields
    code <- encoded$clones[[col]]$both
    blank <- encoded$blank[[col]]
    bit <- if (plan$receptor == "TCR") 1L else 2L
    rows <- which(
      !is.na(encoded$cell) &
        !is.na(code) &
        (is.na(blank) | code != blank) &
        bitwAnd(encoded$receptor, bit) > 0L
    )
    rows <- rows[!duplicated(encoded$cell[rows])]
    id <- rep(NA_character_, nrow(md))
    distinct <- unique(code[rows])
    id[encoded$cell[rows]] <- ir_clone_names(
      encoded,
      col,
      "both",
      distinct
    )[match(code[rows], distinct)]
    keys <- unique(id[!is.na(id)])
    codes <- match(id, keys)
  } else {
    # Reuse the canonical integer encoding. No second match of millions of
    # (potentially scoped, long) strings just to build a paged table.
    id <- md[[plan$field]]
    keys <- encoded$names[[plan$field]]$both
    codes <- rep.int(NA_integer_, plan$total)
    codes[encoded$cell] <- encoded$clones[[plan$field]]$both
  }
  counts <- tabulate(codes, nbins = length(keys))
  # Display source values in separate columns, never parse a compound key.
  # Work on one representative per group and cache this across selection changes.
  def <- plan$definition
  fields <- c(def$scope, unname(unlist(def$mapping)))
  labels <- data.frame(Group = keys)
  if (length(def$mapping) && all(fields %in% names(md))) {
    labels <- md[match(seq_along(keys), codes), fields, drop = FALSE]
    names(labels) <- make.unique(c(
      paste("Within", def$scope)[seq_along(def$scope)],
      if (is.null(def$chains)) "Author ID" else names(def$mapping)
    ))
  }
  list(
    labels = labels,
    total = length(id),
    id = id,
    code = codes,
    counts = counts,
    keys = keys,
    status = if (isTRUE(plan$native)) {
      ifelse(is.na(id), "incomplete", "assigned")
    } else {
      md[[plan$status_field %||% "receptor_status"]]
    }
  )
})

ir_explicit_selection <- reactive({
  # Register dependencies even when Linked views has not yet been opened.
  input[["coordviews_selection_indices"]]
  input[["coordviews_selection"]]
  if (!exists("coordviews_selected_rows", mode = "function")) {
    return(integer())
  }
  rows <- unique(as.integer(coordviews_selected_rows()))
  rows[!is.na(rows) & rows > 0L & rows <= getNumberOfCells()]
})

ir_explicit_stats <- reactive({
  m <- ir_explicit_members()
  selected <- ir_explicit_selection()
  selected_n <- tabulate(m$code[selected], nbins = length(m$keys))
  data.frame(
    m$labels,
    Cells = m$counts,
    Selected = selected_n,
    Percent = round(100 * m$counts / sum(m$counts), 3),
    check.names = FALSE
  )
})

ir_switch_definition <- function(i) {
  req(!is.na(i), i != receptor_choice())
  if (
    exists("cv_switch_receptor", mode = "function") &&
      coordviews_sent_primary() > 0L
  ) {
    cv_switch_receptor(i)
  } else {
    receptor_choice(i)
  }
}
observeEvent(
  input$ir_cloneCall,
  {
    req(
      !ir_mapped(),
      identical(input$sidebar, "immune_repertoire"),
      ir_global_control_visible("ir_cloneCall", ir_tab())
    )
    calls <- vapply(
      receptor_choices(),
      function(z) z$call %||% "",
      character(1)
    )
    ir_switch_definition(match(input$ir_cloneCall, calls))
  },
  ignoreInit = TRUE
)
observeEvent(
  input$ir_receptor_mode,
  {
    i <- match(
      input$ir_receptor_mode,
      as.character(seq_along(receptor_choices()))
    )
    ir_switch_definition(i)
  },
  ignoreInit = TRUE
)

output$ir_explicit_groups <- renderUI({
  p <- active_receptor_plan()
  if (is.null(p)) {
    return(NULL)
  }
  choices <- receptor_choices()
  tags$div(
    class = "ir-linked-summary",
    if (
      isTRUE(p$native) &&
        ir_global_control_visible("ir_cloneCall", ir_tab()) &&
        !identical(ir_tab(), "Assignments")
    ) {
      NULL
    } else if (length(choices) > 1L) {
      labels <- vapply(choices, function(z) z$label, character(1))
      selectInput(
        "ir_receptor_mode",
        "Receptor definition",
        stats::setNames(seq_along(labels), labels),
        selected = receptor_choice(),
        selectize = FALSE,
        width = "230px"
      )
    } else {
      tags$strong(p$label)
    },
    tags$div(
      class = "ir-linked-meta",
      tags$strong(p$receptor),
      " · ",
      if (isTRUE(p$native)) {
        "Native repertoire"
      } else if (length(p$definition$scope)) {
        paste("Within", paste(p$definition$scope, collapse = " + "))
      } else {
        "Pooled exact matches"
      },
      textOutput("ir_linked_count", inline = FALSE)
    ),
    conditionalPanel(
      "input.ir_tabs == 'Clonal UMAP' && output.ir_linked_active",
      checkboxInput(
        "ir_linked_only",
        "Show Linked views selection only",
        isTRUE(isolate(input$ir_linked_only))
      )
    ),
    downloadButton("ir_explicit_download", "Download assignments")
  )
})
output$ir_linked_active <- reactive(length(ir_explicit_selection()) > 0L)
outputOptions(output, "ir_linked_active", suspendWhenHidden = FALSE)
ir_eligible_cells <- reactive({
  enc <- ir_encoded()
  col <- ir_clonecall_col(ir_call())
  ids <- enc$clones[[col]]$both
  bit <- if (ir_explicit_plan()$receptor == "TCR") 1L else 2L
  valid <- !is.na(ids) &
    !ids %in% enc$blank[[col]] &
    bitwAnd(enc$receptor, bit) > 0L
  eligible <- logical(getNumberOfCells())
  eligible[enc$cell[which(valid & !is.na(enc$cell))]] <- TRUE
  eligible
})
output$ir_linked_count <- renderText({
  rows <- ir_explicit_selection()
  if (!length(rows)) {
    return("Select cells in Linked views to compare groups")
  }
  sprintf(
    "%s selected in Linked views · %s eligible",
    format(length(rows), big.mark = ","),
    sum(ir_eligible_cells()[rows])
  )
})
output$ir_explicit_summary <- renderUI({
  t <- ir_explicit_stats()
  p <- ir_explicit_plan()
  h <- function(n) {
    if (!sum(n)) {
      return("NA")
    }
    f <- n[n > 0] / sum(n)
    sprintf("%.3f", max(0, -sum(f * log(f))))
  }
  # Compare the selection with its disjoint complement, not with its parent.
  a <- t$Selected
  b <- t$Cells - a
  overlap <- if (sum(a) && sum(b)) {
    sprintf("%.3f", mean(a > 0 & b > 0))
  } else {
    "NA"
  }
  metric <- function(label, value) div(label, tags$strong(value))
  tagList(
    metric(
      "Eligible cells",
      sprintf("%d / %d", sum(t$Cells), getNumberOfCells())
    ),
    metric("Exact groups", nrow(t)),
    metric("Eligible selected", sum(a)),
    metric("Shannon · all / selected", paste(h(t$Cells), h(a), sep = " / ")),
    metric("Jaccard · selected vs rest", overlap)
  )
})
output$ir_explicit_table <- DT::renderDT({
  DT::datatable(
    ir_explicit_stats(),
    rownames = FALSE,
    extensions = "ColReorder",
    selection = "none",
    escape = TRUE,
    options = list(
      order = list(list(ncol(ir_explicit_members()$labels), "desc")),
      pageLength = 10,
      scrollX = TRUE,
      autoWidth = FALSE
    )
  )
})
output$ir_explicit_download <- downloadHandler(
  filename = function() "receptor_assignments.csv",
  content = function(file) {
    m <- ir_explicit_members()
    p <- ir_explicit_plan()
    utils::write.csv(
      data.frame(
        cell_barcode = data_set()$getMetaData()$cell_barcode,
        group = m$id,
        status = m$status,
        size = m$counts[m$code],
        selected = seq_along(m$id) %in% ir_explicit_selection(),
        eligible = sum(m$counts),
        total = m$total,
        receptor = p$receptor,
        label = p$label,
        definition = as.character(jsonlite::toJSON(
          p$definition,
          auto_unbox = TRUE
        ))
      ),
      file,
      row.names = FALSE,
      na = ""
    )
  }
)
