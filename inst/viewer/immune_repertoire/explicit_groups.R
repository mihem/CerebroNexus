# Only exact, explicitly assigned groups. Avoid scRepertoire's CTgene defaults
# and do not synthesize gene annotations for single-field input.
ir_explicit_plan <- active_receptor_plan
output$ir_has_explicit_groups <- reactive(!is.null(ir_explicit_plan()))
outputOptions(output, "ir_has_explicit_groups", suspendWhenHidden = FALSE)

ir_explicit_members <- reactive({
  plan <- req(ir_explicit_plan())
  md <- data_set()$getMetaData()
  id <- as.character(md[[plan$field]])
  validate(need(
    length(id) == nrow(md) && sum(!is.na(id)) == plan$denominator,
    "Receptor assignments no longer match their source definition."
  ))
  keys <- unique(id[!is.na(id)])
  codes <- match(id, keys)
  counts <- tabulate(codes, nbins = length(keys))
  # Display source values in separate columns, never parse a compound key.
  # Work on one representative per group and cache this across selection changes.
  def <- plan$definition
  fields <- c(def$scope, unname(unlist(def$mapping)))
  labels <- data.frame(Group = keys)
  if (length(def$mapping) && all(fields %in% names(md))) {
    labels <- md[match(keys, id), fields, drop = FALSE]
    names(labels) <- make.unique(c(
      paste("Within", def$scope)[seq_along(def$scope)],
      if (is.null(def$chains)) "Author ID" else names(def$mapping)
    ))
  }
  list(
    labels = labels,
    cells = md$cell_barcode,
    id = id,
    code = codes,
    counts = counts,
    keys = keys,
    status = md[[plan$status_field %||% "receptor_status"]]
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
  rows[!is.na(rows) & rows > 0L & rows <= ir_explicit_plan()$total]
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

observeEvent(
  input$ir_receptor_mode,
  {
    i <- match(
      input$ir_receptor_mode,
      as.character(seq_along(receptor_choices()))
    )
    req(!is.na(i), i != receptor_choice())
    if (
      exists("cv_switch_receptor", mode = "function") &&
        coordviews_sent_primary() > 0L
    ) {
      cv_switch_receptor(i)
    } else {
      receptor_choice(i)
    }
  },
  ignoreInit = TRUE
)

output$ir_explicit_groups <- renderUI({
  p <- ir_explicit_plan()
  if (is.null(p)) {
    return(NULL)
  }
  tagList(
    tags$style(HTML(
      "
      #ir_explicit_groups {padding:16px;background:var(--cnx-card-bg, #fff);border:1px solid #e8e5de;border-radius:12px}
      #ir_explicit_groups .ir-head {display:flex;align-items:center;gap:14px;flex-wrap:wrap}
      #ir_explicit_groups .ir-head .form-group {margin:0}
      #ir_explicit_groups .ir-meta {font-size:12px;margin:10px 0}
      #ir_explicit_summary {display:grid;grid-template-columns:repeat(auto-fit,minmax(min(150px,100%),1fr));gap:8px;margin:14px 0}
      #ir_explicit_summary div {padding:10px 14px;background:#faf9f6;color:#41392c;border-radius:8px;font-size:12px}
      #ir_explicit_summary div:nth-child(3) {background:#fff1dc;color:#994600}
      #ir_explicit_summary strong {display:block;font-size:19px;font-variant-numeric:tabular-nums}
      #ir_explicit_table td:first-child {font-family:monospace;overflow-wrap:anywhere}
    "
    )),
    div(
      class = "ir-head",
      if (length(receptor_choices()) > 1L) {
        labels <- vapply(receptor_choices(), function(z) z$label, character(1))
        selectInput(
          "ir_receptor_mode",
          "Receptor definition",
          stats::setNames(seq_along(labels), labels),
          selected = receptor_choice(),
          selectize = FALSE,
          width = "260px"
        )
      } else {
        tags$strong(p$label)
      },
      downloadButton("ir_explicit_download", "Download cell assignments")
    ),
    tags$p(
      class = "ir-meta",
      sprintf(
        "%s | %s | %s | %s",
        p$receptor,
        p$label,
        if (length(p$definition$scope)) {
          paste("within", paste(p$definition$scope, collapse = " + "))
        } else {
          "pooled"
        },
        if (p$definition$productive_only) {
          "productive only"
        } else {
          "no productivity filter"
        }
      )
    ),
    tags$p(
      "Cells and percentages refer to the full eligible population. Selected counts follow Linked views. Exact matches do not establish lineage."
    ),
    uiOutput("ir_explicit_summary"),
    DT::DTOutput("ir_explicit_table")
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
    metric("Eligible cells", sprintf("%d / %d", sum(t$Cells), p$total)),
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
        cell_barcode = m$cells,
        group = m$id,
        status = m$status,
        size = m$counts[m$code],
        selected = seq_along(m$id) %in% ir_explicit_selection(),
        eligible = p$denominator,
        total = p$total,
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
