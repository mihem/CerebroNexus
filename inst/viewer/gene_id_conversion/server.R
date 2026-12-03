##----------------------------------------------------------------------------##
## Tab: Gene ID/symbol conversion
##----------------------------------------------------------------------------##

## The organism follows the data set (getExperiment()$organism: "mm", "hg");
## the user can still switch.
observeEvent(
  data_set(),
  {
    organism <- tryCatch(getExperiment()$organism, error = function(e) NULL)
    organism <- if (length(organism) == 1L && !is.na(organism)) {
      switch(tolower(organism), hg = , human = "human", mm = , mouse = "mouse")
    }
    if (!is.null(organism)) {
      updateSelectInput(
        session,
        "geneIdConversion_organism",
        selected = organism
      )
    }
  },
  ignoreNULL = TRUE
)

## The genes of the data set, as given (symbols or IDs), for matching.
gene_id_dataset_genes <- reactive({
  genes <- tryCatch(getGeneNames(), error = function(e) NULL)
  unique(as.character(genes))
})

## An Ensembl or Gencode ID without its version (ENSG...1.5 -> ENSG...1).
gene_id_unversioned <- function(ids) {
  sub("\\.[0-9]+$", "", ids)
}

## The name the data set uses for each row of `table` (NA when it has none):
## by symbol (any case), then Ensembl ID, then Gencode ID without version.
gene_id_dataset_name <- function(table, genes) {
  if (!length(genes) || !nrow(table)) {
    return(rep(NA_character_, nrow(table)))
  }
  upper <- toupper(genes)
  plain <- gene_id_unversioned(upper)
  out <- genes[match(toupper(table$symbol), upper)]
  by_id <- genes[match(toupper(table$ensembl), plain)]
  out[is.na(out)] <- by_id[is.na(out)]
  by_gencode <- genes[match(gene_id_unversioned(toupper(table$gencode)), plain)]
  out[is.na(out)] <- by_gencode[is.na(out)]
  out
}

## A symbol the data set has, as a link to the Gene expression tab carrying
## the name the data set uses (it may differ in case, or be an ID).
gene_id_symbol_html <- function(symbol, dataset_name) {
  text <- htmltools::htmlEscape(symbol)
  linked <- !is.na(dataset_name)
  text[linked] <- sprintf(
    '<a href="#" class="cn-gid-gene" data-gene="%s" title="Show in Gene expression">%s</a>',
    htmltools::htmlEscape(dataset_name[linked], attribute = TRUE),
    text[linked]
  )
  text
}

## The pasted list: symbols or IDs, separated by lines, commas, semicolons,
## tabs or spaces; each once, in the order given.
gene_id_parse_query <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) {
    return(character())
  }
  terms <- trimws(unlist(strsplit(text, "[\\s,;]+", perl = TRUE)))
  terms <- gsub("^[\"']|[\"']$", "", terms)
  terms <- terms[nzchar(terms)]
  terms[!duplicated(toupper(terms))]
}

## Each term's row of the reference table: by symbol (any case), Ensembl ID,
## Gencode ID (with or without version) or Havana ID. NA when none matches.
gene_id_match <- function(table, terms) {
  upper <- toupper(terms)
  plain <- gene_id_unversioned(upper)
  row <- match(upper, toupper(table$symbol))
  fill <- function(row, keys, column) {
    missing <- is.na(row)
    row[missing] <- match(keys[missing], column)
    row
  }
  row <- fill(row, plain, toupper(table$ensembl))
  row <- fill(row, plain, gene_id_unversioned(toupper(table$gencode)))
  row <- fill(row, upper, toupper(table$havana))
  fill(row, plain, gene_id_unversioned(toupper(table$havana)))
}

## A table of this page: export buttons and search on one line above it,
## the ID columns in a monospace face.
gene_id_datatable <- function(shown, dataset_name, page_length, selection) {
  shown$symbol <- gene_id_symbol_html(shown$symbol, dataset_name)
  ids <- which(colnames(shown) %in% c("gencode", "ensembl", "havana")) - 1L
  DT::datatable(
    style = "bootstrap",
    shown,
    filter = "none",
    selection = selection,
    ## DT escapes every column but the symbol, escaped above with its link.
    escape = setdiff(colnames(shown), "symbol"),
    rownames = FALSE,
    extensions = "Buttons",
    class = "cn-gid-table",
    options = list(
      scrollX = TRUE,
      deferRender = TRUE,
      autoWidth = FALSE,
      dom = "<'cn-gid-tools'Bf>rtip",
      ## One Download menu, as every result table of the app has.
      buttons = list(list(
        extend = "collection",
        text = "Download",
        buttons = list("copy", "csv", "excel")
      )),
      pageLength = page_length,
      columnDefs = list(list(className = "cn-gid-id", targets = ids))
    )
  )
}

##----------------------------------------------------------------------------##
## Table of gene IDs and symbols.
##----------------------------------------------------------------------------##
output[["gene_info_UI"]] <- renderUI({
  DT::dataTableOutput("gene_info")
})

output[["gene_info"]] <- viewerLazyRender(function() {
  DT::renderDataTable({
    ## read once per process (viewerGeneIdTable() in shiny_server.R)
    conversion_table <- viewerGeneIdTable(input[["geneIdConversion_organism"]])
    req(conversion_table)
    dataset_name <- gene_id_dataset_name(
      conversion_table,
      gene_id_dataset_genes()
    )
    if (identical(input[["geneIdConversion_scope"]], "dataset")) {
      keep <- !is.na(dataset_name)
      conversion_table <- conversion_table[keep, , drop = FALSE]
      dataset_name <- dataset_name[keep]
    }
    conversion_table[["in data set"]] <- ifelse(is.na(dataset_name), "", "Yes")
    gene_id_datatable(conversion_table, dataset_name, 50, "multiple")
  })
})
outputOptions(output, "gene_info_UI", priority = 10)
outputOptions(output, "gene_info", suspendWhenHidden = FALSE)

##----------------------------------------------------------------------------##
## A pasted list, converted.
##----------------------------------------------------------------------------##
gene_id_batch <- reactive({
  terms <- gene_id_parse_query(input[["geneIdConversion_query"]])
  if (!length(terms)) {
    return(NULL)
  }
  table <- viewerGeneIdTable(input[["geneIdConversion_organism"]])
  req(table)
  row <- gene_id_match(table, terms)
  found <- table[row[!is.na(row)], , drop = FALSE]
  dataset_name <- gene_id_dataset_name(found, gene_id_dataset_genes())
  list(
    missing = terms[is.na(row)],
    dataset_name = dataset_name,
    result = data.frame(
      query = terms[!is.na(row)],
      symbol = found$symbol,
      ensembl = found$ensembl,
      gencode = found$gencode,
      type = found$type,
      `in data set` = ifelse(is.na(dataset_name), "", "Yes"),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  )
})

output[["gene_id_batch_UI"]] <- renderUI({
  batch <- gene_id_batch()
  ## Nothing to show until something is pasted (the hint sits under the box).
  if (is.null(batch)) {
    return(NULL)
  }
  found <- nrow(batch$result)
  in_dataset <- sum(!is.na(batch$dataset_name))
  count <- function(n) tags$b(format(n, big.mark = ","))
  tagList(
    div(
      class = "cn-gid-summary",
      tags$span(count(found), " found"),
      tags$span(
        class = if (length(batch$missing)) "is-missing",
        count(length(batch$missing)),
        " not found"
      ),
      tags$span(count(in_dataset), " in this data set")
    ),
    if (length(batch$missing)) {
      div(
        class = "cn-gid-missing",
        tags$span(class = "cn-gid-missing-label", "Not found"),
        lapply(batch$missing, tags$code)
      )
    },
    if (found) DT::dataTableOutput("gene_id_batch_table")
  )
})

output[["gene_id_batch_table"]] <- DT::renderDataTable({
  batch <- gene_id_batch()
  req(batch, nrow(batch$result))
  gene_id_datatable(batch$result, batch$dataset_name, 15, "none")
})

## A symbol's link opens the Gene expression tab (the page script then puts
## the gene in its selector).
observeEvent(
  input[["geneIdConversion_open_gene"]],
  {
    gene <- as.character(input[["geneIdConversion_open_gene"]][["gene"]])
    req(length(gene) == 1L, !is.na(gene), nzchar(gene))
    updateTabItems(session, "sidebar", selected = "geneExpression")
  },
  ignoreInit = TRUE
)

##----------------------------------------------------------------------------##
## Info box that gets shown when pressing the "info" button.
##----------------------------------------------------------------------------##
cerebroRegisterInfo(input, "geneIdConversion_info", geneIdConversion_info)

##----------------------------------------------------------------------------##
## Text in info box.
##----------------------------------------------------------------------------##
geneIdConversion_info <- list(
  title = "Gene ID/symbol conversion",
  text = tagList(
    p(
      "Map Gencode, Ensembl and Havana IDs to gene symbols and types. References: mouse M16; human 27. The organism follows the data set; you can switch it."
    ),
    p(
      "Convert a list: paste gene symbols or IDs, one per line or separated by commas or spaces. Each is matched by symbol (any case), Ensembl ID, Gencode ID (with or without version) or Havana ID; the ones without a match are listed. Copy or download the result with the buttons above the table."
    ),
    p(
      "Genes the data set has are marked in the 'In data set' column; 'In this data set' above shows only those. Click such a gene's symbol to open it in the Gene expression tab."
    )
  )
)
