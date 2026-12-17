##----------------------------------------------------------------------------##
## The Cmd+K palette (www/command-palette.js) jumps to a page or a gene. It
## searches the genes in the browser, so it asks once per data set for their
## names, sorted and without duplicates.
##----------------------------------------------------------------------------##
commandPaletteGeneNames <- function(genes) {
  genes <- as.character(genes)
  sort(unique(genes[!is.na(genes) & nzchar(genes)]))
}

observeEvent(
  input[["command_palette_genes_request"]],
  {
    request <- input[["command_palette_genes_request"]]
    genes <- tryCatch(getGeneNames(), error = function(e) character())
    session$sendCustomMessage(
      "cerebro_command_palette_genes",
      list(
        nonce = request$nonce,
        dataset = request$dataset,
        genes = I(commandPaletteGeneNames(genes))
      )
    )
  },
  ignoreInit = TRUE
)
