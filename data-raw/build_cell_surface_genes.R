#!/usr/bin/env Rscript
#' Build the cell-surface gene lists that getMarkerGenes() uses.
#'
#' getMarkerGenes() marks each marker gene that is annotated to the Gene
#' Ontology term "cell surface" (GO:0009986). It used to ask Ensembl BioMart for
#' these genes on every call, but Ensembl retired BioMart on its main site in
#' 2026 (Ensembl 116 is the last release with it; the main-site address now
#' redirects to an archive that often does not answer). The lists are therefore
#' fetched once, here, from a frozen Ensembl archive and stored in
#' R/sysdata.rda, so the package needs neither biomaRt nor network access.
#'
#' Source: Ensembl release 115 (September 2025) BioMart, e115.ensembl.org, the
#' same query the package ran before: genes annotated to GO:0009986, as HGNC
#' symbols for human and Ensembl gene names for mouse.
#'
#' Needs biomaRt (Bioconductor) and internet access, only to run this script:
#'   Rscript data-raw/build_cell_surface_genes.R

host <- Sys.getenv("ENSEMBL_ARCHIVE", "https://e115.ensembl.org")
go_term <- "GO:0009986"

fetch <- function(dataset, attribute) {
  mart <- biomaRt::useMart(
    "ENSEMBL_MART_ENSEMBL",
    dataset = dataset,
    host = host
  )
  genes <- biomaRt::getBM(
    attributes = attribute,
    filters = "go",
    values = go_term,
    mart = mart
  )[, 1]
  genes <- sort(unique(genes[!is.na(genes) & nzchar(genes)]))
  stopifnot(length(genes) > 300L)
  genes
}

cell_surface_genes <- list(
  hg = fetch("hsapiens_gene_ensembl", "hgnc_symbol"),
  mm = fetch("mmusculus_gene_ensembl", "external_gene_name"),
  source = list(
    go_term = go_term,
    ensembl_release = 115L,
    host = host,
    retrieved = format(Sys.Date())
  )
)
message(
  "human: ", length(cell_surface_genes$hg),
  " genes | mouse: ", length(cell_surface_genes$mm), " genes"
)

save(
  cell_surface_genes,
  file = "R/sysdata.rda",
  compress = "xz",
  version = 2
)
message("Wrote R/sysdata.rda")
