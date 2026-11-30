#!/usr/bin/env Rscript
#' Build the cell-surface gene lists that getMarkerGenes() uses.
#'
#' getMarkerGenes() marks each marker gene whose protein sits in the cell
#' membrane with a part outside the cell. The lists for human and mouse are
#' made here, once, and stored in R/sysdata.rda, so the package needs no
#' network access.
#'
#' A gene is on the list of its species if UniProtKB/Swiss-Prot (reviewed
#' entries) has a protein of it that
#'   1. is located in the cell membrane (subcellular location SL-0039) or has a
#'      topological domain annotated "Extracellular", and
#'   2. crosses the membrane (a transmembrane region) or is GPI-anchored.
#' Condition 1 alone would include proteins only attached to the inner side
#' (e.g. RAS); condition 2 alone would include proteins of inner membranes.
#' The "Extracellular" part matters: UniProt locates CD34, CD7, IL2RA and MET
#' only in "Membrane", not "Cell membrane".
#'
#' UniProt annotates mouse proteins less fully than human ones (Fasl, Fcer2a,
#' Siglech or Il4ra are missing for mouse), so the mouse list also gets the
#' mouse orthologs of the human list, from the human-mouse ortholog table of
#' the Mouse Genome Informatics database (MGI, The Jackson Laboratory). An
#' ortholog group can hold several mouse genes for one human gene, and some of
#' them are secreted (e.g. Psg22, Ceacam10), so an ortholog is left out if its
#' own Swiss-Prot entry gives a location that mentions neither a membrane nor
#' the cell surface. The human list gets no orthologs: the mouse ones added
#' almost nothing there, but brought in secreted human paralogs (LILRA3,
#' LAIR2, the PSG genes).
#'
#' Until 8.5.10 the lists were the genes annotated to the Gene Ontology term
#' "cell surface" (GO:0009986), from Ensembl BioMart. That term misses about
#' half of the common surface markers (CD79A, CD19, CD3E, CD8A, FCGR3A, ...).
#'
#' Sources (both free to use; cite them):
#'   UniProt, CC BY 4.0, https://www.uniprot.org (REST API, rest.uniprot.org)
#'   MGI, https://www.informatics.jax.org/downloads/reports/
#'     HOM_MouseHumanSequence.rpt
#'
#' Needs internet access, only to run this script:
#'   Rscript data-raw/build_cell_surface_genes.R

uniprot_url <- function(taxon) {
  query <- paste0(
    "(organism_id:",
    taxon,
    ") AND (reviewed:true) AND ",
    "((cc_scl_term:SL-0039) OR (ft_topo_dom:extracellular))"
  )
  paste0(
    "https://rest.uniprot.org/uniprotkb/stream?format=tsv",
    "&fields=accession,gene_primary,ft_transmem,ft_lipid",
    "&query=",
    utils::URLencode(query, reserved = TRUE)
  )
}
mgi_url <- paste0(
  "https://www.informatics.jax.org/downloads/reports/",
  "HOM_MouseHumanSequence.rpt"
)

## Value of an HTTP response header (last response after redirects).
header_value <- function(url, name) {
  headers <- curlGetHeaders(url)
  hit <- grep(paste0("^", name, ":"), headers, ignore.case = TRUE, value = TRUE)
  if (length(hit) == 0L) {
    return(NA_character_)
  }
  trimws(sub("^[^:]+:", "", hit[length(hit)]))
}

download <- function(url) {
  file <- tempfile()
  utils::download.file(url, file, mode = "wb", quiet = TRUE)
  file
}

surface_genes_uniprot <- function(taxon) {
  table <- utils::read.delim(
    download(uniprot_url(taxon)),
    colClasses = "character",
    quote = "",
    na.strings = character()
  )
  stopifnot(
    identical(
      colnames(table),
      c("Entry", "Gene.Names..primary.", "Transmembrane", "Lipidation")
    )
  )
  keep <- nzchar(table$Transmembrane) | grepl("GPI", table$Lipidation)
  genes <- trimws(unlist(strsplit(table$Gene.Names..primary.[keep], ";")))
  sort(unique(genes[nzchar(genes)]))
}

## Genes whose reviewed proteins all have a location that mentions neither a
## membrane nor the cell surface (e.g. "Secreted"). Genes without any location
## are not included: nothing is known against them.
genes_off_membrane <- function(taxon) {
  url <- paste0(
    "https://rest.uniprot.org/uniprotkb/stream?format=tsv",
    "&fields=accession,gene_primary,cc_subcellular_location",
    "&query=",
    utils::URLencode(
      paste0("(organism_id:", taxon, ") AND (reviewed:true)"),
      reserved = TRUE
    )
  )
  table <- utils::read.delim(
    download(url),
    colClasses = "character",
    quote = "",
    na.strings = character()
  )
  stopifnot(
    identical(
      colnames(table),
      c("Entry", "Gene.Names..primary.", "Subcellular.location..CC.")
    )
  )
  table <- table[nzchar(table$Gene.Names..primary.), ]
  location <- tapply(
    table$Subcellular.location..CC.,
    table$Gene.Names..primary.,
    paste,
    collapse = " "
  )
  off <- nzchar(location) &
    !grepl("membrane|cell surface", location, ignore.case = TRUE)
  sort(names(location)[off])
}

uniprot_release <- header_value(uniprot_url(9606), "X-UniProt-Release")
mgi_date <- header_value(mgi_url, "Last-Modified")
human <- surface_genes_uniprot(9606)
mouse <- surface_genes_uniprot(10090)
message(
  "UniProt ",
  uniprot_release,
  ": ",
  length(human),
  " human, ",
  length(mouse),
  " mouse genes"
)

## MGI ortholog table: one row per gene, genes of one ortholog class share
## "DB Class Key".
mgi <- utils::read.delim(
  download(mgi_url),
  colClasses = "character",
  quote = "",
  check.names = FALSE
)
stopifnot(all(c("DB Class Key", "NCBI Taxon ID", "Symbol") %in% colnames(mgi)))
mgi_human <- mgi[mgi[["NCBI Taxon ID"]] == "9606", c("DB Class Key", "Symbol")]
mgi_mouse <- mgi[mgi[["NCBI Taxon ID"]] == "10090", c("DB Class Key", "Symbol")]
orthologs <- merge(
  mgi_human,
  mgi_mouse,
  by = "DB Class Key",
  suffixes = c(".human", ".mouse")
)
to_mouse <- function(genes) {
  orthologs$Symbol.mouse[orthologs$Symbol.human %in% genes]
}
mouse_orthologs <- setdiff(to_mouse(human), genes_off_membrane(10090))

cell_surface_genes <- list(
  hg = human,
  mm = sort(unique(c(mouse, mouse_orthologs))),
  source = list(
    definition = paste(
      "UniProtKB/Swiss-Prot proteins in the cell membrane or with an",
      "extracellular domain that cross the membrane or are GPI-anchored;",
      "for mouse also the MGI mouse orthologs of the human list, except",
      "those whose own Swiss-Prot location excludes the membrane"
    ),
    uniprot_release = uniprot_release,
    mgi_orthologs = paste0(basename(mgi_url), " (", mgi_date, ")"),
    retrieved = format(Sys.Date())
  )
)
message(
  "with mouse orthologs: ",
  length(cell_surface_genes$hg),
  " human, ",
  length(cell_surface_genes$mm),
  " mouse genes"
)

## Checks: well-known surface markers must be on the lists, well-known
## intracellular or secreted ones must not. A failure means a source changed
## its format or annotation; look at it before saving.
must_have <- list(
  hg = c(
    "CD79A",
    "CD79B",
    "CD19",
    "MS4A1",
    "CD3E",
    "CD3D",
    "CD4",
    "CD8A",
    "CD14",
    "FCGR3A",
    "PTPRC",
    "CD34",
    "CD7",
    "IL2RA",
    "IL7R",
    "KLRD1",
    "NCAM1",
    "PECAM1",
    "EPCAM",
    "AQP4",
    "P2RY12",
    "TREM2",
    "HLA-DRA"
  ),
  mm = c(
    "Cd79a",
    "Cd79b",
    "Cd19",
    "Ms4a1",
    "Cd3e",
    "Cd3d",
    "Cd4",
    "Cd8a",
    "Cd14",
    "Fcgr3",
    "Ptprc",
    "Cd34",
    "Il2ra",
    "Il7r",
    "Klrd1",
    "Ncam1",
    "Pecam1",
    "Epcam",
    "Aqp4",
    "P2ry12",
    "Trem2",
    "H2-Aa",
    "Ly6a",
    "Adgre1",
    "Fasl",
    "Fcer2a",
    "Siglech",
    "Il4ra"
  )
)
must_not <- list(
  hg = c(
    "ACTB",
    "GAPDH",
    "VIM",
    "MKI67",
    "TOP2A",
    "FOXP3",
    "GATA3",
    "PAX5",
    "SPI1",
    "GFAP",
    "LYZ",
    "S100A8",
    "GZMB",
    "CCL5",
    "IL1B",
    "APOE",
    "C1QA",
    "MBP",
    "RPL13",
    "COL1A1",
    "LILRA3",
    "LAIR2",
    "PSG1",
    "FOLR3"
  ),
  mm = c(
    "Actb",
    "Gapdh",
    "Vim",
    "Mki67",
    "Top2a",
    "Foxp3",
    "Gata3",
    "Pax5",
    "Spi1",
    "Gfap",
    "Lyz2",
    "S100a8",
    "Gzmb",
    "Ccl5",
    "Il1b",
    "Apoe",
    "C1qa",
    "Mbp",
    "Rpl13",
    "Col1a1",
    "Psg22",
    "Ceacam10"
  )
)
for (organism in c("hg", "mm")) {
  genes <- cell_surface_genes[[organism]]
  missing <- setdiff(must_have[[organism]], genes)
  wrong <- intersect(must_not[[organism]], genes)
  if (length(missing) > 0L || length(wrong) > 0L || length(genes) < 2500L) {
    stop(
      organism,
      ": ",
      length(genes),
      " genes; missing: ",
      paste(missing, collapse = ", "),
      "; should not be on the list: ",
      paste(wrong, collapse = ", ")
    )
  }
}

## R/sysdata.rda holds all internal data of the package: keep any other
## objects in it and replace only cell_surface_genes.
sysdata_file <- "R/sysdata.rda"
sysdata <- new.env(parent = emptyenv())
if (file.exists(sysdata_file)) {
  load(sysdata_file, envir = sysdata)
}
assign("cell_surface_genes", cell_surface_genes, envir = sysdata)
save(
  list = sort(ls(sysdata, all.names = TRUE)),
  envir = sysdata,
  file = sysdata_file,
  compress = "xz",
  version = 2
)
message("Wrote R/sysdata.rda")
