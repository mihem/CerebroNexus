#!/usr/bin/env Rscript
#' Build `example.crb` (the full-size PBMC data set) from the raw 10x files.
#'
#' Everything here is derived from ONE public 10x Genomics experiment, so the
#' cells, their expression and their receptors are measured on the same cells:
#'
#'   sc5p_v2_hs_PBMC_10k, "Human PBMC from a Healthy Donor, 10k cells (v2)"
#'   Chromium 5' v2 gene expression + TCR + BCR enrichment, Cell Ranger 5.0.0
#'
#' Inputs (see data-raw/bundled/docs/immune_repertoire.md for the download commands):
#'   <RAW_DIR>/sc5p_v2_hs_PBMC_10k_filtered_feature_bc_matrix.h5
#'   <RAW_DIR>/sc5p_v2_hs_PBMC_10k_t_filtered_contig_annotations.csv
#'   <RAW_DIR>/sc5p_v2_hs_PBMC_10k_b_filtered_contig_annotations.csv
#'
#' Output: the full-size `example.crb`, before the in-place cuts of
#' data-raw/bundled/subsample.R and data-raw/bundled/shrink.R. data-raw/bundled/immune_repertoire.R
#' reads this file; it does not assign any receptor, it takes the ones stored here.
#'
#' What this script decides (every choice is a constant below, nothing is
#' implicit):
#'   1. Cell types: all 10,548 cells are normalised and clustered; each cluster
#'      is named after the canonical marker set (T / B / monocyte / NK) with the
#'      highest mean module score. NK and anything else is not kept.
#'   2. Cells kept, all after QC (>= 200 genes, < 10 % mitochondrial):
#'      - T cells: a productive TCR and no BCR, in a T-cell cluster. Down-sampled
#'        to `n_t_cells` (drawn with `seed_cells`).
#'      - B cells: a productive BCR and no TCR, in a B-cell cluster. All of them
#'        are kept, so the B-cell lineage is large enough for the trajectory demo.
#'      - Monocytes: `n_mono_cells` cells (same seed) from the monocyte clusters
#'        that have neither a TCR nor a BCR, so the object also has a lineage
#'        without a receptor.
#'      Cells with both a TCR and a BCR are doublet-like and dropped, and so are
#'      cells whose receptor lineage disagrees with their cluster (for example a
#'      TCR in a monocyte cluster).
#'   3. The kept cells are re-normalised, re-clustered and re-embedded on their
#'      own; the object keeps the top variable genes plus the marker genes used
#'      for naming the clusters.
#'   4. The donor is a single person. `sample_1`..`sample_3` are a seeded random
#'      partition of the cells (`seed_samples`), so cross-sample features have
#'      data; they are NOT distinct donors.
#'
#' Seeds and thresholds are recorded in `parameters$build_pbmc10k` of the output.
#'
#' Enrichr is a web service: the enriched-pathway table depends on the live
#' database and on network access, set SKIP_ENRICHR=1 to leave it out.
#'
#' Run from the package root:
#'   Rscript data-raw/bundled/pbmc10k.R

suppressMessages({
  library(CerebroNexus)
  library(Seurat)
  library(Matrix)
  library(scRepertoire)
})

## ---- Paths and parameters --------------------------------------------------
raw_dir <- Sys.getenv("RAW_DIR", "data-raw/pbmc10k_10x")
out_file <- Sys.getenv("OUT_EXAMPLE", "inst/extdata/examples/example.crb")
stem <- "sc5p_v2_hs_PBMC_10k"
h5_file <- file.path(raw_dir, paste0(stem, "_filtered_feature_bc_matrix.h5"))
t_csv <- file.path(raw_dir, paste0(stem, "_t_filtered_contig_annotations.csv"))
b_csv <- file.path(raw_dir, paste0(stem, "_b_filtered_contig_annotations.csv"))
stopifnot(file.exists(h5_file), file.exists(t_csv), file.exists(b_csv))

build_params <- list(
  source = stem,
  min_features = 200L,
  max_percent_mt = 10,
  n_t_cells = 500L,
  n_mono_cells = 100L,
  n_variable_genes = 1000L,
  n_pcs = 20L,
  cluster_resolution = 0.6,
  seed_cells = 20261130L,
  seed_samples = 20261131L,
  seed_umap = 42L,
  n_samples = 3L
)

## Canonical marker sets used to name clusters (human symbols).
marker_sets <- list(
  `T cells` = c("CD3D", "CD3E", "CD3G", "IL7R", "TRAC", "LCK"),
  `B cells` = c("MS4A1", "CD79A", "CD79B", "CD19", "BANK1", "IGHM"),
  Monocytes = c("CD14", "LYZ", "S100A8", "S100A9", "FCN1", "CST3"),
  NK = c("NKG7", "GNLY", "KLRD1", "NCAM1", "PRF1", "KLRF1")
)
kept_types <- c("B cells", "Monocytes", "T cells")

## ---- 1. Read the gene-expression matrix (10x HDF5 -> dgCMatrix) -----------
message("[1/7] Reading ", basename(h5_file), " ...")
read_10x_h5 <- function(path) {
  g <- rhdf5::h5read(path, "matrix")
  keep <- as.character(g$features$feature_type) == "Gene Expression"
  m <- new(
    "dgCMatrix",
    x = as.numeric(g$data),
    i = as.integer(g$indices),
    p = as.integer(g$indptr),
    Dim = as.integer(g$shape),
    Dimnames = list(
      as.character(g$features$name),
      as.character(g$barcodes)
    )
  )[keep, , drop = FALSE]
  rownames(m) <- make.unique(rownames(m))
  m
}
counts <- read_10x_h5(h5_file)
message(sprintf("  %d genes x %d cells", nrow(counts), ncol(counts)))

## ---- 2. Receptors of the same cells (scRepertoire) -------------------------
message("[2/7] Combining TCR / BCR contigs by cell barcode ...")
ct_cols <- c("barcode", "CTgene", "CTnt", "CTaa", "CTstrict")
receptors <- function(csv, kind) {
  contigs <- loadContigs(
    read.csv(csv, stringsAsFactors = FALSE),
    format = "10X"
  )
  combined <- if (kind == "TCR") {
    combineTCR(contigs)
  } else {
    combineBCR(contigs, threshold = 0.85)
  }
  df <- do.call(rbind, combined)[, ct_cols, drop = FALSE]
  rownames(df) <- NULL
  df <- df[
    !is.na(df$CTgene) &
      nzchar(df$CTgene) &
      !is.na(df$CTstrict) &
      nzchar(df$CTstrict),
    ,
    drop = FALSE
  ]
  stopifnot(!anyDuplicated(df$barcode))
  df
}
contig_barcodes <- unique(c(
  read.csv(t_csv, stringsAsFactors = FALSE)$barcode,
  read.csv(b_csv, stringsAsFactors = FALSE)$barcode
))
tcr <- receptors(t_csv, "TCR")
bcr <- receptors(b_csv, "BCR")
both <- intersect(tcr$barcode, bcr$barcode)
message(sprintf(
  "  TCR cells: %d | BCR cells: %d | with both (dropped): %d",
  nrow(tcr),
  nrow(bcr),
  length(both)
))
## The contig files also list barcodes that Cell Ranger did not call as cells in
## the gene-expression matrix; those have no expression to join to.
tcr <- tcr[!tcr$barcode %in% both & tcr$barcode %in% colnames(counts), ]
bcr <- bcr[!bcr$barcode %in% both & bcr$barcode %in% colnames(counts), ]
message(sprintf(
  "  in the expression matrix, one receptor type only: TCR %d | BCR %d",
  nrow(tcr),
  nrow(bcr)
))

## ---- 3. Name the cell types on ALL cells ----------------------------------
message("[3/7] Clustering all cells to name the cell types ...")
all_cells <- CreateSeuratObject(counts, min.cells = 3, min.features = 0)
all_cells[["percent.mt"]] <- PercentageFeatureSet(all_cells, pattern = "^MT-")
all_cells <- NormalizeData(all_cells, verbose = FALSE)
all_cells <- FindVariableFeatures(
  all_cells,
  nfeatures = build_params$n_variable_genes,
  verbose = FALSE
)
all_cells <- ScaleData(all_cells, verbose = FALSE)
all_cells <- RunPCA(
  all_cells,
  npcs = build_params$n_pcs,
  seed.use = build_params$seed_umap,
  verbose = FALSE
)
all_cells <- FindNeighbors(
  all_cells,
  dims = 1:build_params$n_pcs,
  verbose = FALSE
)
all_cells <- FindClusters(
  all_cells,
  resolution = build_params$cluster_resolution,
  random.seed = build_params$seed_umap,
  verbose = FALSE
)

sets <- lapply(marker_sets, function(g) intersect(g, rownames(all_cells)))
stopifnot(all(lengths(sets) >= 3L))
all_cells <- AddModuleScore(
  all_cells,
  features = sets,
  name = "ms",
  seed = build_params$seed_umap
)
score_cols <- paste0("ms", seq_along(sets))
cluster_score <- aggregate(
  all_cells@meta.data[, score_cols, drop = FALSE],
  by = list(cluster = all_cells$seurat_clusters),
  FUN = mean
)
cluster_type <- setNames(
  names(sets)[max.col(as.matrix(cluster_score[, score_cols]), "first")],
  as.character(cluster_score$cluster)
)
all_cells$cell_type <- unname(cluster_type[as.character(
  all_cells$seurat_clusters
)])
message(
  "  cluster -> type: ",
  paste(names(cluster_type), cluster_type, sep = "=", collapse = ", ")
)
cluster_has <- table(
  cluster = all_cells$seurat_clusters,
  receptor = ifelse(
    colnames(all_cells) %in% tcr$barcode,
    "TCR",
    ifelse(colnames(all_cells) %in% bcr$barcode, "BCR", "none")
  )
)
print(cbind(
  type = cluster_type[rownames(cluster_has)],
  round(cluster_score[, score_cols], 2),
  unclass(cluster_has)
))

## ---- 4. Choose the cells --------------------------------------------------
message("[4/7] Selecting cells ...")
md <- all_cells@meta.data
md$barcode <- rownames(md)
md$receptor <- ifelse(
  md$barcode %in% tcr$barcode,
  "TCR",
  ifelse(md$barcode %in% bcr$barcode, "BCR", NA_character_)
)
qc <- md$nFeature_RNA >= build_params$min_features &
  md$percent.mt < build_params$max_percent_mt
cat("Cells passing QC, by cluster type and receptor:\n")
print(table(md$cell_type[qc], md$receptor[qc], useNA = "ifany"))
## A monocyte "without receptor" has no contig at all in either file.
no_contig <- !md$barcode %in% contig_barcodes
pool_t <- md$barcode[qc & md$cell_type == "T cells" & md$receptor %in% "TCR"]
pool_b <- md$barcode[qc & md$cell_type == "B cells" & md$receptor %in% "BCR"]
pool_m <- md$barcode[qc & md$cell_type == "Monocytes" & no_contig]

set.seed(build_params$seed_cells)
draw <- function(x, n) sort(sample(x, min(n, length(x))))
keep <- c(
  draw(pool_t, build_params$n_t_cells),
  pool_b,
  draw(pool_m, build_params$n_mono_cells)
)
keep <- colnames(counts)[colnames(counts) %in% keep]
message(sprintf("  kept %d cells", length(keep)))
print(table(md[keep, "cell_type"]))

## ---- 5. Analyse the kept cells --------------------------------------------
message("[5/7] Normalising, clustering and embedding the kept cells ...")
## Normalise, find variable genes, PCA and clusters; used twice below.
cluster_kept <- function(object) {
  object <- NormalizeData(object, verbose = FALSE)
  object <- FindVariableFeatures(
    object,
    nfeatures = build_params$n_variable_genes,
    verbose = FALSE
  )
  object <- ScaleData(object, verbose = FALSE)
  object <- RunPCA(
    object,
    npcs = build_params$n_pcs,
    seed.use = build_params$seed_umap,
    verbose = FALSE
  )
  object <- FindNeighbors(
    object,
    dims = 1:build_params$n_pcs,
    verbose = FALSE
  )
  FindClusters(
    object,
    resolution = build_params$cluster_resolution,
    random.seed = build_params$seed_umap,
    verbose = FALSE
  )
}
## The cell type whose cells are the majority of each cell's cluster.
cluster_majority <- function(object) {
  majority <- tapply(
    as.character(object$cell_type),
    object$seurat_clusters,
    function(types) names(which.max(table(types)))
  )
  unname(majority[as.character(object$seurat_clusters)])
}

seurat <- CreateSeuratObject(counts[, keep], min.cells = 3, min.features = 0)
seurat$cell_type <- factor(
  md[colnames(seurat), "cell_type"],
  levels = kept_types
)

## Likely doublets: once the kept cells are clustered on their own, a cell whose
## type differs from the majority of its cluster (for example a B cell with a
## BCR inside the monocyte cluster, expressing LYZ) is a B cell + monocyte or
## B cell + NK droplet. Left in, such cells form their own branch at the end of
## the B-cell trajectory. They are dropped before the analysis that ships.
first_pass <- cluster_kept(seurat)
mixed <- colnames(first_pass)[
  as.character(first_pass$cell_type) != cluster_majority(first_pass)
]
message(sprintf(
  "  dropping %d cells whose type differs from their cluster (likely doublets)",
  length(mixed)
))
print(table(
  type = first_pass$cell_type[mixed],
  cluster = first_pass$seurat_clusters[mixed]
))
keep <- setdiff(keep, mixed)
seurat <- CreateSeuratObject(counts[, keep], min.cells = 3, min.features = 0)
seurat$cell_type <- factor(
  md[colnames(seurat), "cell_type"],
  levels = kept_types
)
rm(first_pass)

set.seed(build_params$seed_samples)
sample_id <- sample(
  rep_len(
    paste0("sample_", seq_len(build_params$n_samples)),
    ncol(seurat)
  )
)
seurat$sample <- factor(sample_id)
seurat$orig.ident <- as.character(seurat$sample)
seurat <- cluster_kept(seurat)
message(sprintf(
  "  after dropping them, %d cells still differ from their cluster",
  sum(as.character(seurat$cell_type) != cluster_majority(seurat))
))
seurat <- RunUMAP(
  seurat,
  dims = 1:build_params$n_pcs,
  seed.use = build_params$seed_umap,
  verbose = FALSE
)
seurat <- addPercentMtRibo(seurat, organism = "hg", gene_nomenclature = "name")

seurat <- getMostExpressedGenes(
  seurat,
  assay = "RNA",
  groups = c("sample", "seurat_clusters", "cell_type")
)
seurat <- getMarkerGenes(
  seurat,
  assay = "RNA",
  organism = "hg",
  groups = "cell_type",
  name = "cerebro_seurat",
  only_pos = TRUE
)
if (!nzchar(Sys.getenv("SKIP_ENRICHR"))) {
  seurat <- getEnrichedPathways(
    seurat,
    marker_genes_input = "cerebro_seurat",
    adj_p_cutoff = 0.01,
    max_terms = 100
  )
}
seurat <- performGeneSetEnrichmentAnalysis(
  seurat,
  assay = "RNA",
  GMT_file = system.file(
    "extdata/example_gene_set.gmt",
    package = "CerebroNexus"
  ),
  groups = "cell_type"
)

## Keep the variable genes plus the marker genes that name the cell types; the
## analysis tables above were computed on all genes.
keep_genes <- union(VariableFeatures(seurat), unlist(sets))
keep_genes <- rownames(seurat)[rownames(seurat) %in% keep_genes]
seurat <- subset(seurat, features = keep_genes)

## ---- 6. Receptors, same cells ---------------------------------------------
message("[6/7] Attaching the cells' own receptors ...")
per_sample <- function(df) {
  split(
    df[df$barcode %in% colnames(seurat), , drop = FALSE],
    seurat$sample[match(
      df$barcode[df$barcode %in% colnames(seurat)],
      colnames(seurat)
    )]
  )
}
tcr_cells <- per_sample(tcr)
bcr_cells <- per_sample(bcr)
seurat <- addImmuneRepertoire(
  seurat,
  tcr = tcr_cells,
  bcr = bcr_cells,
  sample_col = "sample",
  verbose = FALSE
)

## ---- 7. Export -------------------------------------------------------------
message("[7/7] Exporting ", out_file, " ...")
dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
exportFromSeurat(
  seurat,
  assay = "RNA",
  slot = "data",
  file = out_file,
  experiment_name = "pbmc5p_v2_hs",
  organism = "hg",
  groups = c("sample", "seurat_clusters", "cell_type"),
  main_group = "cell_type",
  nUMI = "nCount_RNA",
  nGene = "nFeature_RNA",
  add_all_meta_data = TRUE,
  expression_matrix_mode = "embedded",
  viewer_binary = "never",
  immune_sidecar = "never",
  verbose = FALSE
)

crb <- readCerebro(out_file)
crb$addExtraTable(
  "cluster_cell_counts",
  as.data.frame(
    table(cluster = seurat$seurat_clusters),
    responseName = "cells",
    stringsAsFactors = FALSE
  )
)
crb$parameters$build_pbmc10k <- build_params
saveCerebro(crb, out_file, viewer_binary = "never")

## ---- Checks ----------------------------------------------------------------
crb <- readCerebro(out_file)
m <- crb$getMetaData()
ir <- do.call(rbind, crb$immune_repertoire)
chain_t <- grepl("TRA|TRB", ir$CTgene)
chain_b <- grepl("IGH|IGK|IGL", ir$CTgene)
has_ir <- m$cell_barcode %in% ir$barcode
stopifnot(
  all(ir$barcode %in% m$cell_barcode),
  !anyDuplicated(ir$barcode),
  !any(chain_t & chain_b),
  all(has_ir[m$cell_type != "Monocytes"]),
  !any(has_ir[m$cell_type == "Monocytes"]),
  all(chain_t[match(m$cell_barcode[m$cell_type == "T cells"], ir$barcode)]),
  all(chain_b[match(m$cell_barcode[m$cell_type == "B cells"], ir$barcode)])
)
cat(sprintf(
  "\n%s: %d cells, %d genes, %d clusters; receptors on %d cells (TCR %d, BCR %d)\n",
  out_file,
  nrow(m),
  nrow(crb$expression),
  nlevels(m$seurat_clusters),
  nrow(ir),
  sum(chain_t),
  sum(chain_b)
))
print(table(m$cell_type, m$sample))
cat("Receptor chain by cell type:\n")
print(table(
  m$cell_type[match(ir$barcode, m$cell_barcode)],
  ifelse(chain_t, "TCR", "BCR")
))
