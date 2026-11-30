#!/usr/bin/env Rscript
#' Build the immune-repertoire demo .crb.
#'
#' The SHIPPED demo is `demo_full_tcr_bcr.crb` ("PBMC - Full (T+B)") — the full
#' cell subset carrying both TCR and BCR (and, via build_trajectory_demo.R, a
#' monocle2 trajectory), so one dataset covers everything.
#'
#' This script ALSO builds two narrower subsets, kept for a multi-sample
#' switcher demo but NOT shipped by default (the Full set is their superset):
#'
#'   demo_full_tcr_bcr.crb "PBMC - Full (T+B)"      all cells, TCR + BCR         [SHIPPED]
#'   demo_healthy_t.crb   "PBMC - Healthy (T/NK)"   T + Mono subset,  TCR only  [optional]
#'   demo_bcell_rich.crb  "PBMC - B-cell rich"      B + some T subset, BCR only [optional]
#'
#' Receptor source: none to download. The receptors are the ones the cells carry
#' in the input `example.crb`, which data-raw/build_pbmc10k_example.R builds from
#' the 10x Genomics dataset sc5p_v2_hs_PBMC_10k, where the TCR/BCR libraries come
#' from the SAME cells as the gene expression. This script only restricts the
#' cells, and with them their receptors, to each subset; it assigns nothing.
#'
#' Pipeline: full-size example.crb (build_pbmc10k_example.R) -> a fresh Cerebro
#' restricted to the cells of the subset, with the receptor rows of exactly those
#' cells.

suppressMessages({
  library(CerebroNexus)
})

## ---- Paths (override via env for a tmp dry-run) ---------------------------
source("data-raw/demo_gene_panel.R")
src_crb <- Sys.getenv("SRC_CRB", "inst/extdata/examples/example.crb")
out_healthy <- Sys.getenv(
  "OUT_HEALTHY",
  "inst/extdata/examples/demo_healthy_t.crb"
)
out_bcell <- Sys.getenv(
  "OUT_BCELL",
  "inst/extdata/examples/demo_bcell_rich.crb"
)
out_full <- Sys.getenv(
  "OUT_FULL",
  "inst/extdata/examples/demo_full_tcr_bcr.crb"
)

## Fields copied when reconstructing a Cerebro object.
data_fields <- c(
  "expression",
  "meta_data",
  "projections",
  "groups",
  "gene_lists",
  "trees",
  "trajectories",
  "enriched_pathways",
  "marker_genes",
  "most_expressed_genes",
  "extra_material",
  "cell_cycle",
  "parameters",
  "technical_info",
  "experiment",
  "version",
  "expression_backend"
)

## ---- 1. the cells' own receptors ------------------------------------------
message("[1/5] Reading the receptors stored in the input example.crb ...")

## ---- 2. helpers: subset + the receptors of the kept cells -----------------
old <- readCerebro(src_crb)
full_meta <- old$getMetaData()
stopifnot(
  "cell_type" %in% colnames(full_meta),
  length(old$immune_repertoire) > 0
)

## One table with a row per cell that carries a receptor (the slot is split by
## sample); `chain_regex` selects the TCR or the BCR rows.
own_ir_all <- do.call(rbind, unname(old$immune_repertoire))
stopifnot(
  !anyDuplicated(own_ir_all$barcode),
  all(own_ir_all$barcode %in% full_meta$cell_barcode)
)
tcr_regex <- "TRA|TRB|TRG|TRD"
bcr_regex <- "IGH|IGK|IGL"

## Filter the pre-computed group-level analyses (marker genes, most-expressed
## genes, enriched pathways) so they only reference groups that still exist in
## the subset. These slots are nested lists whose leaves are data.frames keyed
## by a grouping column (`cell_type`, `seurat_clusters`, `sample`, ...) held in
## the first column. `allowed` maps each grouping column to the values kept in
## the subset's meta_data; any leaf row whose group is absent is dropped, and
## emptied leaves/branches are pruned. Without this, a T/Mono subset would still
## advertise B-cell marker/expression rows it no longer contains.
filter_group_slot <- function(x, allowed) {
  if (is.data.frame(x)) {
    grp <- names(x)[1]
    if (!is.null(grp) && grp %in% names(allowed)) {
      x <- x[as.character(x[[grp]]) %in% allowed[[grp]], , drop = FALSE]
      ## drop unused factor levels so stale groups don't linger in dropdowns
      for (col in names(x)) {
        if (is.factor(x[[col]])) x[[col]] <- droplevels(x[[col]])
      }
    }
    if (nrow(x) == 0) {
      return(NULL)
    }
    return(x)
  }
  if (is.list(x)) {
    x <- lapply(x, filter_group_slot, allowed = allowed)
    x <- x[!vapply(x, is.null, logical(1))]
    if (length(x) == 0) {
      return(NULL)
    }
    return(x)
  }
  x
}

## Rebuild a fresh Cerebro restricted to the given cell barcodes. Per-cell
## slots (expression columns, meta rows, projection rows) are filtered by
## barcode; group-level analyses are filtered by the groups that survive in the
## subset (see filter_group_slot) so the demo is internally consistent.
group_slots <- c("marker_genes", "most_expressed_genes", "enriched_pathways")

subset_cerebro <- function(keep_barcodes, experiment_name) {
  new <- Cerebro$new()
  for (f in data_fields) {
    val <- old[[f]]
    if (!is.null(val)) new[[f]] <- val
  }
  bc <- old$getMetaData()$cell_barcode
  keep <- bc %in% keep_barcodes

  ## expression: genes x cells -> keep matching columns
  if (!is.null(new$expression)) {
    new$expression <- old$expression[, keep, drop = FALSE]
  }
  ## meta_data: one row per cell; drop now-empty factor levels so stale groups
  ## (e.g. a cell type no longer present) don't linger in the app's dropdowns
  new$meta_data <- old$meta_data[keep, , drop = FALSE]
  for (col in colnames(new$meta_data)) {
    if (is.factor(new$meta_data[[col]])) {
      new$meta_data[[col]] <- droplevels(new$meta_data[[col]])
    }
  }
  ## projections: one row per cell, keyed by barcode
  if (!is.null(old$projections)) {
    new$projections <- lapply(old$projections, function(p) {
      p[keep, , drop = FALSE]
    })
  }

  ## group-level slots: keep only groups present in the subset's meta_data
  meta_sub <- new$meta_data
  allowed <- list()
  for (grp in c("cell_type", "seurat_clusters", "sample")) {
    if (grp %in% colnames(meta_sub)) {
      allowed[[grp]] <- unique(as.character(meta_sub[[grp]]))
    }
  }
  for (f in group_slots) {
    if (!is.null(new[[f]])) {
      new[[f]] <- filter_group_slot(new[[f]], allowed)
    }
  }

  ## groups slot: list(dim -> character vector of group values). This drives the
  ## app's group dropdowns, so prune values absent from the subset.
  if (!is.null(new$groups)) {
    for (grp in names(new$groups)) {
      if (grp %in% names(allowed)) {
        new$groups[[grp]] <- intersect(new$groups[[grp]], allowed[[grp]])
      }
    }
  }

  ## stamp a descriptive experiment name if the slot supports it
  if (!is.null(new$experiment) && is.list(new$experiment)) {
    new$experiment$experiment_name <- experiment_name
  }
  new
}

## The receptors of the cells in `meta`, as stored in the input data set. A cell
## keeps its own clonotype; `chain_regex` (on CTgene) restricts the rows to TCR
## or BCR when a subset is meant to carry only one of them.
own_ir <- function(meta, chain_regex = NULL) {
  rows <- own_ir_all[own_ir_all$barcode %in% meta$cell_barcode, , drop = FALSE]
  if (!is.null(chain_regex)) {
    rows <- rows[grepl(chain_regex, rows$CTgene), , drop = FALSE]
  }
  rownames(rows) <- NULL
  rows
}

## Split a clonotype data.frame into a per-sample list keyed by the data set's
## `sample` column, matched by barcode. The immune_repertoire slot is a
## list(sample -> data.frame); giving it >1 sample is what enables the
## cross-sample / Paired Scatter analyses in the app.
split_ir_by_sample <- function(ir_df, meta) {
  if (is.null(ir_df) || nrow(ir_df) == 0) {
    return(list())
  }
  samp <- as.character(meta$sample[match(ir_df$barcode, meta$cell_barcode)])
  samp[is.na(samp)] <- "unknown"
  split(ir_df, factor(samp))
}

## ---- 3. demo_healthy_t: T + Monocytes, TCR only ---------------------
message("[2/5] Building demo_healthy_t (T/NK, TCR) ...")
keep_healthy <- full_meta$cell_barcode[
  grepl("T cell|Mono", full_meta$cell_type, ignore.case = TRUE)
]
healthy <- subset_cerebro(keep_healthy, "PBMC - Healthy (T/NK)")
healthy_ir <- own_ir(healthy$getMetaData(), tcr_regex)
healthy$immune_repertoire <- split_ir_by_sample(
  healthy_ir,
  healthy$getMetaData()
)

## ---- 4. demo_bcell_rich: B + subset of T, BCR only ------------------
message("[3/5] Building demo_bcell_rich (B-cell rich, BCR) ...")
set.seed(7)
b_cells <- full_meta$cell_barcode[grepl("B cell", full_meta$cell_type)]
t_cells_all <- full_meta$cell_barcode[grepl("T cell", full_meta$cell_type)]
t_subset <- sample(t_cells_all, floor(length(t_cells_all) * 0.25))
keep_bcell <- c(b_cells, t_subset)
bcell <- subset_cerebro(keep_bcell, "PBMC - B-cell rich")
bcell_ir <- own_ir(bcell$getMetaData(), bcr_regex)
bcell$immune_repertoire <- split_ir_by_sample(bcell_ir, bcell$getMetaData())

## ---- 5. demo_full_tcr_bcr: all cells, TCR + BCR -------------------
message("[4/5] Building demo_full_tcr_bcr (Full, T+B) ...")
full <- subset_cerebro(full_meta$cell_barcode, "PBMC - Full (T+B)")
full_ir <- own_ir(full$getMetaData())
full$immune_repertoire <- split_ir_by_sample(full_ir, full$getMetaData())

## ---- 6. save + verify ------------------------------------------------------
message("[5/5] Saving and verifying ...")
dir.create(dirname(out_full), recursive = TRUE, showWarnings = FALSE)
save_demo_crb(healthy, out_healthy)
save_demo_crb(bcell, out_bcell)
save_demo_crb(full, out_full)

verify <- function(path) {
  o <- readCerebro(path)
  m <- o$getMetaData()
  ir <- o$immune_repertoire
  ct <- unlist(lapply(ir, function(d) d$CTgene))
  chains <- c(
    if (any(grepl("TRA|TRB|TRG|TRD", ct))) "TCR",
    if (any(grepl("IGH|IGK|IGL", ct))) "BCR"
  )
  ## sanity: are TCR barcodes actually on T cells (and BCR on B)?
  ir_df <- do.call(rbind, ir)
  ## every row must be the receptor the input data set stores for that cell
  stored <- own_ir_all[match(ir_df$barcode, own_ir_all$barcode), ]
  stopifnot(
    !anyNA(stored$barcode),
    identical(ir_df$CTstrict, stored$CTstrict),
    all(ir_df$barcode %in% m$cell_barcode)
  )
  ct_of <- m$cell_type[match(ir_df$barcode, m$cell_barcode)]
  tcr_on_t <- all(
    grepl("T cell", ct_of[grepl("TRA|TRB", ir_df$CTgene)])
  )
  bcr_on_b <- all(
    grepl("B cell", ct_of[grepl("IGH|IGK|IGL", ir_df$CTgene)])
  )
  message(sprintf(
    paste0(
      "  %-22s | %.0f KB | cells=%d | types=%s | IR=%s | rows=%d | ",
      "TCR-on-T=%s BCR-on-B=%s"
    ),
    basename(path),
    file.size(path) / 1024,
    nrow(m),
    paste(sort(unique(as.character(m$cell_type))), collapse = "/"),
    paste(chains, collapse = "+"),
    nrow(ir_df),
    tcr_on_t,
    bcr_on_b
  ))
}
verify(out_healthy)
verify(out_bcell)
verify(out_full)
cat("\nDone.\n")
