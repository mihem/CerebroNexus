#!/usr/bin/env Rscript
#' Build the two real-data Builder gallery examples from the public 10x files.
#'
#'   xenium_mouse_brain  10x Xenium V1 "Mouse Brain Coronal Subset CTX HP":
#'                       2,000 cells, 248 genes, and the DAPI morphology image.
#'   pbmc_tcr_bcr        10x 5' "sc5p_v2_hs_PBMC_10k": 1,000 cells, the 2,000
#'                       most variable genes, TCR and BCR of the same cells.
#'
#' Both use the cells of the Viewer demos "Mouse brain (Xenium)" and
#' "PBMC - Full (T+B)" (read from the .crb files in inst/extdata/examples), so
#' the gallery and the Viewer show the same cells.
#'
#' The inputs are objects a user holds, made with the ecosystem's own readers
#' and the standard Seurat workflow, not Cerebro's private forms: the Xenium
#' object comes from Seurat::LoadXenium(), the PBMC object carries the
#' scRepertoire columns (CTgene, CTnt, CTaa, CTstrict) in its metadata.
#'
#' Usage (from the repository root):
#'   Rscript data-raw/build_builder_real_fixtures.R            # both
#'   Rscript data-raw/build_builder_real_fixtures.R xenium     # one of them
#'
#' Downloads go to RAW_DIR (default data-raw/builder_fixtures_raw, ignored by
#' git); the fixtures go to OUT_DIR (default inst/builder/fixtures). See
#' data-raw/builder_fixtures.md.

suppressMessages({
  library(Seurat)
  library(CerebroNexus)
})

raw_dir <- Sys.getenv("RAW_DIR", "data-raw/builder_fixtures_raw")
out_dir <- Sys.getenv("OUT_DIR", "inst/builder/fixtures")
examples_dir <- Sys.getenv("EXAMPLES_DIR", "inst/extdata/examples")
what <- commandArgs(trailingOnly = TRUE)
if (!length(what)) {
  what <- c("xenium", "pbmc")
}
stopifnot(all(what %in% c("xenium", "pbmc")))

download_once <- function(url, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(file)) {
    message("  downloading ", basename(url))
    old <- options(timeout = 3600)
    on.exit(options(old))
    utils::download.file(url, file, mode = "wb", quiet = TRUE)
  }
  file
}

## Seurat stamps every command with the time it ran; fix it so a rebuild writes
## the same bytes.
stabilize <- function(object) {
  for (name in names(object@commands)) {
    object@commands[[name]]@time.stamp <- as.POSIXct(
      "2026-11-30 00:00:00",
      tz = "UTC"
    )
  }
  object
}

## The cells of a Viewer demo.
demo_cells <- function(file) {
  readCerebro(file.path(examples_dir, file))$getMetaData()
}

## ---- 1. Xenium mouse brain -------------------------------------------------
build_xenium <- function() {
  message("== xenium_mouse_brain ==")
  base <- paste0(
    "https://cf.10xgenomics.com/samples/xenium/1.0.2/",
    "Xenium_V1_FF_Mouse_Brain_Coronal_Subset_CTX_HP/",
    "Xenium_V1_FF_Mouse_Brain_Coronal_Subset_CTX_HP_"
  )
  dir <- file.path(raw_dir, "xenium")
  ## The files LoadXenium reads, laid out as in a Xenium "outs" folder.
  outs <- file.path(dir, "outs")
  dir.create(outs, recursive = TRUE, showWarnings = FALSE)
  for (f in c("cells.csv.gz", "cells.parquet", "experiment.xenium")) {
    download_once(paste0(base, f), file.path(outs, f))
  }
  if (!dir.exists(file.path(outs, "cell_feature_matrix"))) {
    archive <- download_once(
      paste0(base, "cell_feature_matrix.tar.gz"),
      file.path(dir, "cell_feature_matrix.tar.gz")
    )
    utils::untar(archive, exdir = outs)
  }
  tif <- download_once(
    paste0(base, "morphology_focus.ome.tif"),
    file.path(dir, "morphology_focus.ome.tif")
  )

  ## The reader a Xenium user runs. Transcript coordinates are not needed.
  object <- LoadXenium(
    outs,
    fov = "fov",
    assay = "Xenium",
    molecule.coordinates = FALSE
  )
  cells <- demo_cells("demo_spatial_xenium.crb")$cell_barcode
  stopifnot(all(cells %in% colnames(object)))
  object <- subset(object, cells = cells)

  ## The standard workflow.
  DefaultAssay(object) <- "Xenium"
  object <- NormalizeData(object, verbose = FALSE)
  object <- FindVariableFeatures(object, nfeatures = 248L, verbose = FALSE)
  object <- ScaleData(object, verbose = FALSE)
  object <- RunPCA(object, npcs = 20L, verbose = FALSE)
  object <- FindNeighbors(object, dims = 1:20, verbose = FALSE)
  object <- FindClusters(object, resolution = 0.5, verbose = FALSE)
  object <- RunUMAP(object, dims = 1:20, seed.use = 42L, verbose = FALSE)
  object <- stabilize(DietSeurat(
    object,
    layers = c("counts", "data"),
    dimreducs = c("pca", "umap")
  ))

  out <- file.path(out_dir, "xenium_mouse_brain")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  saveRDS(object, file.path(out, "xenium_mouse_brain.rds"), compress = "xz")

  ## The DAPI image: channel 1 of the OME-TIFF, 1,400 px on the long edge. The
  ## OME-TIFF is JPEG2000-compressed, which needs RBioFormats, so the image that
  ## data-raw/build_spatial_demos.R made from the same file is copied. Its size
  ## in pixels (and so its extent in microns, the unit of the cell positions) is
  ## in the OME-XML header; the Builder example (inst/builder/io.R) uses the
  ## printed extent, 5448.5 x 3538.55 um.
  header <- readBin(tif, "raw", n = file.size(tif))
  at <- grepRaw("<Pixels ", header)
  pixels <- rawToChar(header[at + seq_len(400L) - 1L])
  size <- function(name) {
    as.numeric(sub(
      paste0('.*', name, '="([0-9.]+)".*'),
      "\\1",
      regmatches(pixels, regexpr(paste0(name, '="[0-9.]+"'), pixels))
    ))
  }
  extent <- c(
    width = size("SizeX") * size("PhysicalSizeX"),
    height = size("SizeY") * size("PhysicalSizeY")
  )
  shipped <- file.path(examples_dir, "spatial", "xenium", "dapi.png")
  stopifnot(file.exists(shipped))
  file.copy(
    shipped,
    file.path(out, "xenium_mouse_brain_dapi.png"),
    overwrite = TRUE
  )
  png_size <- dim(png::readPNG(shipped))[2:1]
  stopifnot(
    abs(png_size[[1L]] / png_size[[2L]] - extent[[1L]] / extent[[2L]]) < 0.01
  )
  message(sprintf(
    "  %d cells, %d genes; image %d x %d px covers %.0f x %.0f um",
    ncol(object),
    nrow(object),
    png_size[[1L]],
    png_size[[2L]],
    extent[["width"]],
    extent[["height"]]
  ))
}

## ---- 2. PBMC with TCR and BCR ----------------------------------------------
build_pbmc <- function() {
  message("== pbmc_tcr_bcr ==")
  base <- paste0(
    "https://cf.10xgenomics.com/samples/cell-vdj/5.0.0/sc5p_v2_hs_PBMC_10k/",
    "sc5p_v2_hs_PBMC_10k_"
  )
  dir <- file.path(raw_dir, "pbmc10k")
  h5 <- download_once(
    paste0(base, "filtered_feature_bc_matrix.h5"),
    file.path(dir, "filtered_feature_bc_matrix.h5")
  )
  tcr_csv <- download_once(
    paste0(base, "t_filtered_contig_annotations.csv"),
    file.path(dir, "t_filtered_contig_annotations.csv")
  )
  bcr_csv <- download_once(
    paste0(base, "b_filtered_contig_annotations.csv"),
    file.path(dir, "b_filtered_contig_annotations.csv")
  )

  ## The gene-expression matrix (10x HDF5 -> sparse matrix).
  g <- rhdf5::h5read(h5, "matrix")
  keep <- as.character(g$features$feature_type) == "Gene Expression"
  counts <- methods::new(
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
  rownames(counts) <- make.unique(rownames(counts))

  ## The cells of the Viewer demo "PBMC - Full (T+B)", with the annotation and
  ## the sample split it carries.
  meta <- demo_cells("example.crb")
  stopifnot(all(meta$cell_barcode %in% colnames(counts)))
  object <- CreateSeuratObject(counts[, meta$cell_barcode], assay = "RNA")
  object$sample <- as.character(meta$sample)
  object$cell_type <- as.character(meta$cell_type)

  ## The standard workflow, with 2,000 variable genes kept.
  object <- NormalizeData(object, verbose = FALSE)
  object <- FindVariableFeatures(object, nfeatures = 2000L, verbose = FALSE)
  object <- subset(object, features = VariableFeatures(object))
  object <- ScaleData(object, verbose = FALSE)
  object <- RunPCA(object, npcs = 20L, verbose = FALSE)
  object <- FindNeighbors(object, dims = 1:20, verbose = FALSE)
  object <- FindClusters(object, resolution = 0.6, verbose = FALSE)
  object <- RunUMAP(object, dims = 1:20, seed.use = 42L, verbose = FALSE)

  ## TCR and BCR of the same cells: combineTCR() / combineBCR() of scRepertoire,
  ## whose CTgene, CTnt, CTaa and CTstrict columns go into the metadata (what
  ## combineExpression() does for a single sample).
  contigs <- function(csv) {
    scRepertoire::loadContigs(
      utils::read.csv(csv, stringsAsFactors = FALSE),
      format = "10X"
    )
  }
  tcr <- scRepertoire::combineTCR(contigs(tcr_csv))
  bcr <- scRepertoire::combineBCR(contigs(bcr_csv), threshold = 0.85)
  columns <- c("barcode", "CTgene", "CTnt", "CTaa", "CTstrict")
  receptor <- function(table) {
    table <- do.call(rbind, table)[, columns, drop = FALSE]
    table[table$barcode %in% colnames(object), , drop = FALSE]
  }
  receptors <- rbind(receptor(tcr), receptor(bcr))
  stopifnot(!anyDuplicated(receptors$barcode))
  rownames(receptors) <- receptors$barcode
  for (column in columns[-1L]) {
    object[[column]] <- receptors[colnames(object), column]
  }
  object <- stabilize(DietSeurat(
    object,
    layers = c("counts", "data"),
    dimreducs = c("pca", "umap")
  ))

  out <- file.path(out_dir, "pbmc_tcr_bcr")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  saveRDS(object, file.path(out, "pbmc_tcr_bcr.rds"), compress = "xz")
  message(sprintf(
    "  %d cells, %d genes; %d with a receptor",
    ncol(object),
    nrow(object),
    sum(!is.na(object$CTstrict))
  ))
}

if ("xenium" %in% what) {
  build_xenium()
}
if ("pbmc" %in% what) {
  build_pbmc()
}
cat("\nDone.\n")
