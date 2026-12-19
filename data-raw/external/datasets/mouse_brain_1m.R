## 10x Genomics E18 mouse brain 1.3M neurons demo (1,306,127 cells, 27,998 genes).
##
## Pipeline:
##   source/  -> Official 10x 1M_neurons_filtered_gene_bc_matrices_h5.h5
##   builder/ -> mouse_brain_1m.h5ad (Seurat v5 SketchData clustering/UMAP + CSR counts)
##   viewer/  -> h5/ via CerebroNexus::convertH5adToCerebro()

.m1_spec <- function() {
  list(
    url = paste0(
      "https://cf.10xgenomics.com/samples/cell-exp/1.3.0/1M_neurons/",
      "1M_neurons_filtered_gene_bc_matrices_h5.h5"
    ),
    name = "1M_neurons_filtered_gene_bc_matrices_h5.h5",
    size = 4216018749
  )
}

download_1m <- function(data_dir = NULL, overwrite = FALSE) {
  spec <- .m1_spec()
  dest <- file.path(demo_source_dir("1m", data_dir), spec$name)
  demo_download_file(
    list(url = spec$url, size = spec$size),
    dest,
    overwrite = overwrite
  )
}

## What placing a cell next to the sketch needs: the PCA's features, their
## log-normalised mean and sd over the sketch (as ScaleData() scaled them) and
## the loadings in the same feature order.
.m1_sketch_model <- function(obj) {
  loadings <- SeuratObject::Loadings(obj, reduction = "pca")
  features <- rownames(loadings)
  data <- SeuratObject::LayerData(obj, layer = "data")[features, , drop = FALSE]
  mean <- Matrix::rowMeans(data)
  n <- ncol(data)
  sd <- sqrt(pmax(Matrix::rowMeans(data^2) - mean^2, 0) * n / (n - 1L))
  list(features = features, mean = mean, sd = sd, loadings = loadings)
}

## PCA scores of log-normalised cells (the model's features x cells): scaled
## like ScaleData() (z-score, capped at 10), then projected on the loadings.
.m1_project <- function(normalised, model) {
  scaled <- (as.matrix(normalised) - model$mean) / model$sd
  scaled[!is.finite(scaled)] <- 0
  crossprod(pmin(scaled, 10), model$loadings)
}

.m1_sketch_analysis <- function(h5_path, n_sketch = 50000L, seed = 42L) {
  demo_require_packages(
    c(
      "HDF5Array",
      "DelayedArray",
      "Matrix",
      "rhdf5",
      "Seurat",
      "SeuratObject",
      "uwot"
    ),
    "1M mouse brain"
  )
  tenx <- HDF5Array::TENxMatrix(h5_path, group = "mm10")
  genes <- make.unique(as.character(rhdf5::h5read(h5_path, "mm10/gene_names")))
  barcodes <- as.character(rhdf5::h5read(h5_path, "mm10/barcodes"))
  dimnames(tenx) <- list(genes, barcodes)

  n_cells <- ncol(tenx)
  n_take <- min(as.integer(n_sketch), n_cells)
  set.seed(seed)
  idx <- sort(sample.int(n_cells, n_take))

  message(sprintf(
    "Running Seurat sketch analysis on %s of %s cells...",
    format(n_take, big.mark = ","),
    format(n_cells, big.mark = ",")
  ))
  sketch_counts <- methods::as(tenx[, idx, drop = FALSE], "dgCMatrix")
  obj <- Seurat::CreateSeuratObject(counts = sketch_counts, assay = "RNA")
  obj <- Seurat::NormalizeData(obj, verbose = FALSE)
  obj <- Seurat::FindVariableFeatures(
    obj,
    nfeatures = min(2000L, nrow(obj)),
    verbose = FALSE
  )
  vargenes <- Seurat::VariableFeatures(obj)
  obj <- Seurat::ScaleData(obj, features = vargenes, verbose = FALSE)
  n_pcs <- min(30L, ncol(obj) - 1L, length(vargenes) - 1L)
  obj <- Seurat::RunPCA(obj, features = vargenes, npcs = n_pcs, verbose = FALSE)
  obj <- Seurat::FindNeighbors(obj, dims = seq_len(n_pcs), verbose = FALSE)
  obj <- Seurat::FindClusters(obj, resolution = 0.5, verbose = FALSE)

  ## Project all 1.3M cells into the sketch PCA/UMAP space in blocks
  model <- .m1_sketch_model(obj)
  sketch_pca <- SeuratObject::Embeddings(obj, "pca")
  sketch_clusters <- as.character(Seurat::Idents(obj))
  threads <- max(
    1L,
    min(16L, parallel::detectCores(logical = FALSE)),
    na.rm = TRUE
  )
  set.seed(seed)
  umap_model <- uwot::umap(
    sketch_pca,
    n_neighbors = 15L,
    min_dist = 0.3,
    ret_model = TRUE,
    n_threads = threads,
    n_sgd_threads = threads,
    fast_sgd = TRUE
  )

  all_umap <- matrix(NA_real_, nrow = n_cells, ncol = 2L)
  all_cluster <- character(n_cells)
  all_umi <- numeric(n_cells)
  all_gene <- integer(n_cells)

  vidx <- match(model$features, genes)
  block <- 50000L
  for (start in seq(1L, n_cells, by = block)) {
    end <- min(start + block - 1L, n_cells)
    cols <- start:end
    sub_counts <- methods::as(tenx[, cols, drop = FALSE], "dgCMatrix")
    all_umi[cols] <- Matrix::colSums(sub_counts)
    all_gene[cols] <- diff(sub_counts@p)
    pcs <- .m1_project(
      demo_log_normalize(sub_counts)[vidx, , drop = FALSE],
      model
    )
    all_umap[cols, ] <- uwot::umap_transform(pcs, model = umap_model)
    nn <- FNN::get.knnx(sketch_pca, pcs, k = 1L)$nn.index[, 1L]
    all_cluster[cols] <- sketch_clusters[nn]
  }
  colnames(all_umap) <- c("umap_1", "umap_2")
  rownames(all_umap) <- barcodes
  obs <- data.frame(
    sample = factor("E18_mouse_brain"),
    seurat_clusters = factor(all_cluster),
    nUMI = all_umi,
    nGene = all_gene,
    row.names = barcodes,
    stringsAsFactors = FALSE
  )
  list(barcodes = barcodes, genes = genes, obs = obs, umap = all_umap)
}

prepare_builder_1m <- function(data_dir = NULL, overwrite = FALSE) {
  builder_dir <- demo_builder_dir("1m", data_dir)
  out_h5ad <- file.path(builder_dir, "mouse_brain_1m.h5ad")
  if (demo_stage_ready(out_h5ad, overwrite = overwrite)) {
    return(out_h5ad)
  }
  demo_require_packages(c("FNN", "rhdf5"), "1M mouse brain")
  src_h5 <- download_1m(data_dir = data_dir)
  res <- .m1_sketch_analysis(src_h5)

  stage <- tempfile("1m-builder-", dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message("Writing 1M Builder h5ad (streaming CSR copy)...")
  demo_write_h5ad(
    path = file.path(stage, basename(out_h5ad)),
    x = list(from = src_h5, group = "mm10", keep = seq_along(res$barcodes)),
    obs_index = res$barcodes,
    obs = res$obs,
    var_index = res$genes,
    obsm = list(X_umap = res$umap)
  )
  demo_publish_dir(stage, builder_dir, "1M mouse brain builder")
  out_h5ad
}

prepare_viewer_1m <- function(
  data_dir = NULL,
  backend = "h5",
  overwrite = FALSE
) {
  demo_check_backend(backend, "h5", "1M mouse brain")
  viewer_dir <- demo_viewer_dir("1m", backend, data_dir)
  crb <- file.path(viewer_dir, "cerebro_mouse_brain_1m.crb")
  h5 <- file.path(viewer_dir, "cerebro_mouse_brain_1m.h5")
  if (demo_stage_ready(c(crb, h5), overwrite = overwrite)) {
    return(crb)
  }
  h5ad <- prepare_builder_1m(data_dir = data_dir, overwrite = FALSE)
  stage <- tempfile("1m-viewer-", dirname(viewer_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message("Converting 1M builder h5ad -> viewer/h5 ...")
  out_crb <- CerebroNexus::convertH5adToCerebro(
    h5ad_file = h5ad,
    result_dir = stage,
    viewer_binary = "never",
    groups = c("sample", "seurat_clusters"),
    main_group = "seurat_clusters",
    experiment_name = "10x E18 mouse brain (1.3M)",
    organism = "Mus musculus",
    expression_matrix_mode = "h5",
    verbose = TRUE
  )
  demo_ensure_viewer_pack(out_crb, overwrite = TRUE)
  demo_publish_dir(stage, viewer_dir, "1M mouse brain viewer")
  file.path(viewer_dir, basename(out_crb))
}
