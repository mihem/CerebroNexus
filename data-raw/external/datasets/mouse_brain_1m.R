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
  obj <- CerebroNexus::readCerebro(out_crb)
  obj$addTrajectory(
    "marker_guided",
    "E18_neurogenesis",
    .viewer1mMarkerGuidedTrajectory(
      obj,
      obj$getMetaData(),
      obj$getProjection(obj$availableProjections()[[1L]])
    )
  )
  demo_finish_viewer(out_crb, "1m", obj, input = h5ad)
  demo_publish_dir(stage, viewer_dir, "1M mouse brain viewer")
  file.path(viewer_dir, basename(out_crb))
}

.viewer1mScale01 <- function(values) {
  values <- as.numeric(values)
  finite <- is.finite(values)
  if (!any(finite)) {
    stop("The marker-guided trajectory has no finite scores.", call. = FALSE)
  }
  limits <- stats::quantile(
    values[finite],
    probs = c(0.01, 0.99),
    na.rm = TRUE,
    names = FALSE
  )
  if (!all(is.finite(limits)) || diff(limits) <= sqrt(.Machine$double.eps)) {
    stop(
      "The marker-guided trajectory needs a variable developmental score.",
      call. = FALSE
    )
  }
  scaled <- (pmin(pmax(values, limits[[1L]]), limits[[2L]]) -
    limits[[1L]]) /
    diff(limits)
  scaled[!finite] <- NA_real_
  scaled
}

.viewer1mMatchMarkers <- function(available, requested) {
  available <- as.character(available)
  index <- match(tolower(requested), tolower(available))
  unique(available[index[!is.na(index)]])
}

.viewer1mScaleProgram <- function(values) {
  values <- as.numeric(values)
  finite <- is.finite(values)
  if (!any(finite)) {
    return(rep(0, length(values)))
  }
  limits <- stats::quantile(
    values[finite],
    probs = c(0.01, 0.99),
    na.rm = TRUE,
    names = FALSE
  )
  if (!all(is.finite(limits)) || diff(limits) <= sqrt(.Machine$double.eps)) {
    return(rep(0, length(values)))
  }
  scaled <- (pmin(pmax(values, limits[[1L]]), limits[[2L]]) -
    limits[[1L]]) /
    diff(limits)
  scaled[!finite] <- 0
  scaled
}

.viewer1mMarkerGuidedEdges <- function(centers) {
  centers <- centers[
    order(centers$pseudotime, centers$DR_1, centers$DR_2, centers$state),
    ,
    drop = FALSE
  ]
  if (nrow(centers) < 2L) {
    return(data.frame(
      source_dim_1 = numeric(),
      source_dim_2 = numeric(),
      target_dim_1 = numeric(),
      target_dim_2 = numeric()
    ))
  }

  state <- as.character(centers$state)
  parent_by_state <- c(
    "Neuroblast" = "Neural progenitor",
    "Maturing neuron" = "Neuroblast",
    "Excitatory neuron" = if ("Maturing neuron" %in% state) {
      "Maturing neuron"
    } else {
      "Neuroblast"
    },
    "Inhibitory neuron" = if ("Maturing neuron" %in% state) {
      "Maturing neuron"
    } else {
      "Neuroblast"
    }
  )

  edges <- lapply(seq.int(2L, nrow(centers)), function(index) {
    current <- centers[index, , drop = FALSE]
    parent_state <- unname(parent_by_state[state[[index]]])
    parent <- match(parent_state, state)
    if (is.na(parent) || parent >= index) {
      parent <- index - 1L
    }
    data.frame(
      source_dim_1 = centers$DR_1[parent],
      source_dim_2 = centers$DR_2[parent],
      target_dim_1 = current$DR_1,
      target_dim_2 = current$DR_2
    )
  })
  do.call(rbind, edges)
}

.viewer1mMarkerGuidedTrajectory <- function(object, metadata, projection) {
  required_metadata <- c("cell_barcode", "seurat_clusters")
  if (
    !is.data.frame(metadata) ||
      !all(required_metadata %in% colnames(metadata)) ||
      is.null(dim(projection)) ||
      ncol(projection) < 2L
  ) {
    stop(
      "The 1M marker-guided trajectory requires cell barcodes, clusters, and a 2-D projection.",
      call. = FALSE
    )
  }

  cells <- as.character(metadata$cell_barcode)
  projection <- as.matrix(projection[, seq_len(2L), drop = FALSE])
  projection_cells <- rownames(projection)
  if (!is.null(projection_cells)) {
    projection <- projection[match(cells, projection_cells), , drop = FALSE]
  } else if (nrow(projection) != length(cells)) {
    stop("The 1M demo projection does not match its metadata.", call. = FALSE)
  }

  clusters <- as.character(metadata$seurat_clusters)
  coordinates <- data.frame(
    DR_1 = as.numeric(projection[, 1L]),
    DR_2 = as.numeric(projection[, 2L])
  )
  keep <- !is.na(cells) &
    nzchar(cells) &
    !is.na(clusters) &
    nzchar(clusters) &
    stats::complete.cases(coordinates)
  if (sum(keep) < 2L) {
    stop(
      "The 1M demo trajectory needs at least two valid cells.",
      call. = FALSE
    )
  }

  coordinates <- coordinates[keep, , drop = FALSE]
  cells <- cells[keep]
  clusters <- clusters[keep]
  if (length(unique(clusters)) < 2L) {
    stop(
      "The 1M marker-guided trajectory needs at least two clusters.",
      call. = FALSE
    )
  }

  available_genes <- object$getGeneNames()
  requested_markers <- list(
    early = c("Sox2", "Hes1", "Vim", "Fabp7", "Nes"),
    transition = c("Dcx", "Tubb3", "Sox11", "Neurod1"),
    late = c("Rbfox3", "Snap25", "Syp", "Map2", "Grin1"),
    excitatory = c("Slc17a7", "Slc17a6", "Neurod6", "Tbr1", "Satb2"),
    inhibitory = c("Gad1", "Gad2", "Dlx1", "Dlx2", "Dlx5"),
    endothelial = c("Kdr", "Cldn5", "Pecam1", "Flt1", "Esam"),
    microglia = c("C1qa", "C1qb", "C1qc", "Aif1", "Tyrobp"),
    oligodendrocyte = c("Olig1", "Olig2", "Sox10", "Mbp", "Mog")
  )
  markers <- lapply(
    requested_markers,
    function(genes) .viewer1mMatchMarkers(available_genes, genes)
  )
  if (!length(markers$early) || !length(markers$late)) {
    stop(
      paste0(
        "The 1M marker-guided trajectory requires at least one early and ",
        "one late neurogenesis marker in the expression matrix."
      ),
      call. = FALSE
    )
  }

  marker_expression <- lapply(markers, function(genes) {
    if (!length(genes)) {
      return(rep(0, length(cells)))
    }
    as.numeric(object$getMeanExpressionForCells(cells = cells, genes = genes))
  })
  marker_expression <- lapply(
    marker_expression,
    function(values) log1p(pmax(values, 0))
  )
  developmental_signal <-
    marker_expression$early +
    marker_expression$transition +
    marker_expression$late
  exclusion_signal <- marker_expression$endothelial +
    marker_expression$microglia +
    marker_expression$oligodendrocyte
  cluster_developmental <- tapply(
    developmental_signal,
    clusters,
    mean,
    na.rm = TRUE
  )
  cluster_exclusion <- tapply(
    exclusion_signal,
    clusters,
    mean,
    na.rm = TRUE
  )
  neural_clusters <- names(cluster_developmental)[
    is.finite(cluster_developmental) &
      cluster_developmental > 0 &
      cluster_developmental >= cluster_exclusion[names(cluster_developmental)]
  ]
  lineage_keep <- clusters %in% neural_clusters
  if (sum(lineage_keep) < 2L || length(neural_clusters) < 2L) {
    stop(
      "The 1M marker-guided trajectory found too few neural-lineage cells.",
      call. = FALSE
    )
  }
  excluded_clusters <- setdiff(unique(clusters), neural_clusters)
  cells <- cells[lineage_keep]
  clusters <- clusters[lineage_keep]
  coordinates <- coordinates[lineage_keep, , drop = FALSE]
  marker_expression <- lapply(
    marker_expression,
    function(values) values[lineage_keep]
  )

  developmental_scaled <- lapply(
    marker_expression[c("early", "transition", "late")],
    .viewer1mScaleProgram
  )
  total_signal <- Reduce(`+`, developmental_scaled)
  cell_score <- (0.5 *
    developmental_scaled$transition +
    developmental_scaled$late) /
    pmax(total_signal, .Machine$double.eps)
  cell_score[!is.finite(cell_score) | total_signal == 0] <- NA_real_

  cluster_score <- tapply(cell_score, clusters, stats::median, na.rm = TRUE)
  cluster_score[!is.finite(cluster_score)] <- NA_real_
  fallback_score <- stats::median(cell_score, na.rm = TRUE)
  if (!is.finite(fallback_score)) {
    stop(
      "The 1M marker genes have no expression in the selected cells.",
      call. = FALSE
    )
  }
  cell_cluster_score <- unname(cluster_score[clusters])
  cell_cluster_score[!is.finite(cell_cluster_score)] <- fallback_score
  cell_score[!is.finite(cell_score)] <- cell_cluster_score[
    !is.finite(cell_score)
  ]
  pseudotime <- .viewer1mScale01(
    0.75 * cell_cluster_score + 0.25 * cell_score
  )

  cuts <- stats::quantile(
    pseudotime,
    probs = c(0.34, 0.68),
    na.rm = TRUE,
    names = FALSE
  )
  state <- rep("Neuroblast", length(pseudotime))
  state[pseudotime <= cuts[[1L]]] <- "Neural progenitor"
  terminal <- pseudotime >= cuts[[2L]]
  branch_expression <- lapply(
    marker_expression[c("excitatory", "inhibitory")],
    .viewer1mScaleProgram
  )
  branch_total <- branch_expression$excitatory +
    branch_expression$inhibitory
  branch_cut <- stats::quantile(
    branch_total[terminal],
    probs = 0.25,
    na.rm = TRUE,
    names = FALSE
  )
  specified_branch <- terminal & branch_total > branch_cut
  state[terminal & !specified_branch] <- "Maturing neuron"
  state[
    specified_branch &
      branch_expression$excitatory >= branch_expression$inhibitory
  ] <-
    "Excitatory neuron"
  state[
    specified_branch &
      branch_expression$inhibitory > branch_expression$excitatory
  ] <-
    "Inhibitory neuron"
  desired_state_levels <- c(
    "Neural progenitor",
    "Neuroblast",
    "Maturing neuron",
    "Excitatory neuron",
    "Inhibitory neuron"
  )
  state_levels <- desired_state_levels[desired_state_levels %in% state]
  trajectory_meta <- data.frame(
    DR_1 = coordinates$DR_1,
    DR_2 = coordinates$DR_2,
    pseudotime = pseudotime,
    state = factor(state, levels = state_levels),
    row.names = cells
  )

  centers <- stats::aggregate(
    trajectory_meta[c("DR_1", "DR_2", "pseudotime")],
    list(state = trajectory_meta$state),
    mean
  )
  trajectory_edges <- .viewer1mMarkerGuidedEdges(centers)

  list(
    meta = trajectory_meta,
    edges = trajectory_edges,
    provenance = list(
      type = "marker_guided",
      version = 2L,
      description = paste0(
        "E18 neural-lineage cells selected against endothelial, microglial, ",
        "and oligodendrocyte programs, ",
        "then ordered with early, transitional, and late neural ",
        "markers and split by excitatory/inhibitory programs; this is a ",
        "marker-guided demo path, not a formal trajectory-inference result."
      ),
      markers = markers,
      excluded_clusters = sort(excluded_clusters, method = "radix")
    )
  )
}
