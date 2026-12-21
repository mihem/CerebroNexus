## 10x Genomics E18 mouse brain 1.3M neurons demo (1,306,127 cells, 27,998 genes).
##
## Pipeline:
##   source/  -> Official 10x 1M_neurons_filtered_gene_bc_matrices_h5.h5
##   builder/ -> mouse_brain_1m.h5ad (Seurat v5 sketch clustering/UMAP + CSR counts)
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
  features <- SeuratObject::VariableFeatures(obj)
  data <- SeuratObject::LayerData(obj, layer = "data")[features, , drop = FALSE]
  mean <- Matrix::rowMeans(data)
  n <- ncol(data)
  sd <- sqrt(pmax(Matrix::rowMeans(data^2) - mean^2, 0) * n / (n - 1L))
  list(
    features = features,
    mean = mean,
    sd = sd,
    loadings = loadings[features, , drop = FALSE]
  )
}

## PCA scores of log-normalised cells (the model's features x cells): scaled
## like ScaleData() (z-score, capped at 10), then projected on the loadings.
.m1_project <- function(normalised, model) {
  scaled <- (as.matrix(normalised) - model$mean) / model$sd
  scaled[!is.finite(scaled)] <- 0
  crossprod(pmin(scaled, 10), model$loadings)
}

.m1_place <- function(counts, model) {
  totals <- Matrix::colSums(counts)
  totals[totals == 0] <- 1
  normalised <- counts[model$features, , drop = FALSE] %*%
    Matrix::Diagonal(x = 1e4 / totals)
  normalised@x <- log1p(normalised@x)
  pca <- .m1_project(normalised, model)
  rownames(pca) <- colnames(counts)
  projected <- Seurat::ProjectUMAP(
    query = pca,
    reference = model$pca,
    reduction.model = model$reduction,
    k.param = 15L
  )
  umap <- SeuratObject::Embeddings(projected$proj.umap)
  nearest <- projected$query.neighbor@nn.idx
  # The first label seen in the sketch wins ties, as on master.
  labels <- unique(model$clusters)
  code <- match(model$clusters, labels)
  n <- nrow(nearest)
  tally <- matrix(
    tabulate(seq_len(n) + n * (code[nearest] - 1L), nbins = n * length(labels)),
    nrow = n
  )
  list(umap = umap, clusters = labels[max.col(tally, ties.method = "first")])
}

.m1_sketch_analysis <- function(h5_path, n_sketch = 50000L) {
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
  set.seed(123L)
  idx <- sort(sample.int(n_cells, n_take))

  object <- SeuratObject::CreateSeuratObject(
    counts = methods::as(tenx[, idx], "dgCMatrix"),
    assay = "RNA",
    project = "mouse_brain_1m"
  )
  object <- Seurat::NormalizeData(object, verbose = FALSE)
  object <- Seurat::FindVariableFeatures(object, verbose = FALSE)
  object <- Seurat::ScaleData(object, verbose = FALSE)
  object <- Seurat::RunPCA(object, npcs = 30L, seed.use = 123L, verbose = FALSE)
  object <- Seurat::FindNeighbors(object, dims = seq_len(30L), verbose = FALSE)
  object <- Seurat::FindClusters(
    object,
    resolution = 1,
    random.seed = 123L,
    verbose = FALSE
  )
  object <- Seurat::RunUMAP(
    object,
    dims = seq_len(30L),
    return.model = TRUE,
    seed.use = 123L,
    verbose = FALSE
  )
  model <- .m1_sketch_model(object)
  model$pca <- SeuratObject::Embeddings(object, "pca")
  model$reduction <- object[["umap"]]
  model$clusters <- as.character(object$seurat_clusters)
  # Keep the sketch's own labels and coordinates. Each worker reads only
  # its 50K-cell block from disk, with the same model and voting order.
  model$umap <- SeuratObject::Embeddings(object, "umap")
  rm(object)
  place <- .m1_place
  environment(place) <- list2env(
    list(.m1_project = .m1_project),
    parent = globalenv()
  )
  project <- function(start) {
    loadNamespace("HDF5Array")
    loadNamespace("Seurat")
    # ProjectUMAP sets a seed, but mirai defaults to a different RNG.
    do.call(RNGkind, as.list(rng))
    cols <- start:min(start + 49999L, ncol(tenx))
    counts <- methods::as(tenx[, cols, drop = FALSE], "dgCMatrix")
    selected <- match(cols, idx)
    umap <- model$umap[selected, , drop = FALSE]
    clusters <- model$clusters[selected]
    outside <- is.na(selected)
    if (any(outside)) {
      placed <- place(counts[, outside, drop = FALSE], model)
      umap[outside, ] <- placed$umap
      clusters[outside] <- placed$clusters
    }
    list(
      umap = umap,
      clusters = clusters,
      nUMI = Matrix::colSums(counts),
      nGene = Matrix::colSums(counts > 0)
    )
  }
  environment(project) <- list2env(
    list(tenx = tenx, model = model, idx = idx, place = place, rng = RNGkind()),
    parent = globalenv()
  )
  blocks <- CerebroNexus:::.h5adStreamRun(
    seq(1L, n_cells, by = 50000L),
    project,
    CerebroNexus:::.h5adStreamWorkers(2L)
  )
  collect <- function(field) {
    unlist(lapply(blocks, `[[`, field), use.names = FALSE)
  }
  all_umap <- do.call(rbind, lapply(blocks, `[[`, "umap"))
  all_cluster <- collect("clusters")
  colnames(all_umap) <- c("umap_1", "umap_2")
  rownames(all_umap) <- barcodes
  obs <- data.frame(
    orig.ident = factor("mouse_brain_1m"),
    sample = factor("10x E18 mouse brain (1.3M)"),
    seurat_clusters = factor(
      all_cluster,
      levels = as.character(sort(unique(as.integer(all_cluster))))
    ),
    nUMI = collect("nUMI"),
    nGene = collect("nGene"),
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
  src_h5 <- download_1m(data_dir = data_dir)
  res <- .m1_sketch_analysis(src_h5)

  stage <- tempfile("1m-builder-", dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message("Writing 1M Builder h5ad (streaming CSR copy)...")
  demo_write_h5ad(
    path = file.path(stage, basename(out_h5ad)),
    x = list(from = src_h5, group = "mm10"),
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
  demo_publish_h5(out_crb, "1m", obj, h5ad, viewer_dir)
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
