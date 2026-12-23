## NanoString CosMx SMI NSCLC FFPE dataset (He et al. 2022, Nature Biotechnology 40:1794):
## 8 tissue sections across 5 lung tumours, 960 genes.
##
## Pipeline:
##   source/  -> 8 official NanoString S3 .tar.gz archives
##   builder/ -> cosmx_nsclc_seurat.rds (Seurat::ReadNanostring + merge + NormalizeData + UMAP)
##   viewer/  -> h5/ via CerebroNexus::exportFromSeurat()

.cosmx_base_url <- "https://nanostring-public-share.s3.us-west-2.amazonaws.com/SMI-Compressed/"

.cosmx_samples <- function() {
  data.frame(
    sample = c(
      "Lung5_Rep1",
      "Lung5_Rep2",
      "Lung5_Rep3",
      "Lung6",
      "Lung9_Rep1",
      "Lung9_Rep2",
      "Lung12",
      "Lung13"
    ),
    size = c(
      1574011761,
      1631848310,
      1410950200,
      1523509181,
      1078783664,
      1769589563,
      1179692183,
      1143788384
    ),
    md5 = c(
      "58d02b183fb2446c8c6f9b5c15ba1321",
      "06c17753c2f7a545beafd8e777ba756a",
      "26676775c1ca5970bfe522e3f8ed136a",
      "730341a340f5978ce09beb0e36b1ae6d",
      "0c9ff318a6f72625e40381cc0d10504c",
      "016924767fb4d73e117d6a43aa45ec7f",
      "3e2fe4ffeb60fc2ad0a8bf49c6a9f093",
      "123aacbc67d0709a235b324b6642c129"
    ),
    stringsAsFactors = FALSE
  )
}

download_cosmx <- function(data_dir = NULL, overwrite = FALSE) {
  src <- demo_source_dir("cosmx", data_dir)
  samples <- .cosmx_samples()
  paths <- vapply(
    seq_len(nrow(samples)),
    function(i) {
      nm <- samples$sample[[i]]
      spec <- list(
        url = paste0(
          .cosmx_base_url,
          nm,
          "/",
          nm,
          "%20SMI%20Flat%20data.tar.gz"
        ),
        size = samples$size[[i]],
        md5 = samples$md5[[i]]
      )
      demo_download_file(
        spec,
        file.path(src, paste0(nm, "_SMI_Flat_data.tar.gz")),
        overwrite = overwrite
      )
    },
    character(1)
  )
  stats::setNames(paths, samples$sample)
}

.cosmx_read_section_seurat <- function(archive, sample, work) {
  prefix <- paste0(sample, "/", sample, "-Flat_files_and_images/")
  members <- paste0(
    prefix,
    sample,
    c("_exprMat_file.csv", "_metadata_file.csv", "_tx_file.csv")
  )
  status <- suppressWarnings(utils::untar(
    archive,
    files = members,
    exdir = work
  ))
  if (!identical(as.integer(status), 0L)) {
    stop("Could not extract CosMx flat files for ", sample, ".", call. = FALSE)
  }
  flat_dir <- file.path(work, prefix)
  raw <- Seurat::ReadNanostring(data.dir = flat_dir, type = "centroids")
  counts <- raw$matrix
  keep <- !grepl("^NegPrb", rownames(counts))
  obj <- Seurat::CreateSeuratObject(
    counts = counts[keep, , drop = FALSE],
    assay = "RNA",
    project = sample
  )
  fields <- c(
    area = "Area",
    aspect_ratio = "AspectRatio",
    width = "Width",
    height = "Height",
    mean_membrane = "Mean.MembraneStain",
    mean_panck = "Mean.PanCK",
    mean_cd45 = "Mean.CD45",
    mean_cd3 = "Mean.CD3",
    mean_dapi = "Mean.DAPI"
  )
  meta <- data.table::fread(
    file.path(work, members[[2L]]),
    select = c("cell_ID", "fov", unname(fields)),
    data.table = FALSE
  )
  idx <- match(colnames(obj), paste(meta$cell_ID, meta$fov, sep = "_"))
  stopifnot(!anyNA(idx))
  for (field in names(fields)) {
    obj[[field]] <- meta[[fields[[field]]]][idx]
  }
  obj$neg_probe_counts <- Matrix::colSums(counts[!keep, , drop = FALSE])
  obj$sample <- factor(sample)
  obj$tissue <- factor(sub("_Rep[0-9]+$", "", sample))
  if (!is.null(raw$centroids)) {
    cents <- raw$centroids
    if ("cell" %in% names(cents)) {
      cents <- cents[cents$cell %in% colnames(obj), , drop = FALSE]
    }
    obj[[sample]] <- SeuratObject::CreateFOV(
      coords = cents,
      type = "centroids",
      assay = "RNA"
    )
  }
  unlink(file.path(work, sample), recursive = TRUE)
  obj
}

.cosmx_compute_umap <- function(
  expr,
  n_pcs = 30L,
  threads = max(
    1L,
    min(16L, parallel::detectCores(logical = FALSE)),
    na.rm = TRUE
  ),
  seed = 20221205L
) {
  x <- Matrix::t(expr)
  mu <- Matrix::colMeans(x)
  sd <- sqrt(pmax(Matrix::colMeans(x^2) - mu^2, 1e-12))
  set.seed(seed)
  pca <- irlba::irlba(
    x,
    nv = min(n_pcs, min(dim(x)) - 1L),
    center = mu,
    scale = sd
  )
  rm(x)
  scores <- pca$u %*% diag(pca$d, nrow = length(pca$d))
  umap <- uwot::umap(
    scores,
    n_neighbors = 15L,
    min_dist = 0.3,
    n_threads = threads,
    n_sgd_threads = threads,
    fast_sgd = TRUE,
    seed = seed
  )
  rownames(umap) <- colnames(expr)
  colnames(umap) <- c("umap_1", "umap_2")
  umap
}

prepare_builder_cosmx <- function(data_dir = NULL, overwrite = FALSE) {
  builder_dir <- demo_builder_dir("cosmx", data_dir)
  out_rds <- file.path(builder_dir, "cosmx_nsclc_seurat.rds")
  if (demo_stage_ready(out_rds, overwrite = overwrite)) {
    return(out_rds)
  }
  demo_require_packages(
    c("Seurat", "SeuratObject", "data.table", "Matrix", "irlba", "uwot"),
    "CosMx"
  )
  archives <- download_cosmx(data_dir = data_dir)
  samples <- names(archives)

  work <- tempfile("cosmx-work-", dirname(builder_dir))
  dir.create(work, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  sections <- lapply(seq_along(samples), function(i) {
    nm <- samples[[i]]
    message(sprintf("Reading CosMx section %d/%d: %s", i, length(samples), nm))
    .cosmx_read_section_seurat(archives[[nm]], nm, work)
  })
  obj <- merge(sections[[1L]], sections[-1L], add.cell.ids = samples)
  rm(sections)
  obj <- SeuratObject::JoinLayers(obj)
  obj <- Seurat::NormalizeData(obj, verbose = FALSE)
  message("Computing joint PCA + UMAP for CosMx NSCLC...")
  umap <- .cosmx_compute_umap(SeuratObject::LayerData(obj, layer = "data"))
  obj[["umap"]] <- Seurat::CreateDimReducObject(
    embeddings = as.matrix(umap[colnames(obj), , drop = FALSE]),
    key = "umap_",
    assay = Seurat::DefaultAssay(obj)
  )
  demo_check_builder_names(colnames(obj), rownames(obj), "CosMx Seurat object")

  stage <- tempfile("cosmx-builder-", dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  saveRDS(obj, file.path(stage, basename(out_rds)))
  demo_publish_dir(stage, builder_dir, "CosMx builder")
  out_rds
}

prepare_viewer_cosmx <- function(
  data_dir = NULL,
  backend = "h5",
  overwrite = FALSE
) {
  demo_check_backend(backend, "h5", "CosMx NSCLC")
  viewer_dir <- demo_viewer_dir("cosmx", backend, data_dir)
  crb <- file.path(viewer_dir, "cerebro_cosmx_nsclc_seurat.crb")
  h5 <- file.path(viewer_dir, "cerebro_cosmx_nsclc_seurat.h5")
  if (demo_stage_ready(c(crb, h5), overwrite = overwrite)) {
    return(crb)
  }
  rds <- prepare_builder_cosmx(data_dir = data_dir, overwrite = FALSE)
  stage <- tempfile("cosmx-viewer-", dirname(viewer_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message("Converting CosMx builder Seurat -> viewer/h5 ...")
  obj <- readRDS(rds)
  obj <- .cosmx_viewer_object(obj)
  out_crb <- file.path(stage, "cerebro_cosmx_nsclc_seurat.crb")
  CerebroNexus::exportFromSeurat(
    object = obj,
    nUMI = "nCount_RNA",
    nGene = "nFeature_RNA",
    file = out_crb,
    viewer_binary = "never",
    groups = c("sample", "tissue", "fov"),
    experiment_name = "CosMx SMI NSCLC FFPE (He et al. 2022)",
    organism = "Homo sapiens",
    expression_matrix_mode = "h5",
    verbose = TRUE
  )
  demo_finish_viewer(out_crb, "cosmx", input = rds)
  demo_publish_dir(stage, viewer_dir, "CosMx viewer")
  file.path(viewer_dir, basename(out_crb))
}

.cosmx_viewer_object <- function(obj) {
  # ReadNanostring uses cell_ID_fov, prefixed with sample at merge.
  obj$fov <- sprintf(
    "%s_F%02d",
    obj$sample,
    as.integer(sub(".*_", "", colnames(obj)))
  )
  for (nm in names(obj@images)) {
    obj@images[[nm]]@boundaries$centroids@coords[, 2L] <-
      -obj@images[[nm]]@boundaries$centroids@coords[, 2L]
  }
  obj
}
