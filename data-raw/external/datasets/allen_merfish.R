## Allen Brain Cell Atlas, whole mouse brain MERFISH (Yao et al. 2023, Nature 624:317):
## 59 coronal sections (3,938,808 cells, 550 genes) mapped to the whole mouse brain taxonomy.
##
## Pipeline:
##   source/  -> Official Allen S3 cell metadata CSV, gene CSV, and log2 expression .h5ad
##   builder/ -> allen_merfish.h5ad (joined metadata, taxonomy colors, spatial coords, UMAP)
##   viewer/  -> h5/ via CerebroNexus::convertH5adToCerebro()

.allen_base_url <- "https://allen-brain-cell-atlas.s3.us-west-2.amazonaws.com/"
.allen_levels <- c("class", "subclass", "supertype", "neurotransmitter")

.allen_file_specs <- function() {
  spec <- function(path, size, md5) {
    list(url = paste0(.allen_base_url, path), size = size, md5 = md5)
  }
  list(
    cells = spec(
      "metadata/MERFISH-C57BL6J-638850/20231215/views/cell_metadata_with_cluster_annotation.csv",
      1018613800,
      "b4cddf29d092d5cb29f73af1cc156f7a"
    ),
    genes = spec(
      "metadata/MERFISH-C57BL6J-638850/20231215/gene.csv",
      48416,
      "d9cee1242bc13374b5e2beeea827de3e"
    ),
    expression = spec(
      "expression_matrices/MERFISH-C57BL6J-638850/20230830/C57BL6J-638850-log2.h5ad",
      7627589574,
      "0630f7a36d36ebd336cd8d0564b07b14"
    )
  )
}

download_allen <- function(data_dir = NULL, overwrite = FALSE) {
  src <- demo_source_dir("allen", data_dir)
  specs <- .allen_file_specs()
  paths <- vapply(
    names(specs),
    function(nm) {
      demo_download_file(
        specs[[nm]],
        file.path(src, basename(specs[[nm]]$url)),
        overwrite = overwrite
      )
    },
    character(1)
  )
  invisible(paths)
}

.allen_read_cells <- function(file) {
  cols <- c(
    "cell_label",
    "brain_section_label",
    "average_correlation_score",
    "x",
    "y",
    "z",
    .allen_levels,
    paste0(.allen_levels, "_color")
  )
  tbl <- data.table::fread(
    file,
    select = cols,
    colClasses = list(character = "cell_label"),
    showProgress = FALSE,
    data.table = FALSE,
    na.strings = ""
  )
  missing <- setdiff(cols, names(tbl))
  if (length(missing)) {
    stop(
      "Allen cell table lacks columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  num <- as.integer(sub("^.*[.]", "", tbl$brain_section_label))
  pos <- tapply(tbl$z, num, stats::median)
  ord <- as.integer(names(pos))[order(pos)]
  section <- factor(
    sprintf("Section %02d", num),
    levels = sprintf("Section %02d", ord)
  )

  obs <- data.frame(
    section = section,
    row.names = tbl$cell_label,
    stringsAsFactors = FALSE
  )
  colors <- list()
  for (lvl in .allen_levels) {
    terms <- tbl[[lvl]]
    terms[is.na(terms)] <- "N/A"
    obs[[lvl]] <- factor(terms, levels = sort(unique(terms), method = "radix"))
    col <- tbl[[paste0(lvl, "_color")]]
    keep <- !is.na(col) & terms != "N/A" & !duplicated(terms)
    colors[[lvl]] <- stats::setNames(toupper(col[keep]), terms[keep])
  }
  obs$mapping_score <- tbl$average_correlation_score
  obs$z <- tbl$z
  coords <- cbind(x = tbl$x, y = -tbl$y)
  rownames(coords) <- tbl$cell_label
  list(
    cell_ids = tbl$cell_label,
    obs = obs,
    coordinates = coords,
    colors = colors
  )
}

.allen_read_h5ad_index <- function(h5ad, axis) {
  idx <- rhdf5::h5readAttributes(h5ad, axis)[["_index"]]
  if (is.null(idx)) {
    idx <- "_index"
  }
  as.character(as.vector(rhdf5::h5read(h5ad, paste0(axis, "/", idx))))
}

.allen_read_expression <- function(h5ad, cells, gene_file) {
  obs_ids <- .allen_read_h5ad_index(h5ad, "obs")
  gene_ids <- .allen_read_h5ad_index(h5ad, "var")
  gene_tbl <- data.table::fread(
    gene_file,
    showProgress = FALSE,
    data.table = FALSE
  )
  genes <- gene_tbl$gene_symbol[match(gene_ids, gene_tbl$gene_identifier)]
  if (anyNA(genes) || length(gene_ids) != nrow(gene_tbl)) {
    stop("Allen gene table does not match h5ad var index.", call. = FALSE)
  }
  dup <- genes %in% genes[duplicated(genes)]
  genes[dup] <- paste0(genes[dup], "_", gene_ids[dup])

  col_idx <- match(cells, obs_ids)
  if (anyNA(col_idx)) {
    stop(
      "Allen cell table contains cells absent from the expression h5ad.",
      call. = FALSE
    )
  }
  enc <- as.character(
    rhdf5::h5readAttributes(h5ad, "X")[["encoding-type"]] %||% "array"
  )
  if (identical(enc, "csr_matrix")) {
    ptr <- as.vector(rhdf5::h5read(
      h5ad,
      "X/indptr",
      bit64conversion = "double"
    ))
    vals <- as.vector(rhdf5::h5read(h5ad, "X/data"))
    rows <- as.vector(rhdf5::h5read(h5ad, "X/indices"))
    if (!identical(col_idx, seq_along(obs_ids))) {
      lens <- diff(ptr)[col_idx]
      keep <- sequence(lens, from = ptr[col_idx] + 1)
      vals <- vals[keep]
      rows <- rows[keep]
      ptr <- c(0, cumsum(lens))
    }
    expr <- methods::new(
      "dgCMatrix",
      i = as.integer(rows),
      p = as.integer(ptr),
      x = as.numeric(vals),
      Dim = c(length(genes), length(cells))
    )
  } else if (identical(enc, "array")) {
    blocks <- split(col_idx, ceiling(seq_along(col_idx) / 250000L))
    expr <- do.call(
      cbind,
      lapply(blocks, function(b) {
        m <- rhdf5::h5read(h5ad, "X", index = list(NULL, b))
        methods::as(Matrix::Matrix(m, sparse = TRUE), "CsparseMatrix")
      })
    )
  } else {
    stop("Unsupported Allen X encoding: ", enc, call. = FALSE)
  }
  dimnames(expr) <- list(genes, cells)
  expr
}

.allen_compute_umap <- function(
  expression,
  n_pcs = 30L,
  threads = max(
    1L,
    min(16L, parallel::detectCores(logical = FALSE)),
    na.rm = TRUE
  ),
  seed = 20231213L
) {
  demo_require_packages(c("irlba", "uwot"), "Allen")
  x <- Matrix::t(expression)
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
  uwot::umap(
    scores,
    n_neighbors = 15L,
    min_dist = 0.3,
    n_threads = threads,
    n_sgd_threads = threads,
    fast_sgd = TRUE,
    seed = seed
  )
}

prepare_builder_allen <- function(data_dir = NULL, overwrite = FALSE) {
  builder_dir <- demo_builder_dir("allen", data_dir)
  out_h5ad <- file.path(builder_dir, "allen_merfish.h5ad")
  if (demo_stage_ready(out_h5ad, overwrite = overwrite)) {
    return(out_h5ad)
  }
  demo_require_packages(
    c("data.table", "Matrix", "rhdf5", "irlba", "uwot"),
    "Allen"
  )
  files <- download_allen(data_dir = data_dir)

  message("Reading Allen MERFISH cell metadata and expression...")
  meta <- .allen_read_cells(files[["cells"]])
  expr <- .allen_read_expression(
    files[["expression"]],
    meta$cell_ids,
    files[["genes"]]
  )
  meta$obs$nGene <- as.integer(diff(expr@p))

  message("Computing joint PCA + UMAP for Allen MERFISH...")
  umap <- .allen_compute_umap(expr)

  stage <- tempfile("allen-builder-", dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  demo_write_h5ad(
    path = file.path(stage, basename(out_h5ad)),
    x = expr,
    obs_index = meta$cell_ids,
    obs = meta$obs,
    var_index = rownames(expr),
    obsm = list(X_umap = umap, spatial = meta$coordinates),
    colors = meta$colors
  )
  demo_publish_dir(stage, builder_dir, "Allen MERFISH builder")
  out_h5ad
}

prepare_viewer_allen <- function(
  data_dir = NULL,
  backend = "h5",
  overwrite = FALSE
) {
  demo_check_backend(backend, "h5", "Allen MERFISH")
  viewer_dir <- demo_viewer_dir("allen", backend, data_dir)
  crb <- file.path(viewer_dir, "cerebro_allen_merfish.crb")
  h5 <- file.path(viewer_dir, "cerebro_allen_merfish.h5")
  if (demo_stage_ready(c(crb, h5), overwrite = overwrite)) {
    return(crb)
  }
  h5ad <- prepare_builder_allen(data_dir = data_dir, overwrite = FALSE)
  stage <- tempfile("allen-viewer-", dirname(viewer_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message("Converting Allen builder h5ad -> viewer/h5 ...")
  out_crb <- CerebroNexus::convertH5adToCerebro(
    h5ad_file = h5ad,
    result_dir = stage,
    viewer_binary = "never",
    groups = c("section", .allen_levels),
    ## supertype has 1,201 levels, subclass 338
    max_group_levels = 2000L,
    main_group = "class",
    experiment_name = "Allen whole mouse brain MERFISH (Yao et al. 2023)",
    organism = "Mus musculus",
    expression_matrix_mode = "h5",
    projections = "UMAP",
    spatial_split_by = "section",
    verbose = TRUE
  )
  demo_finish_viewer(out_crb, "allen", input = h5ad)
  demo_publish_dir(stage, viewer_dir, "Allen MERFISH viewer")
  file.path(viewer_dir, basename(out_crb))
}
