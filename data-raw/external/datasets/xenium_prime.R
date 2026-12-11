## 10x Xenium Prime 5K mouse brain coronal FF demo (63,173 cells, 5,006 genes)
## with four-stain fluorescence microscopy composite (DAPI, ATP1A1/CD45/E-Cadherin,
## 18S, alphaSMA/Vimentin).
##
## Pipeline:
##   source/  -> Official 10x outs.zip (13.3 GB)
##   builder/ -> xenium_prime_seurat.rds (Seurat::LoadXenium + official UMAP/clusters)
##               + morphology.png / morphology.json
##   viewer/  -> h5/ via CerebroNexus::convertSeuratToCerebro() + embedded microscopy

.xenium_prime_spec <- function() {
  list(
    url = paste0(
      "https://cf.10xgenomics.com/samples/xenium/3.0.0/",
      "Xenium_Prime_Mouse_Brain_Coronal_FF/",
      "Xenium_Prime_Mouse_Brain_Coronal_FF_outs.zip"
    ),
    size = 13315451681,
    sha256 = "d624a46a468596969b7021dc12b0fa09690b92f741e6d51642183da8e45a3729"
  )
}

download_xenium_prime <- function(data_dir = NULL, overwrite = FALSE) {
  dest <- file.path(demo_source_dir("xenium-prime", data_dir), "outs.zip")
  demo_download_file(.xenium_prime_spec(), dest, overwrite = overwrite)
}

.xenium_prime_stains <- function() {
  data.frame(
    name = c("DAPI", "ATP1A1/CD45/E-Cadherin", "18S", "alphaSMA/Vimentin"),
    colour = c("#4c8dff", "#3fd14a", "#ff4fd8", "#ffd23f"),
    stringsAsFactors = FALSE
  )
}

.xenium_prime_level <- function(sizes, max_px = 4096L) {
  longest <- apply(sizes, 1L, max)
  enough <- which(longest >= max_px)
  if (length(enough)) enough[[which.min(longest[enough])]] else 1L
}

.xenium_prime_window <- function(plane) {
  pos <- as.numeric(plane)
  pos <- pos[is.finite(pos) & pos > 0]
  if (!length(pos)) {
    return(c(0, 1))
  }
  w <- stats::quantile(pos, c(0.005, 0.999), names = FALSE, type = 7)
  if (w[[2L]] > w[[1L]]) w else c(0, max(w[[2L]], 1))
}

.xenium_prime_compose <- function(planes, stains = .xenium_prime_stains()) {
  if (length(dim(planes)) != 3L || dim(planes)[[3L]] != nrow(stains)) {
    stop("Expected one plane per stain.", call. = FALSE)
  }
  rgb_arr <- array(0, dim = c(dim(planes)[1:2], 3L))
  windows <- vector("list", nrow(stains))
  for (s in seq_len(nrow(stains))) {
    plane <- planes[,, s]
    w <- .xenium_prime_window(plane)
    windows[[s]] <- w
    sig <- pmin(pmax((plane - w[[1L]]) / (w[[2L]] - w[[1L]]), 0), 1)
    wt <- grDevices::col2rgb(stains$colour[[s]])[, 1L] / 255
    for (ch in 1:3) {
      rgb_arr[,, ch] <- rgb_arr[,, ch] + sig * wt[[ch]]
    }
  }
  list(rgb = pmin(rgb_arr, 1), windows = windows)
}

.xenium_prime_morphology <- function(ome, png_file, info_file, max_px = 4096L) {
  demo_require_packages(c("RBioFormats", "png", "jsonlite"), "Xenium Prime 5K")
  if (is.null(getOption("java.parameters"))) {
    options(java.parameters = "-Xmx4g")
  }
  stains <- .xenium_prime_stains()
  meta <- RBioFormats::read.metadata(ome)
  sizes <- t(vapply(
    seq_along(meta),
    function(lvl) {
      core <- RBioFormats::coreMetadata(meta, series = lvl)
      c(core$sizeX, core$sizeY, core$sizeC)
    },
    numeric(3L)
  ))
  omexml <- RBioFormats::read.omexml(ome)
  micron <- function(axis) {
    as.numeric(sub(
      ".*PhysicalSize[XY]=\"([^\"]+)\".*",
      "\\1",
      regmatches(
        omexml,
        regexpr(sprintf("PhysicalSize%s=\"[^\"]+\"", axis), omexml)
      )
    ))
  }
  pixel <- c(x = micron("X"), y = micron("Y"))
  level <- .xenium_prime_level(sizes[, 1:2, drop = FALSE], max_px)
  img <- RBioFormats::read.image(ome, resolution = level, normalize = FALSE)
  planes <- aperm(
    as.array(img)[,, seq_len(nrow(stains)), drop = FALSE],
    c(2L, 1L, 3L)
  )
  comp <- .xenium_prime_compose(planes, stains)
  png::writePNG(comp$rgb, png_file)
  full <- sizes[1L, 1:2]
  info <- list(
    sourceSize = unname(full),
    pixelSize = unname(pixel),
    displaySize = c(dim(comp$rgb)[[2L]], dim(comp$rgb)[[1L]]),
    bounds = list(
      xmin = 0,
      xmax = full[[1L]] * pixel[["x"]],
      ymin = 0,
      ymax = full[[2L]] * pixel[["y"]]
    ),
    channels = lapply(seq_len(nrow(stains)), function(i) {
      list(
        name = stains$name[[i]],
        colour = stains$colour[[i]],
        window = comp$windows[[i]]
      )
    })
  )
  jsonlite::write_json(info, info_file, auto_unbox = TRUE, pretty = TRUE)
  invisible(info)
}

.xenium_prime_read_analysis <- function(archive, work, cells) {
  members <- utils::untar(archive, list = TRUE)
  read_csv_member <- function(suffix) {
    hit <- members[endsWith(members, suffix)]
    if (length(hit) != 1L) {
      stop("Missing Prime 5K analysis member: ", suffix, call. = FALSE)
    }
    utils::untar(archive, files = hit, exdir = work)
    utils::read.csv(file.path(work, hit), check.names = FALSE)
  }
  cl <- read_csv_member("clustering/gene_expression_graphclust/clusters.csv")
  pr <- read_csv_member("umap/gene_expression_2_components/projection.csv")
  idx <- match(cells, pr$Barcode)
  umap <- as.matrix(pr[idx, -match("Barcode", names(pr)), drop = FALSE])
  rownames(umap) <- cells
  colnames(umap) <- c("umap_1", "umap_2")
  cluster <- cl$Cluster[match(cells, cl$Barcode)]
  list(
    cluster = factor(ifelse(
      is.na(cluster),
      "Unassigned",
      paste("Cluster", cluster)
    )),
    umap = umap
  )
}

prepare_builder_xenium_prime <- function(data_dir = NULL, overwrite = FALSE) {
  builder_dir <- demo_builder_dir("xenium-prime", data_dir)
  out_rds <- file.path(builder_dir, "xenium_prime_seurat.rds")
  out_png <- file.path(builder_dir, "morphology.png")
  out_json <- file.path(builder_dir, "morphology.json")
  if (demo_stage_ready(c(out_rds, out_png, out_json), overwrite = overwrite)) {
    return(out_rds)
  }
  demo_require_packages(
    c("Seurat", "SeuratObject", "hdf5r", "RBioFormats", "png", "jsonlite"),
    "Xenium Prime 5K"
  )
  archive <- download_xenium_prime(data_dir = data_dir)

  work <- tempfile("xenium-prime-work-", dirname(builder_dir))
  dir.create(work, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  members <- c(
    "cell_feature_matrix.h5",
    "cells.csv.gz",
    "analysis.tar.gz",
    sprintf("morphology_focus/morphology_focus_%04d.ome.tif", 0:3)
  )
  message("Extracting Xenium Prime 5K outs files...")
  utils::unzip(archive, files = members, exdir = work)

  message("Loading Xenium Prime 5K with Seurat::LoadXenium()...")
  obj <- Seurat::LoadXenium(work, fov = "fov", molecule.coordinates = FALSE)
  obj <- Seurat::NormalizeData(obj, verbose = FALSE)
  analysis <- .xenium_prime_read_analysis(
    file.path(work, "analysis.tar.gz"),
    work,
    colnames(obj)
  )
  keep <- stats::complete.cases(analysis$umap)
  if (!all(keep)) {
    obj <- obj[, keep]
    analysis$cluster <- droplevels(analysis$cluster[keep])
    analysis$umap <- analysis$umap[keep, , drop = FALSE]
  }
  obj$sample <- factor("coronal")
  obj$cluster <- analysis$cluster
  obj[["umap"]] <- Seurat::CreateDimReducObject(
    embeddings = analysis$umap,
    key = "umap_",
    assay = Seurat::DefaultAssay(obj)
  )
  demo_check_builder_names(
    colnames(obj),
    rownames(obj),
    "Xenium Prime Seurat object"
  )

  stage <- tempfile("xenium-prime-builder-", dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  saveRDS(obj, file.path(stage, basename(out_rds)))
  .xenium_prime_morphology(
    file.path(work, "morphology_focus", "morphology_focus_0000.ome.tif"),
    file.path(stage, basename(out_png)),
    file.path(stage, basename(out_json))
  )
  demo_publish_dir(stage, builder_dir, "Xenium Prime builder")
  out_rds
}

prepare_viewer_xenium_prime <- function(
  data_dir = NULL,
  backend = "h5",
  overwrite = FALSE
) {
  demo_check_backend(backend, "h5", "Xenium Prime 5K")
  viewer_dir <- demo_viewer_dir("xenium-prime", backend, data_dir)
  crb <- file.path(viewer_dir, "cerebro_xenium_prime_seurat.crb")
  h5 <- file.path(viewer_dir, "cerebro_xenium_prime_seurat.h5")
  if (demo_stage_ready(c(crb, h5), overwrite = overwrite)) {
    return(crb)
  }
  rds <- prepare_builder_xenium_prime(data_dir = data_dir, overwrite = FALSE)
  builder_dir <- dirname(rds)
  stage <- tempfile("xenium-prime-viewer-", dirname(viewer_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message("Converting Xenium Prime builder Seurat -> viewer/h5 ...")
  out_crb <- CerebroNexus::convertSeuratToCerebro(
    seurat_file = rds,
    result_dir = stage,
    viewer_binary = "never",
    assay = "Xenium",
    nUMI = "nCount_Xenium",
    nGene = "nFeature_Xenium",
    groups = c("cluster", "sample"),
    experiment_name = "Mouse brain (Xenium Prime 5K)",
    organism = "Mus musculus",
    expression_matrix_mode = "h5",
    verbose = TRUE
  )
  png_src <- file.path(builder_dir, "morphology.png")
  json_src <- file.path(builder_dir, "morphology.json")
  if (
    file.exists(png_src) &&
      file.exists(json_src) &&
      requireNamespace("base64enc", quietly = TRUE)
  ) {
    info <- jsonlite::fromJSON(json_src)
    crb_obj <- CerebroNexus::readCerebro(out_crb)
    fov_name <- names(crb_obj$spatial)[[1L]]
    if (!is.null(fov_name)) {
      b64 <- base64enc::base64encode(png_src)
      bnds <- unlist(info$bounds)
      if (
        bnds[["ymin"]] < 0 &&
          min(crb_obj$spatial[[fov_name]]$coordinates$y, na.rm = TRUE) >= 0
      ) {
        bnds[["ymax"]] <- abs(bnds[["ymin"]])
        bnds[["ymin"]] <- 0
      }
      crb_obj$spatial[[fov_name]]$histology_images <- list(
        "Four-stain fluorescence" = list(
          histology_image = paste0("data:image/png;base64,", b64),
          histology_image_bounds = bnds
        )
      )
      CerebroNexus::saveCerebro(crb_obj, out_crb, viewer_binary = "never")
    }
  }
  demo_ensure_viewer_pack(out_crb, overwrite = TRUE)
  demo_publish_dir(stage, viewer_dir, "Xenium Prime viewer")
  file.path(viewer_dir, basename(out_crb))
}
