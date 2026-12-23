## Kukanja et al. 2024 (Cell 187:1990) spatial spinal cord demos:
##   eae  mouse EAE spinal cord (in situ sequencing, 44 spinal cord sections, 239 genes;
##        8 brain region B sections are dropped during Viewer export, builder/ keeps original)
##   ms   human MS spinal cord (Xenium, 6 sections, 266 genes)
##
## Pipeline:
##   source/  -> Zenodo .h5ad.zip archive
##   builder/ -> Unpacked official .h5ad (ready for Builder UI or CLI)
##   viewer/  -> h5/ via CerebroNexus::readH5adAsSCE() + convertSCEToCerebro() + DAPI section pictures

.kukanja_base_url <- "https://zenodo.org/records/8037425/files/"

.kukanja_specs <- function() {
  list(
    eae = list(
      archive = "EAE_rev_ingest_only_new_v4_with_images_tmap.h5ad.zip",
      h5ad = "EAE_rev_ingest_only_new_v4_with_images_tmap.h5ad",
      size = 567853835,
      md5 = "2df533e6be0347839ffc074039242311",
      experiment = "Kukanja et al. 2024, mouse EAE spinal cord (ISS)",
      organism = "Mus musculus",
      numbers = c("area", "distance_to_boundary_um"),
      drop = c(region = "B"),
      groups = c(
        section = "sample_id",
        condition = "condition",
        time = "time",
        region = "region",
        sex = "SEX",
        compartment = "compartment",
        cell_type_broad = "Annotation 1 (broad)",
        cell_type = "Annotation 3 (medium with DA)",
        cell_type_fine = "Annotation 4 (high)",
        disease_associated = "DA"
      ),
      main_group = "cell_type",
      image_by = "sample_id",
      pixels = "spatial_hires",
      um_per_pixel = NULL
    ),
    ms = list(
      archive = "MS_xenium_data_v5_with_images_tmap.h5ad.zip",
      h5ad = "MS_xenium_data_v5_with_images_tmap.h5ad",
      size = 511633139,
      md5 = "da79033e5a4113184d471debe143e09f",
      experiment = "Kukanja et al. 2024, human MS spinal cord (Xenium)",
      organism = "Homo sapiens",
      numbers = c("cell_area", "nucleus_area"),
      drop = character(),
      groups = c(
        section = "sample_id",
        condition = "type_spec",
        sex = "sex",
        compartment = "compartment_2",
        cell_type_broad = "Level1",
        cell_type = "Level2",
        cell_type_fine = "Level3"
      ),
      main_group = "cell_type",
      image_by = "library_id",
      pixels = "spatial",
      um_per_pixel = 0.2125
    )
  )
}

download_kukanja <- function(
  set = c("eae", "ms"),
  data_dir = NULL,
  overwrite = FALSE
) {
  set <- match.arg(set)
  spec <- .kukanja_specs()[[set]]
  dest <- file.path(demo_source_dir(set, data_dir), spec$archive)
  demo_download_file(
    list(
      url = paste0(.kukanja_base_url, spec$archive),
      size = spec$size,
      md5 = spec$md5
    ),
    dest,
    overwrite = overwrite
  )
}

prepare_builder_kukanja <- function(
  set = c("eae", "ms"),
  data_dir = NULL,
  overwrite = FALSE
) {
  set <- match.arg(set)
  spec <- .kukanja_specs()[[set]]
  builder_dir <- demo_builder_dir(set, data_dir)
  out_h5ad <- file.path(builder_dir, spec$h5ad)
  if (demo_stage_ready(out_h5ad, overwrite = overwrite)) {
    return(out_h5ad)
  }
  archive <- download_kukanja(set, data_dir = data_dir)
  stage <- tempfile("kukanja-builder-", dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  message("Extracting ", basename(archive), " -> builder/ ...")
  utils::unzip(archive, files = spec$h5ad, exdir = stage)
  extracted <- file.path(stage, spec$h5ad)
  if (!file.exists(extracted)) {
    stop(
      "Archive ",
      basename(archive),
      " does not contain ",
      spec$h5ad,
      ".",
      call. = FALSE
    )
  }
  demo_publish_dir(stage, builder_dir, paste("Kukanja", set, "builder"))
  out_h5ad
}

.kukanja_read_obs <- function(h5ad, column) {
  path <- paste0("obs/", column)
  fid <- rhdf5::H5Fopen(h5ad, flags = "H5F_ACC_RDONLY")
  on.exit(rhdf5::H5Fclose(fid), add = TRUE)
  if (!rhdf5::H5Lexists(fid, path)) {
    return(NULL)
  }
  obj <- rhdf5::H5Oopen(fid, path)
  type <- as.character(rhdf5::H5Iget_type(obj))
  rhdf5::H5Oclose(obj)
  if (identical(type, "H5I_GROUP")) {
    codes <- as.vector(rhdf5::h5read(fid, paste0(path, "/codes")))
    cats <- as.character(as.vector(rhdf5::h5read(
      fid,
      paste0(path, "/categories")
    )))
    return(cats[ifelse(codes < 0L, NA_integer_, codes + 1L)])
  }
  as.character(as.vector(rhdf5::h5read(fid, path)))
}

.kukanja_read_obsm <- function(h5ad, name) {
  vals <- rhdf5::h5read(h5ad, paste0("obsm/", name))
  t(vals[1:2, , drop = FALSE])
}

.kukanja_resample_section_picture <- function(picture, pixels, viewer_xy) {
  design <- cbind(pixels, 1)
  fit <- qr.solve(design, viewer_xy)
  extent <- max(apply(viewer_xy, 2L, function(v) diff(range(v))))
  if (
    !all(is.finite(fit)) || max(abs(design %*% fit - viewer_xy)) > 0.01 * extent
  ) {
    return(NULL)
  }
  linear <- fit[1:2, , drop = FALSE]
  shift <- fit[3L, ]
  unit <- sqrt(abs(det(linear)))
  margin <- 0.04 * extent
  xr <- range(viewer_xy[, 1L]) + c(-margin, margin)
  yr <- range(viewer_xy[, 2L]) + c(-margin, margin)
  w <- min(2500L, max(1L, as.integer(ceiling(diff(xr) / unit))))
  h <- min(2500L, max(1L, as.integer(ceiling(diff(yr) / unit))))
  x <- xr[[1L]] + (seq_len(w) - 0.5) * (diff(xr) / w)
  y <- yr[[2L]] - (seq_len(h) - 0.5) * (diff(yr) / h)
  gx <- rep(x, each = h)
  gy <- rep(y, times = w)
  src <- cbind(gx - shift[[1L]], gy - shift[[2L]]) %*% solve(linear)
  col_idx <- floor(src[, 1L]) + 1
  row_idx <- floor(src[, 2L]) + 1
  inside <- col_idx >= 1 &
    col_idx <= nrow(picture) &
    row_idx >= 1 &
    row_idx <= ncol(picture)
  vals <- numeric(length(gx))
  vals[inside] <- picture[cbind(col_idx[inside], row_idx[inside])]
  shown <- vals[inside & vals > 0]
  lim <- if (length(shown)) {
    stats::quantile(shown, c(0.01, 0.995), names = FALSE)
  } else {
    c(0, 1)
  }
  grey <- pmin(1, pmax(0, (vals - lim[[1L]]) / max(diff(lim), 1)))
  img <- array(0, dim = c(h, w, 2L))
  img[,, 1L] <- matrix(grey, nrow = h)
  img[,, 2L] <- matrix(as.numeric(inside), nrow = h)
  list(
    image = img,
    bounds = c(
      xmin = xr[[1L]],
      xmax = xr[[2L]],
      ymin = yr[[1L]],
      ymax = yr[[2L]]
    )
  )
}

## Cuts one grey picture per section out of the slide image in the h5ad and
## embeds it in the CRB. The picture is resampled into the coordinates the CRB
## holds for that section, so it lines up with the cells whatever sign or
## orientation the converter gave them. Returns the number of pictures
## embedded.
.kukanja_embed_pictures <- function(h5ad, spec, crb, set) {
  cerebro <- CerebroNexus::readCerebro(crb)
  names(cerebro$spatial) <- demo_section_names(names(cerebro$spatial))
  sections <- rhdf5::h5read(h5ad, "obs/sample_id/categories")
  # Match the authors' categorical order without discarding unexpected sections.
  cerebro$spatial <- cerebro$spatial[order(match(
    names(cerebro$spatial),
    sections
  ))]
  data <- list()
  for (name in cerebro$availableSpatial()) {
    data[[name]] <- cerebro$getSpatialData(name, hydrate_expression = FALSE)
  }
  coordinates <- lapply(data, function(entry) {
    as.matrix(entry$coordinates[, c("x", "y")])
  })
  out_dir <- tempfile("kukanja-pictures-")
  dir.create(out_dir)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  manifest <- .kukanja_write_pictures(h5ad, spec, out_dir, coordinates)
  for (name in names(manifest)) {
    for (label in names(manifest[[name]])) {
      picture <- manifest[[name]][[label]]
      data[[name]]$histology_images[[label]] <- list(
        histology_image = paste0(
          "data:image/png;base64,",
          base64enc::base64encode(file.path(out_dir, picture$path))
        ),
        histology_image_bounds = picture$bounds,
        image_label = label
      )
    }
    cerebro$addSpatialData(name, data[[name]])
  }
  demo_finish_viewer(crb, set, cerebro, input = h5ad)
  length(manifest)
}

.kukanja_write_pictures <- function(h5ad, spec, out_dir, coordinates) {
  slides <- .kukanja_read_obs(h5ad, spec$image_by)
  sections <- .kukanja_read_obs(h5ad, "sample_id")
  pixels_all <- tryCatch(
    .kukanja_read_obsm(h5ad, spec$pixels),
    error = function(e) NULL
  )
  if (is.null(slides) || is.null(sections) || is.null(pixels_all)) {
    return(list())
  }
  manifest <- list()
  for (sec in unique(sections)) {
    rows <- which(sections == sec)
    viewer_xy <- coordinates[[sec]]
    ## Rows of a section keep the h5ad order; a count mismatch or a poor fit
    ## (checked in the resampling) means the picture would not line up.
    if (is.null(viewer_xy) || nrow(viewer_xy) != length(rows)) {
      next
    }
    slide <- names(sort(table(slides[rows]), decreasing = TRUE))[[1L]]
    base <- paste0("uns/spatial/", slide)
    pic <- tryCatch(
      rhdf5::h5read(h5ad, paste0(base, "/images/hires")),
      error = function(e) NULL
    )
    if (length(dim(pic)) != 2L) {
      next
    }
    storage.mode(pic) <- "double"
    px <- pixels_all[rows, , drop = FALSE]
    if (!is.null(spec$um_per_pixel)) {
      sf <- as.numeric(rhdf5::h5read(
        h5ad,
        paste0(base, "/scalefactors/tissue_hires_scalef")
      ))
      px <- px / spec$um_per_pixel * sf
    }
    cut <- .kukanja_resample_section_picture(pic, px, viewer_xy)
    if (is.null(cut)) {
      next
    }
    fname <- paste0(gsub("[^A-Za-z0-9_.-]", "_", sec), ".png")
    png::writePNG(cut$image, file.path(out_dir, fname))
    manifest[[sec]] <- list(DAPI = list(path = fname, bounds = cut$bounds))
  }
  manifest
}

.kukanja_viewer_sce <- function(sce, spec) {
  for (group in names(spec$drop)) {
    values <- sce[[spec$groups[[group]]]]
    sce <- sce[, !values %in% spec$drop[[group]]]
  }
  if ("cell_id" %in% names(SummarizedExperiment::colData(sce))) {
    colnames(sce) <- as.character(sce$cell_id)
  }
  meta <- SummarizedExperiment::colData(sce)[, c(
    unname(spec$groups),
    spec$numbers
  )]
  names(meta) <- c(names(spec$groups), spec$numbers)
  counts <- SummarizedExperiment::assay(sce, "X")
  meta$nUMI <- Matrix::colSums(counts)
  meta$nGene <- diff(counts@p)
  SummarizedExperiment::assay(sce, "X") <- demo_log_normalize(counts)
  SummarizedExperiment::colData(sce) <- droplevels(meta)
  colors <- S4Vectors::metadata(sce)$group_colors
  S4Vectors::metadata(sce)$group_colors <- Map(
    function(column, values) {
      palette <- colors[[column]]
      palette[names(palette) %in% values]
    },
    spec$groups,
    as.list(meta)[names(spec$groups)]
  )
  dims <- SingleCellExperiment::reducedDims(sce)
  xy <- dims$xy_loc[, 1:2, drop = FALSE]
  xy[, 2L] <- -xy[, 2L]
  SingleCellExperiment::reducedDims(sce) <- list(
    umap = dims$UMAP,
    spatial = xy
  )
  sce
}

prepare_viewer_kukanja <- function(
  set = c("eae", "ms"),
  data_dir = NULL,
  backend = "h5",
  overwrite = FALSE
) {
  set <- match.arg(set)
  spec <- .kukanja_specs()[[set]]
  demo_check_backend(backend, "h5", paste("Kukanja", set))
  viewer_dir <- demo_viewer_dir(set, backend, data_dir)
  stem <- paste0("cerebro_", tools::file_path_sans_ext(spec$h5ad))
  crb <- file.path(viewer_dir, paste0(stem, ".crb"))
  h5 <- file.path(viewer_dir, paste0(stem, ".h5"))
  if (demo_stage_ready(c(crb, h5), overwrite = overwrite)) {
    return(crb)
  }
  h5ad <- prepare_builder_kukanja(set, data_dir = data_dir, overwrite = FALSE)
  stage <- tempfile("kukanja-viewer-", dirname(viewer_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message("Converting Kukanja ", set, " builder h5ad -> viewer/h5 ...")
  sce <- CerebroNexus::readH5adAsSCE(h5ad, spatial_images = FALSE)
  sce <- .kukanja_viewer_sce(sce, spec)
  out_crb <- CerebroNexus::convertSCEToCerebro(
    sce_file = sce,
    .source_name = h5ad,
    assay = "X",
    result_dir = stage,
    viewer_binary = "never",
    groups = names(spec$groups),
    projections = "umap",
    main_group = spec$main_group,
    experiment_name = spec$experiment,
    organism = spec$organism,
    expression_matrix_mode = "h5",
    spatial_split_by = "section",
    verbose = TRUE
  )
  rm(sce)
  n_pictures <- .kukanja_embed_pictures(h5ad, spec, out_crb, set)
  message("Embedded ", n_pictures, " section picture(s) in the CRB.")
  demo_publish_dir(stage, viewer_dir, paste("Kukanja", set, "viewer"))
  file.path(viewer_dir, basename(out_crb))
}
