## Thin IR Adapters & Columnar Persistence for Unified Spatial Data Model.
##
## Provides:
## - `spatialModelFromSeurat()`: standard Seurat spatial object -> IR
## - `spatialModelFromTrekkerDir()`: raw official Trekker output/ -> IR
## - `spatialModelWrite()` / `spatialModelRead()`: manifest + per-column
##   columnar observation store + sidecar attachments (round-trip & selective
##   column reads without hydrating unused columns).

.sm0_empty_attachments <- function() {
  data.frame(
    attachment_id = character(),
    observation_id = character(),
    section_id = character(),
    media_type = character(),
    storage = character(),
    path = character(),
    md5 = character(),
    stringsAsFactors = FALSE
  )
}

.sm0_measurements_from_df <- function(obs_df, meta_df, namespace) {
  measurements <- list()
  for (col in colnames(meta_df)) {
    if (col %in% colnames(obs_df)) {
      next
    }
    v <- meta_df[[col]]
    if (!(is.numeric(v) || is.integer(v) || is.factor(v) || is.character(v) || is.logical(v))) {
      next
    }
    obs_df[[col]] <- if (is.factor(v)) as.character(v) else v
    dtype <- if (is.integer(v)) {
      "integer"
    } else if (is.numeric(v)) {
      "double"
    } else if (is.logical(v)) {
      "logical"
    } else {
      "character"
    }
    rng <- if (is.numeric(v) && any(is.finite(v))) range(v[is.finite(v)]) else NULL
    measurements[[col]] <- spatialModelMeasurementDescriptor(
      id = col,
      column = col,
      dtype = dtype,
      namespace = namespace,
      range = rng,
      direction = "neutral",
      scale = "raw",
      capabilities = if (dtype %in% c("double", "integer")) c("color", "filter") else c("color", "label"),
      filter_contract = "view_mask_only",
      label = col
    )
  }
  list(observations = obs_df, measurements = measurements)
}

.sm0_resolve_entity_type <- function(entity_type = NULL, inferred = NULL, default = "cell") {
  if (!is.null(entity_type)) {
    val <- as.character(entity_type)[1L]
    if (!(val %in% .sm0_valid_entity_types())) {
      stop(
        "Invalid `entity_type` `",
        val,
        "`. Must be one of: ",
        paste(.sm0_valid_entity_types(), collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    return(list(value = val, source = "explicit"))
  }
  if (!is.null(inferred)) {
    return(list(value = as.character(inferred)[1L], source = "inferred"))
  }
  list(value = as.character(default)[1L], source = "default")
}

.sm0_infer_seurat_entity_type <- function(object, section_id) {
  imgs <- tryCatch(methods::slot(object, "images"), error = function(e) list())
  if (section_id %in% names(imgs)) {
    cls <- class(imgs[[section_id]])
    if (any(grepl("Visium", cls, ignore.case = TRUE))) {
      return("spot")
    }
    if (any(grepl("SlideSeq", cls, ignore.case = TRUE))) {
      return("bead")
    }
    if (any(grepl("FOV", cls, ignore.case = TRUE))) {
      return("cell")
    }
  }
  NULL
}

.sm0_extract_seurat_coords <- function(object, section_id = NULL) {
  imgs <- tryCatch(methods::slot(object, "images"), error = function(e) list())
  if (is.null(section_id)) {
    if (length(imgs)) {
      section_id <- names(imgs)[1L]
    } else if ("SPATIAL" %in% names(object@reductions)) {
      section_id <- "SPATIAL"
    } else {
      stop("Seurat object has no @images and no SPATIAL reduction.", call. = FALSE)
    }
  }
  if (section_id %in% names(imgs)) {
    img <- imgs[[section_id]]
    if (!isTRUE(methods::validObject(img, test = TRUE))) {
      img <- suppressWarnings(SeuratObject::UpdateSlots(img))
    }
    raw_c <- SeuratObject::GetTissueCoordinates(img)
    bc <- if ("cell" %in% colnames(raw_c)) {
      as.character(raw_c$cell)
    } else if ("cell_barcode" %in% colnames(raw_c)) {
      as.character(raw_c$cell_barcode)
    } else {
      rownames(raw_c)
    }
    num_cols <- names(raw_c)[vapply(raw_c, is.numeric, logical(1))]
    if (length(num_cols) < 2L) {
      stop("Could not locate 2 numeric coordinate columns in image `", section_id, "`.", call. = FALSE)
    }
    return(list(
      section_id = section_id,
      barcodes = bc,
      x = as.numeric(raw_c[[num_cols[1L]]]),
      y = as.numeric(raw_c[[num_cols[2L]]]),
      source = paste0("seurat_image:", section_id)
    ))
  }
  if (section_id %in% names(object@reductions)) {
    emb <- SeuratObject::Embeddings(object, reduction = section_id)
    return(list(
      section_id = section_id,
      barcodes = rownames(emb),
      x = as.numeric(emb[, 1L]),
      y = as.numeric(emb[, 2L]),
      source = paste0("seurat_reduction:", section_id)
    ))
  }
  stop("Section `", section_id, "` not found in Seurat @images or @reductions.", call. = FALSE)
}

#' Project a standard spatial Seurat object into the Unified Spatial Data
#' Model thin IR (without mutating `object`).
spatialModelFromSeurat <- function(
  object,
  section_id = NULL,
  entity_type = NULL,
  dataset_id = "seurat_spatial",
  unit = "px_or_um"
) {
  if (!inherits(object, "Seurat")) {
    stop("`object` must be a Seurat object.", call. = FALSE)
  }
  ext <- .sm0_extract_seurat_coords(object, section_id = section_id)
  sec_id <- ext$section_id
  ent <- .sm0_resolve_entity_type(
    entity_type = entity_type,
    inferred = .sm0_infer_seurat_entity_type(object, sec_id),
    default = "cell"
  )
  entity_type <- ent$value
  all_cells <- colnames(object)
  keep <- ext$barcodes %in% all_cells
  dropped_unmatched <- sum(!keep)
  bcs <- ext$barcodes[keep]
  xs <- ext$x[keep]
  ys <- ext$y[keep]
  obs_ids <- spatialModelObservationId(sec_id, bcs)

  md <- object@meta.data[match(bcs, all_cells), , drop = FALSE]
  obs_df <- data.frame(
    observation_id = obs_ids,
    section_id = rep(sec_id, length(bcs)),
    local_id = bcs,
    raw_barcode = bcs,
    entity_type = rep(entity_type, length(bcs)),
    stringsAsFactors = FALSE
  )
  md_res <- .sm0_measurements_from_df(obs_df, md, namespace = "cerebro.seurat_meta")
  obs_df <- md_res$observations
  measurements <- md_res$measurements

  cs_id <- paste0("seurat_", sec_id, "_canonical")
  coord_systems <- list()
  coord_systems[[cs_id]] <- spatialModelCoordSystem(
    id = cs_id,
    unit = unit,
    axis_orientation = c("x_right", "y_up"),
    canonical = TRUE,
    source = ext$source
  )
  sections <- list()
  sections[[sec_id]] <- list(
    id = sec_id,
    canonical_coord_system = cs_id,
    coordinates = data.frame(
      observation_id = obs_ids,
      x = xs,
      y = ys,
      stringsAsFactors = FALSE
    ),
    alternate_coords = list()
  )
  coord_hash <- spatialModelCoordHash(sections)
  fp <- spatialModelFingerprint(
    observation_ids = obs_ids,
    coord_hash = coord_hash,
    change_reason = "seurat_ingestion"
  )

  list(
    schema_version = CEREBRO_SPATIAL_MODEL_VERSION,
    dataset_id = dataset_id,
    revision = 1L,
    provenance = list(
      ingestion = list(
        source_type = "seurat_spatial",
        entity_type_source = ent$source,
        dropped_counts = if (dropped_unmatched > 0L) list(unmatched_coords = as.integer(dropped_unmatched)) else list()
      ),
      transforms = list()
    ),
    cell_fingerprint = fp,
    observations = obs_df,
    coord_systems = coord_systems,
    sections = sections,
    measurements = measurements,
    derived_artifacts = list(),
    cell_attachments = .sm0_empty_attachments(),
    extensions = list()
  )
}

#' Ingest raw official Trekker multi-file output directory into the Unified
#' Spatial Data Model thin IR.
#'
#' Reads canonical coordinates from `<sample>_Location_ConfPositionedNuclei.csv`,
#' optional positioning QC/confidence from `coords_<sample>.txt`, optional
#' Moran's I from `<sample>_variable_features_spatial_moransi.txt`, optional
#' summary metrics from `<sample>_summary_metrics.csv`, optional Seurat RDS
#' (for cluster labels and alternate y-mirrored SPATIAL coordinates), and
#' optional evidence JPEGs from `cell_bc_plots/` as externalized sidecar
#' manifest entries (rejecting unmapped evidence when `strict_evidence = TRUE`).
spatialModelFromTrekkerDir <- function(
  output_dir,
  sample_prefix,
  section_id = sample_prefix,
  dataset_id = sample_prefix,
  entity_type = NULL,
  companion_files = NULL,
  read_rds = FALSE,
  strict_evidence = TRUE
) {
  ent <- .sm0_resolve_entity_type(entity_type = entity_type, inferred = "nucleus")
  entity_type <- ent$value
  if (!dir.exists(output_dir)) {
    stop("Trekker output_dir not found: ", output_dir, call. = FALSE)
  }
  cf <- if (is.list(companion_files)) companion_files else list()
  pick_file <- function(key, default_name) {
    if (!is.null(cf[[key]]) && nzchar(as.character(cf[[key]])[1L])) {
      as.character(cf[[key]])[1L]
    } else {
      file.path(output_dir, default_name)
    }
  }
  loc_file <- pick_file("location", paste0(sample_prefix, "_Location_ConfPositionedNuclei.csv"))
  if (!file.exists(loc_file)) {
    stop("Canonical Trekker location CSV not found: ", loc_file, call. = FALSE)
  }
  loc <- utils::read.csv(loc_file, stringsAsFactors = FALSE, check.names = FALSE)
  if (ncol(loc) < 3L) {
    stop("Trekker location CSV must have at least 3 columns (barcode, SPATIAL_1, SPATIAL_2).", call. = FALSE)
  }
  barcodes <- as.character(loc[[1L]])
  x_col <- if ("SPATIAL_1" %in% colnames(loc)) "SPATIAL_1" else colnames(loc)[2L]
  y_col <- if ("SPATIAL_2" %in% colnames(loc)) "SPATIAL_2" else colnames(loc)[3L]
  xs <- as.numeric(loc[[x_col]])
  ys <- as.numeric(loc[[y_col]])
  obs_ids <- spatialModelObservationId(section_id, barcodes)

  obs_df <- data.frame(
    observation_id = obs_ids,
    section_id = rep(section_id, length(barcodes)),
    local_id = barcodes,
    raw_barcode = barcodes,
    entity_type = rep(entity_type, length(barcodes)),
    stringsAsFactors = FALSE
  )
  measurements <- list()
  dropped_counts <- list()

  ## Optional positioning confidence & bead stats from coords_<sample>.txt
  coords_txt <- pick_file("coords", paste0("coords_", sample_prefix, ".txt"))
  parsed_rel <- c(basename(loc_file))
  if (file.exists(coords_txt)) {
    parsed_rel <- c(parsed_rel, basename(coords_txt))
    ct <- utils::read.table(
      coords_txt,
      header = TRUE,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    bc_col <- intersect(c("cell_bc", "barcode", "X", colnames(ct)[1L]), colnames(ct))[1L]
    ct_bc <- as.character(ct[[bc_col]])
    ## Trekker coords_<sample>.txt can carry barcodes without `-1` suffix
    if (!any(barcodes %in% ct_bc) && any(sub("-1$", "", barcodes) %in% ct_bc)) {
      idx <- match(sub("-1$", "", barcodes), ct_bc)
    } else {
      idx <- match(barcodes, ct_bc)
    }
    dropped_counts$non_conf_positioned_in_coords_txt <- as.integer(sum(!(ct_bc %in% ct_bc[stats::na.omit(idx)])))
    if ("proportion_SB_UMI_top_cluster" %in% colnames(ct)) {
      obs_df$position_confidence <- as.numeric(ct$proportion_SB_UMI_top_cluster[idx])
      measurements[["position_confidence"]] <- spatialModelMeasurementDescriptor(
        id = "position_confidence",
        column = "position_confidence",
        dtype = "double",
        namespace = "cerebro.spatial.trekker_positioning",
        unit = "proportion",
        range = c(0, 1),
        direction = "higher_is_better",
        scale = "raw",
        capabilities = c("color", "filter", "uncertainty"),
        filter_contract = "view_mask_only",
        label = "Position confidence (heuristic proxy)",
        description = "Heuristic proxy: share of spatial-barcode UMI mass in the adopted bead cluster (source column: proportion_SB_UMI_top_cluster; not a calibrated probability)."
      )
    }
    if ("proportion_SB_UMI_noise" %in% colnames(ct)) {
      obs_df$sb_umi_noise_prop <- as.numeric(ct$proportion_SB_UMI_noise[idx])
      measurements[["sb_umi_noise_prop"]] <- spatialModelMeasurementDescriptor(
        id = "sb_umi_noise_prop",
        column = "sb_umi_noise_prop",
        dtype = "double",
        namespace = "cerebro.spatial.trekker_positioning",
        unit = "proportion",
        range = c(0, 1),
        direction = "lower_is_better",
        scale = "raw",
        capabilities = c("color", "filter", "uncertainty"),
        filter_contract = "view_mask_only",
        label = "Spatial barcode noise share"
      )
    }
    count_specs <- list(
      SB_total = list(id = "sb_total", label = "Total spatial barcodes"),
      SB_UMI_total = list(id = "sb_umi_total", label = "Total spatial-barcode UMIs"),
      SB_top_cluster = list(id = "sb_top_cluster", label = "Spatial barcodes in top cluster"),
      SB_UMI_top_cluster = list(id = "sb_umi_top_cluster", label = "Spatial-barcode UMIs in top cluster"),
      number_clusters = list(id = "bead_cluster_count", label = "Spatial-barcode bead clusters")
    )
    for (src_col in names(count_specs)) {
      if (src_col %in% colnames(ct)) {
        spec <- count_specs[[src_col]]
        vals <- as.numeric(ct[[src_col]][idx])
        obs_df[[spec$id]] <- vals
        fin <- vals[is.finite(vals)]
        measurements[[spec$id]] <- spatialModelMeasurementDescriptor(
          id = spec$id,
          column = spec$id,
          dtype = "integer",
          namespace = "cerebro.spatial.trekker_positioning",
          unit = "count",
          range = if (length(fin)) c(0, max(fin)) else NULL,
          direction = "neutral",
          scale = "raw",
          capabilities = c("color", "filter"),
          filter_contract = "view_mask_only",
          label = spec$label
        )
      }
    }
  }

  cs_canon <- "trekker_location_csv_canonical"
  coord_systems <- list()
  coord_systems[[cs_canon]] <- spatialModelCoordSystem(
    id = cs_canon,
    unit = "um",
    axis_orientation = c("x_right", "y_up"),
    canonical = TRUE,
    source = basename(loc_file)
  )
  alternate_coords <- list()

  ## Optional Seurat RDS: extract cluster labels and register y-mirrored SPATIAL
  ## reduction as an explicit alternate coordinate system (never overwriting canonical).
  rds_file <- pick_file("rds", paste0(sample_prefix, "_ConfPositioned_seurat_spatial.rds"))
  if (isTRUE(read_rds) && file.exists(rds_file) && requireNamespace("SeuratObject", quietly = TRUE)) {
    so <- readRDS(rds_file)
    so_idx <- match(barcodes, colnames(so))
    if ("seurat_clusters" %in% colnames(so@meta.data)) {
      obs_df$seurat_clusters <- as.character(so@meta.data$seurat_clusters[so_idx])
      measurements[["seurat_clusters"]] <- spatialModelMeasurementDescriptor(
        id = "seurat_clusters",
        column = "seurat_clusters",
        dtype = "character",
        namespace = "cerebro.seurat_meta",
        direction = "neutral",
        scale = "raw",
        capabilities = c("color", "label"),
        filter_contract = "view_mask_only",
        label = "Seurat clusters"
      )
    }
    if ("SPATIAL" %in% names(so@reductions)) {
      emb <- SeuratObject::Embeddings(so, "SPATIAL")[so_idx, , drop = FALSE]
      cs_alt <- "trekker_seurat_spatial_y_mirrored"
      coord_systems[[cs_alt]] <- spatialModelCoordSystem(
        id = cs_alt,
        unit = "um",
        axis_orientation = c("x_right", "y_down"),
        canonical = FALSE,
        source = paste0(basename(rds_file), "#SPATIAL")
      )
      alternate_coords[[cs_alt]] <- data.frame(
        observation_id = obs_ids,
        x = as.numeric(emb[, 1L]),
        y = as.numeric(emb[, 2L]),
        stringsAsFactors = FALSE
      )
    }
  }

  sections <- list()
  sections[[section_id]] <- list(
    id = section_id,
    canonical_coord_system = cs_canon,
    coordinates = data.frame(
      observation_id = obs_ids,
      x = xs,
      y = ys,
      stringsAsFactors = FALSE
    ),
    alternate_coords = alternate_coords
  )

  ## Optional externalized evidence JPEGs in cell_bc_plots/
  attachments <- data.frame(
    attachment_id = character(),
    observation_id = character(),
    section_id = character(),
    media_type = character(),
    storage = character(),
    path = character(),
    md5 = character(),
    stringsAsFactors = FALSE
  )
  plots_dir <- pick_file("plots_dir", "cell_bc_plots")
  if (dir.exists(plots_dir)) {
    jpegs <- sort(list.files(plots_dir, pattern = "\\.(jpe?g|png)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE))
    if (length(jpegs)) {
      stems <- sub("\\.[^.]+$", "", basename(jpegs))
      bc_plain <- sub("-1$", "", barcodes)
      m_exact <- match(stems, barcodes)
      m_plain <- match(stems, bc_plain)
      matched <- ifelse(!is.na(m_exact), m_exact, m_plain)
      unmapped <- is.na(matched)
      if (any(unmapped)) {
        if (isTRUE(strict_evidence)) {
          stop(
            "Unmapped Trekker evidence files not present in canonical barcodes: ",
            paste(utils::head(basename(jpegs[unmapped]), 5L), collapse = ", "),
            call. = FALSE
          )
        }
        dropped_counts$unmapped_evidence_files <- as.integer(sum(unmapped))
      }
      keep_j <- !unmapped
      if (any(keep_j)) {
        rel_paths <- sub(
          paste0("^", normalizePath(output_dir, winslash = "/", mustWork = FALSE), "/?"),
          "",
          normalizePath(jpegs[keep_j], winslash = "/", mustWork = FALSE)
        )
        attachments <- data.frame(
          attachment_id = paste0("trekker_ev_", seq_len(sum(keep_j))),
          observation_id = obs_ids[matched[keep_j]],
          section_id = rep(section_id, sum(keep_j)),
          media_type = rep("image/jpeg", sum(keep_j)),
          storage = rep("sidecar", sum(keep_j)),
          path = rel_paths,
          md5 = unname(as.character(tools::md5sum(jpegs[keep_j]))),
          stringsAsFactors = FALSE
        )
      }
    }
  }

  coord_hash <- spatialModelCoordHash(sections)
  genes_tsv <- pick_file("genes", paste0(sample_prefix, "_genes_ConfPositionedNuclei.tsv"))
  n_genes <- NA_integer_
  expr_hash <- NULL
  if (file.exists(genes_tsv)) {
    parsed_rel <- c(parsed_rel, basename(genes_tsv))
    g_lines <- readLines(genes_tsv, warn = FALSE)
    n_genes <- length(g_lines)
    expr_hash <- unname(as.character(tools::md5sum(genes_tsv)))
  } else if (isTRUE(read_rds) && file.exists(rds_file)) {
    parsed_rel <- c(parsed_rel, basename(rds_file))
    expr_hash <- paste0("rds:", file.size(rds_file))
  }
  fp <- spatialModelFingerprint(
    observation_ids = obs_ids,
    coord_hash = coord_hash,
    expression_hash = expr_hash,
    change_reason = "trekker_raw_dir_ingestion"
  )

  ## Derived artifacts (Moran's I, cluster markers, summary metrics)
  derived_artifacts <- list()
  moran_file <- pick_file("moran", paste0(sample_prefix, "_variable_features_spatial_moransi.txt"))
  if (file.exists(moran_file)) {
    parsed_rel <- c(parsed_rel, basename(moran_file))
    moran_df <- tryCatch(
      utils::read.delim(moran_file, stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) utils::read.csv(moran_file, stringsAsFactors = FALSE, check.names = FALSE)
    )
    derived_artifacts[["moran_i"]] <- list(
      id = "moran_i",
      kind = "spatial_features",
      section_id = section_id,
      status = "valid",
      depends_on = list(
        observation_fingerprint = fp$value,
        coord_system = cs_canon,
        expression_hash = expr_hash,
        algorithm_version = "vendor_trekker_moransi"
      ),
      payload = moran_df
    )
  }
  cluster_vf_file <- pick_file("clusters", paste0(sample_prefix, "_variable_features_clusters.csv"))
  if (file.exists(cluster_vf_file)) {
    parsed_rel <- c(parsed_rel, basename(cluster_vf_file))
    cvf_df <- utils::read.csv(cluster_vf_file, stringsAsFactors = FALSE, check.names = FALSE)
    derived_artifacts[["cluster_markers"]] <- list(
      id = "cluster_markers",
      kind = "cluster_markers",
      section_id = section_id,
      status = "valid",
      depends_on = list(
        observation_fingerprint = fp$value,
        expression_hash = expr_hash,
        algorithm_version = "vendor_trekker_cluster_vf"
      ),
      payload = cvf_df
    )
  }
  qc_file <- pick_file("summary", paste0(sample_prefix, "_summary_metrics.csv"))
  if (file.exists(qc_file)) {
    parsed_rel <- c(parsed_rel, basename(qc_file))
    qc_df <- utils::read.csv(qc_file, stringsAsFactors = FALSE, check.names = FALSE)
    derived_artifacts[["trekker_qc"]] <- list(
      id = "trekker_qc",
      kind = "section_qc",
      section_id = section_id,
      status = "valid",
      depends_on = list(
        observation_fingerprint = fp$value,
        coord_system = cs_canon,
        algorithm_version = "vendor_trekker_summary"
      ),
      payload = qc_df
    )
  }

  ## Build complete source_manifest covering all files in output_dir (parsed & unparsed)
  all_files <- sort(list.files(output_dir, recursive = TRUE, full.names = TRUE))
  norm_root <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  rel_all <- sub(paste0("^", norm_root, "/?"), "", normalizePath(all_files, winslash = "/", mustWork = FALSE))
  sizes <- as.numeric(file.size(all_files))
  is_parsed <- rel_all %in% parsed_rel | (rel_all %in% attachments$path)
  roles <- ifelse(
    grepl("^intermediates/", rel_all), "intermediate_artifact",
    ifelse(grepl("\\.html$", rel_all, ignore.case = TRUE), "vendor_report",
    ifelse(grepl("\\.(h5ad|mtx)$", rel_all, ignore.case = TRUE), "alternate_matrix_copy",
    ifelse(grepl("\\.(jpe?g|png)$", rel_all, ignore.case = TRUE), "cell_evidence_image",
    ifelse(grepl("Location", rel_all), "canonical_coordinates",
    ifelse(grepl("coords_", rel_all), "positioning_statistics",
    ifelse(grepl("moransi", rel_all), "spatial_features",
    ifelse(grepl("variable_features_clusters", rel_all), "cluster_markers",
    ifelse(grepl("summary_", rel_all), "qc_and_parameters",
    ifelse(grepl("(genes|barcodes)", rel_all), "axis_dictionary", "companion_file"))))))))))
  reasons <- ifelse(
    is_parsed, "ingested",
    ifelse(grepl("^intermediates/", rel_all), "unfiltered_intermediate_retained_in_source",
    ifelse(grepl("\\.html$", rel_all, ignore.case = TRUE), "static_report_not_parsed",
    ifelse(grepl("\\.(h5ad|mtx)$", rel_all, ignore.case = TRUE), "alternate_format_copy_primary_selected",
           "retained_in_source_manifest")))
  )
  md5s <- ifelse(sizes <= 5 * 1024^2, unname(as.character(tools::md5sum(all_files))), NA_character_)
  source_manifest <- spatialModelSourceManifest(
    path = rel_all,
    size_bytes = sizes,
    md5 = md5s,
    role = roles,
    parsed = is_parsed,
    reason = reasons
  )

  assays <- list(
    RNA = spatialModelAssayDescriptor(
      id = "RNA",
      modality = "rna",
      feature_namespace = "gene_symbol",
      value_type = "umi_counts",
      unit = "umi",
      n_features = n_genes,
      expression_hash = expr_hash
    )
  )

  list(
    schema_version = CEREBRO_SPATIAL_MODEL_VERSION,
    dataset_id = dataset_id,
    revision = 1L,
    provenance = list(
      ingestion = list(
        source_type = "trekker_raw_output_dir",
        entity_type_source = ent$source,
        dropped_counts = dropped_counts
      ),
      transforms = list()
    ),
    source_manifest = source_manifest,
    assays = assays,
    cell_fingerprint = fp,
    observations = obs_df,
    coord_systems = coord_systems,
    sections = sections,
    measurements = measurements,
    derived_artifacts = derived_artifacts,
    cell_attachments = attachments,
    extensions = list(
      trekker_positioning = list(
        namespace = "cerebro.spatial.trekker_positioning",
        schema_version = "0.1.0",
        required = FALSE
      )
    )
  )
}

#' Persist a model to a directory using per-column columnar files so
#' `spatialModelReadColumns()` reads only requested columns on demand.
spatialModelWrite <- function(model, dir) {
  chk <- validateSpatialModel(model)
  if (!isTRUE(chk$valid)) {
    stop("Cannot write invalid model:\n", paste(chk$errors, collapse = "\n"), call. = FALSE)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  obs_dir <- file.path(dir, "observations")
  sec_dir <- file.path(dir, "sections")
  dir.create(obs_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(sec_dir, recursive = TRUE, showWarnings = FALSE)

  obs <- model$observations
  col_files <- stats::setNames(character(ncol(obs)), colnames(obs))
  for (col in colnames(obs)) {
    rel <- file.path("observations", paste0(make.names(col), ".rds"))
    saveRDS(obs[[col]], file.path(dir, rel))
    col_files[[col]] <- rel
  }

  sec_files <- stats::setNames(character(length(model$sections)), names(model$sections))
  for (nm in names(model$sections)) {
    rel <- file.path("sections", paste0(make.names(nm), ".rds"))
    saveRDS(model$sections[[nm]], file.path(dir, rel))
    sec_files[[nm]] <- rel
  }

  manifest <- list(
    schema_version = model$schema_version,
    dataset_id = model$dataset_id,
    revision = model$revision,
    provenance = model$provenance,
    cell_fingerprint = model$cell_fingerprint,
    observation_columns = col_files,
    n_observations = nrow(obs),
    coord_systems = model$coord_systems,
    section_files = sec_files,
    measurements = model$measurements,
    derived_artifacts = model$derived_artifacts,
    cell_attachments = model$cell_attachments,
    extensions = model$extensions
  )
  saveRDS(manifest, file.path(dir, "manifest.rds"))
  invisible(dir)
}

#' Read a model directory back, wiring a true per-column `columnar_reader`
#' so `spatialModelReadColumns()` only reads the requested column files.
spatialModelRead <- function(dir, hydrate_observations = TRUE) {
  mf_path <- file.path(dir, "manifest.rds")
  if (!file.exists(mf_path)) {
    stop("manifest not found: ", mf_path, call. = FALSE)
  }
  mf <- readRDS(mf_path)
  col_files <- mf$observation_columns
  read_cols <- function(cols, observation_ids = NULL) {
    cols <- unique(as.character(cols))
    missing <- setdiff(cols, names(col_files))
    if (length(missing)) {
      stop("Requested columns not found: ", paste(missing, collapse = ", "), call. = FALSE)
    }
    row_idx <- NULL
    if (!is.null(observation_ids)) {
      all_ids <- as.character(readRDS(file.path(dir, col_files[["observation_id"]])))
      row_idx <- match(as.character(observation_ids), all_ids)
      if (anyNA(row_idx)) {
        stop("Requested observation_ids not found.", call. = FALSE)
      }
    }
    data <- lapply(cols, function(c) {
      v <- readRDS(file.path(dir, col_files[[c]]))
      if (is.null(row_idx)) v else v[row_idx]
    })
    names(data) <- cols
    as.data.frame(data, stringsAsFactors = FALSE, check.names = FALSE)
  }

  obs <- if (isTRUE(hydrate_observations)) {
    read_cols(names(col_files))
  } else {
    read_cols(c("observation_id", "section_id", "local_id", "raw_barcode", "entity_type"))
  }
  sections <- lapply(mf$section_files, function(rel) readRDS(file.path(dir, rel)))
  names(sections) <- names(mf$section_files)

  list(
    schema_version = mf$schema_version,
    dataset_id = mf$dataset_id,
    revision = mf$revision,
    provenance = mf$provenance,
    cell_fingerprint = mf$cell_fingerprint,
    observations = obs,
    coord_systems = mf$coord_systems,
    sections = sections,
    measurements = mf$measurements,
    derived_artifacts = mf$derived_artifacts,
    cell_attachments = mf$cell_attachments,
    extensions = mf$extensions,
    columnar_reader = read_cols
  )
}

#' Import raw official Trekker output directory into a clean Seurat object
#' carrying the unified spatial model in `@misc$spatial_model[[section_id]]`
#' (no duplicated `@misc$trekker` slot). Ready for Builder ingestion, region
#' subsetting, and `convertSeuratToCerebro()`.
importTrekkerOutputToSeurat <- function(
  output_dir,
  sample_prefix,
  section_id = "SPATIAL",
  companion_files = NULL,
  strict_evidence = FALSE,
  normalize_rna = TRUE
) {
  if (!requireNamespace("SeuratObject", quietly = TRUE)) {
    stop("SeuratObject is required.", call. = FALSE)
  }
  cf <- if (is.list(companion_files)) companion_files else list()
  rds_file <- if (!is.null(cf$rds) && nzchar(as.character(cf$rds)[1L])) {
    as.character(cf$rds)[1L]
  } else {
    file.path(output_dir, paste0(sample_prefix, "_ConfPositioned_seurat_spatial.rds"))
  }
  if (!file.exists(rds_file)) {
    stop("Trekker ConfPositioned Seurat RDS not found: ", rds_file, call. = FALSE)
  }
  model <- spatialModelFromTrekkerDir(
    output_dir = output_dir,
    sample_prefix = sample_prefix,
    section_id = section_id,
    companion_files = companion_files,
    read_rds = TRUE,
    strict_evidence = strict_evidence
  )
  chk <- validateSpatialModel(model)
  if (!isTRUE(chk$valid)) {
    stop("Invalid Trekker spatial model:\n", paste(chk$errors, collapse = "\n"), call. = FALSE)
  }

  so <- readRDS(rds_file)
  ## Drop legacy SlideSeq @images (coordinates live in canonical SPATIAL reduction
  ## and alternate_coords in @misc$spatial_model).
  so@images <- list()

  obs <- model$observations
  idx <- match(colnames(so), obs$raw_barcode)
  if (anyNA(idx)) {
    stop("Trekker Seurat barcodes do not match canonical Location CSV.", call. = FALSE)
  }
  ## Canonical coordinates from Location CSV into SPATIAL reduction
  sec <- model$sections[[section_id]]
  c_idx <- match(obs$observation_id[idx], sec$coordinates$observation_id)
  emb <- cbind(
    SPATIAL_1 = as.numeric(sec$coordinates$x[c_idx]),
    SPATIAL_2 = as.numeric(sec$coordinates$y[c_idx])
  )
  rownames(emb) <- colnames(so)
  so[[section_id]] <- SeuratObject::CreateDimReducObject(
    embeddings = emb,
    key = paste0(section_id, "_"),
    assay = SeuratObject::DefaultAssay(so)
  )

  ## Attach measurement columns directly into @meta.data (single source of truth)
  for (mnm in names(model$measurements)) {
    col <- model$measurements[[mnm]]$column
    if (col %in% colnames(obs) && !(col %in% colnames(so@meta.data))) {
      so@meta.data[[col]] <- obs[[col]][idx]
    }
  }

  if (isTRUE(normalize_rna) && "RNA" %in% SeuratObject::Assays(so) && requireNamespace("Seurat", quietly = TRUE)) {
    SeuratObject::DefaultAssay(so) <- "RNA"
    so <- Seurat::NormalizeData(so, verbose = FALSE)
  }

  ## Store ONLY section-level unified metadata (no duplicated coordinates/clusters)
  so@misc$spatial_model <- stats::setNames(
    list(list(
      schema_version = model$schema_version,
      coord_system = model$coord_systems[[sec$canonical_coord_system]],
      alternate_coords = sec$alternate_coords,
      measurements = model$measurements,
      derived_artifacts = model$derived_artifacts,
      cell_attachments = model$cell_attachments,
      provenance = model$provenance
    )),
    section_id
  )
  so
}

#' Project a SingleCellExperiment or SpatialExperiment (including outputs of
#' `readH5adAsSCE()` for AnnData/MuData and `readSpatialDataAsSCE()` for
#' SpatialData) into the Unified Spatial Data Model.
spatialModelFromSCE <- function(
  object,
  section_col = NULL,
  entity_type = NULL,
  dataset_id = "sce_spatial",
  unit = "px_or_um"
) {
  if (!methods::is(object, "SingleCellExperiment")) {
    stop("`object` must be a SingleCellExperiment or SpatialExperiment.", call. = FALSE)
  }
  ent <- .sm0_resolve_entity_type(
    entity_type = entity_type,
    inferred = if (methods::is(object, "SpatialExperiment")) "spot" else NULL,
    default = "cell"
  )
  entity_type <- ent$value
  cd <- as.data.frame(SummarizedExperiment::colData(object), stringsAsFactors = FALSE)
  bcs <- colnames(object)
  if (is.null(bcs) || length(bcs) != nrow(cd)) {
    bcs <- rownames(cd)
  }
  if (is.null(bcs) || !length(bcs)) {
    stop("SCE/SpatialExperiment object has no cell/spot barcodes.", call. = FALSE)
  }

  coords_mat <- NULL
  coord_source <- "sce_reducedDim"
  if (methods::is(object, "SpatialExperiment") && requireNamespace("SpatialExperiment", quietly = TRUE)) {
    coords_mat <- SpatialExperiment::spatialCoords(object)
    coord_source <- "SpatialExperiment::spatialCoords"
  } else {
    rd_names <- SingleCellExperiment::reducedDimNames(object)
    hit <- rd_names[tolower(rd_names) == "spatial"]
    if (!length(hit)) {
      stop("SingleCellExperiment has no spatial reducedDim.", call. = FALSE)
    }
    coords_mat <- SingleCellExperiment::reducedDim(object, hit[1L])
    coord_source <- paste0("SingleCellExperiment::reducedDim:", hit[1L])
  }
  if (is.null(coords_mat) || ncol(coords_mat) < 2L) {
    stop("Spatial coordinates must have at least 2 columns.", call. = FALSE)
  }

  if (is.null(section_col)) {
    cand <- intersect(c("sample_id", "section_id", "library_id", "slice"), colnames(cd))
    section_col <- if (length(cand)) cand[1L] else NULL
  }
  sec_vec <- if (!is.null(section_col) && section_col %in% colnames(cd)) {
    as.character(cd[[section_col]])
  } else {
    rep("section_1", length(bcs))
  }
  sec_vec[is.na(sec_vec) | !nzchar(trimws(sec_vec))] <- "section_1"

  obs_ids <- spatialModelObservationId(sec_vec, bcs)
  obs_df <- data.frame(
    observation_id = obs_ids,
    section_id = sec_vec,
    local_id = bcs,
    raw_barcode = bcs,
    entity_type = rep(entity_type, length(bcs)),
    stringsAsFactors = FALSE
  )
  cd_res <- .sm0_measurements_from_df(obs_df, cd, namespace = "cerebro.sce_coldata")
  obs_df <- cd_res$observations
  measurements <- cd_res$measurements

  coord_systems <- list()
  sections <- list()
  for (sec_id in unique(sec_vec)) {
    idx <- which(sec_vec == sec_id)
    cs_id <- paste0("sce_", sec_id, "_canonical")
    coord_systems[[cs_id]] <- spatialModelCoordSystem(
      id = cs_id,
      unit = unit,
      axis_orientation = c("x_right", "y_up"),
      canonical = TRUE,
      source = paste0(coord_source, ":", sec_id)
    )
    sections[[sec_id]] <- list(
      id = sec_id,
      canonical_coord_system = cs_id,
      coordinates = data.frame(
        observation_id = obs_ids[idx],
        x = as.numeric(coords_mat[idx, 1L]),
        y = as.numeric(coords_mat[idx, 2L]),
        stringsAsFactors = FALSE
      ),
      alternate_coords = list()
    )
  }

  coord_hash <- spatialModelCoordHash(sections)
  fp <- spatialModelFingerprint(
    observation_ids = obs_ids,
    coord_hash = coord_hash,
    change_reason = "sce_ingestion"
  )

  list(
    schema_version = CEREBRO_SPATIAL_MODEL_VERSION,
    dataset_id = dataset_id,
    revision = 1L,
    provenance = list(
      ingestion = list(
        source_type = if (methods::is(object, "SpatialExperiment")) "spatial_experiment" else "single_cell_experiment",
        entity_type_source = ent$source
      ),
      transforms = list()
    ),
    cell_fingerprint = fp,
    observations = obs_df,
    coord_systems = coord_systems,
    sections = sections,
    measurements = measurements,
    derived_artifacts = list(),
    cell_attachments = .sm0_empty_attachments(),
    extensions = list()
  )
}

#' Unified entry point: ingest any supported spatial file or directory
#' (Seurat .rds, SpatialExperiment/SCE .rds, AnnData .h5ad/.h5mu, SpatialData
#' .zip, Cerebro .crb, or raw Trekker output directory) into the Unified
#' Spatial Data Model.
#'
#' @param path File or directory path.
#' @param format Input format: `"auto"` (default, inferred from path/class) or
#'   one of `"seurat"`, `"sce"`, `"h5ad"`, `"h5mu"`, `"spatialdata"`,
#'   `"trekker"`, `"crb"`.
#' @param entity_type Optional observation entity type (`"cell"`, `"nucleus"`,
#'   `"spot"`, `"bead"`, `"bin"`). When `NULL` (default), inferred from the
#'   platform/container when possible and recorded in
#'   `provenance$ingestion$entity_type_source`.
#' @param sample_prefix Optional Trekker sample prefix (auto-detected when NULL).
#' @param ... Additional arguments forwarded to the underlying adapter.
spatialModelFromFile <- function(
  path,
  format = "auto",
  entity_type = NULL,
  sample_prefix = NULL,
  companion_files = NULL,
  ...
) {
  valid_formats <- c("auto", "seurat", "sce", "h5ad", "h5mu", "spatialdata", "trekker", "crb")
  format <- tolower(as.character(format)[1L])
  if (!(format %in% valid_formats)) {
    stop("Unsupported `format`: ", format, call. = FALSE)
  }
  if (format == "trekker" || (format == "auto" && dir.exists(path))) {
    if (!dir.exists(path)) {
      stop("Trekker directory not found: ", path, call. = FALSE)
    }
    if (is.null(sample_prefix)) {
      loc_hits <- list.files(path, pattern = "_Location_ConfPositionedNuclei\\.csv$", full.names = FALSE)
      if (length(loc_hits)) {
        sample_prefix <- sub("_Location_ConfPositionedNuclei\\.csv$", "", loc_hits[1L])
      } else {
        stop("Directory does not contain a recognized Trekker Location CSV.", call. = FALSE)
      }
    }
    return(spatialModelFromTrekkerDir(
      path,
      sample_prefix = sample_prefix,
      entity_type = entity_type,
      companion_files = companion_files,
      ...
    ))
  }
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  ext <- tolower(tools::file_ext(path))
  if (format == "crb" || (format == "auto" && ext == "crb")) {
    return(spatialModelFromLegacyCerebro(readCerebro(path), ...))
  }
  ## Auto-detect official Trekker RDS when companion Location CSV sits beside it
  if (format == "auto" && ext == "rds") {
    bn <- basename(path)
    cf <- if (is.list(companion_files)) companion_files else list()
    has_explicit_loc <- !is.null(cf$location) && file.exists(as.character(cf$location)[1L])
    if (has_explicit_loc || grepl("_ConfPositioned_seurat_spatial\\.rds$", bn)) {
      prefix <- if (!is.null(sample_prefix)) {
        sample_prefix
      } else {
        sub("_ConfPositioned_seurat_spatial\\.rds$", "", bn)
      }
      parent_dir <- dirname(path)
      if (has_explicit_loc || file.exists(file.path(parent_dir, paste0(prefix, "_Location_ConfPositionedNuclei.csv")))) {
        cf$rds <- path
        return(spatialModelFromTrekkerDir(
          parent_dir,
          sample_prefix = prefix,
          entity_type = entity_type,
          companion_files = cf,
          read_rds = TRUE,
          ...
        ))
      }
    }
  }
  if (format %in% c("seurat", "sce") || (format == "auto" && ext == "rds")) {
    obj <- readRDS(path)
    if (format == "seurat" || (format == "auto" && inherits(obj, "Seurat"))) {
      return(spatialModelFromSeurat(obj, entity_type = entity_type, ...))
    }
    if (format == "sce" || (format == "auto" && methods::is(obj, "SingleCellExperiment"))) {
      return(spatialModelFromSCE(obj, entity_type = entity_type, ...))
    }
    stop("Unsupported RDS object class: ", class(obj)[1L], call. = FALSE)
  }
  if (format %in% c("h5ad", "h5mu") || (format == "auto" && ext %in% c("h5ad", "h5mu"))) {
    sce <- readH5adAsSCE(path)
    return(spatialModelFromSCE(sce, entity_type = entity_type, ...))
  }
  if (format == "spatialdata" || (format == "auto" && ext == "zip")) {
    sce <- readSpatialDataAsSCE(path)
    return(spatialModelFromSCE(sce, entity_type = entity_type, ...))
  }
  stop("Unsupported spatial file extension: .", ext, call. = FALSE)
}
