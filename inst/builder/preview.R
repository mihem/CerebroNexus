##----------------------------------------------------------------------------##
## Show the projection before it is written.
##
## Cheap insurance: an object can pass every structural check and still be the
## wrong one, or be coloured by a variable that turns out to be a batch label.
## One look answers that before a file exists.
##
## Pure: object in, bounded preview data out. No Shiny.
##----------------------------------------------------------------------------##

## Above this many cells the plot stops being informative and starts being slow.
BUILDER_PREVIEW_MAX <- 1000L
BUILDER_SPATIAL_PREVIEW_MAX <- 5000L

## `size` of `n` rows, evenly spaced and in order: the same rows every time
## without R's random number generator (set.seed() would change the random
## numbers of the user's whole R session).
.builder_spread_sample <- function(n, size) {
  as.integer(round(seq(1, n, length.out = size)))
}

.builder_alignment_sample <- function(rows, max_cells) {
  max_cells <- suppressWarnings(as.integer(max_cells %||% BUILDER_PREVIEW_MAX))
  if (is.na(max_cells) || max_cells < 1L) {
    max_cells <- BUILDER_PREVIEW_MAX
  }
  if (rows <= max_cells) {
    return(seq_len(rows))
  }
  .builder_spread_sample(rows, max_cells)
}

.builder_alignment_bounds <- function(frame) {
  if (is.null(frame) || !nrow(frame)) {
    return(NULL)
  }
  xr <- range(frame$x, finite = TRUE)
  yr <- range(frame$y, finite = TRUE)
  if (length(xr) != 2L || length(yr) != 2L || !all(is.finite(c(xr, yr)))) {
    return(NULL)
  }
  list(xmin = xr[[1L]], xmax = xr[[2L]], ymin = yr[[1L]], ymax = yr[[2L]])
}

.builder_alignment_unavailable <- function(sections = list(), message) {
  list(
    available = FALSE,
    message = message,
    sections = sections,
    section = NULL,
    projection_name = NULL,
    transcriptome = NULL,
    spatial = NULL,
    bounds = NULL,
    coordinate_frame = NULL,
    roi_bounds = list(),
    total_cells = 0L,
    capped = FALSE
  )
}

#' Cell identities and Viewer Group labels when no projection exists.
.builder_alignment_group_frame <- function(object, group = NULL) {
  cells <- as.character(SeuratObject::Cells(object))
  metadata <- object@meta.data
  groups <- if (!is.null(group) && group %in% colnames(metadata)) {
    as.character(metadata[[group]][match(cells, rownames(metadata))])
  } else {
    rep("cells", length(cells))
  }
  groups[is.na(groups)] <- "N/A"
  data.frame(
    cell_barcode = cells,
    x = rep(NA_real_, length(cells)),
    y = rep(NA_real_, length(cells)),
    group = groups,
    stringsAsFactors = FALSE
  )
}

#' Resolve the selected layer's cell cohort without reading expression values.
#'
#' Spatial alignment only needs cell identities. Materialising a logical split
#' layer with JoinLayers can be orders of magnitude more expensive than the
#' preview itself, so reproduce the resolver's partition proof using layer
#' membership metadata and never request LayerData for an Assay5 object.
#'
#' A missing or unavailable layer (a raw Xenium object has only `counts`) falls
#' back to `data`, then `counts`, as the Configure default does, and then to
#' the assay's cells: the alignment never needs expression values.
builder_alignment_layer_cells <- function(object, assay, layer = NULL) {
  if (
    !is.character(assay) ||
      length(assay) != 1L ||
      is.na(assay) ||
      !nzchar(assay) ||
      !assay %in% names(object@assays)
  ) {
    stop("The selected assay is not available.", call. = FALSE)
  }
  assay_object <- object[[assay]]
  usable <- is.character(layer) &&
    length(layer) == 1L &&
    !is.na(layer) &&
    nzchar(layer)
  cells <- if (usable) {
    .builder_alignment_layer_cohort(assay_object, layer)
  }
  for (fallback in c("data", "counts")) {
    if (!is.null(cells)) {
      break
    }
    cells <- tryCatch(
      .builder_alignment_layer_cohort(assay_object, fallback),
      error = function(error) NULL
    )
  }
  cells %||% as.character(SeuratObject::Cells(assay_object))
}

## A package-internal function. The Builder worker sources this file without
## the package internals in scope, so take them from the namespace there.
.builder_package_function <- function(name) {
  get0(name, mode = "function") %||%
    get(name, envir = asNamespace("CerebroNexus"), inherits = FALSE)
}

## The cells of one layer, or NULL when the assay has no such layer.
.builder_alignment_layer_cohort <- function(assay_object, layer) {
  package_helper <- .builder_package_function
  if (!inherits(assay_object, "Assay5")) {
    if (!layer %in% methods::slotNames(assay_object)) {
      return(NULL)
    }
    cells <- colnames(methods::slot(assay_object, layer))
    if (!length(cells)) {
      stop("The selected layer does not contain cells.", call. = FALSE)
    }
    return(as.character(cells))
  }

  layer_names <- SeuratObject::Layers(assay_object)
  if (layer %in% layer_names) {
    cells <- SeuratObject::Cells(assay_object, layer = layer)
    if (!length(cells)) {
      stop("The selected layer does not contain cells.", call. = FALSE)
    }
    return(as.character(cells))
  }

  protected_candidates <- package_helper(".layer_prefix_candidates")(
    assay_object,
    layer
  )
  candidates <- package_helper(".layer_partition_candidates")(
    protected_candidates,
    layer
  )
  if (!length(candidates)) {
    return(NULL)
  }
  memberships <- lapply(candidates, function(candidate) {
    SeuratObject::Cells(assay_object, layer = candidate)
  })
  names(memberships) <- candidates
  assay_cells <- SeuratObject::Cells(assay_object)
  direct_candidates <- package_helper(".direct_layer_partition_candidates")(
    candidates,
    layer
  )
  direct_partition <- package_helper(".find_layer_partition")(
    assay_cells,
    memberships[direct_candidates]
  )
  partition <- if (identical(direct_partition$status, "unique")) {
    direct_partition
  } else {
    package_helper(".find_layer_partition")(assay_cells, memberships)
  }
  if (identical(partition$status, "ambiguous")) {
    stop(
      "The selected layer has more than one valid cell partition.",
      call. = FALSE
    )
  }
  nested_root <- if (identical(direct_partition$status, "unique")) {
    NULL
  } else if (identical(partition$status, "unique")) {
    package_helper(".nested_partition_root")(layer, partition$layers)
  } else {
    NULL
  }
  if (!is.null(nested_root)) {
    stop(
      "The selected layer has an ambiguous nested cell partition.",
      call. = FALSE
    )
  }
  if (!identical(partition$status, "unique")) {
    stop(
      "The selected split layers do not form one complete cell partition.",
      call. = FALSE
    )
  }
  as.character(assay_cells)
}

#' A bounded pair of transcriptome and physical coordinates for alignment.
#'
#' Both frames are sampled with one shared index after joining by canonical
#' cell barcode. That makes linked selection exact and prevents row-order drift.
#' Full-data physical bounds are retained for deterministic image fitting.
#' All-ROI previews stay raw for live section transforms in the browser; ROI
#' previews receive the section transform first so the browser only applies the
#' ROI-local transform, matching the built Viewer.
## The alignment sections of a dataset depend only on its object, which the
## worker never changes in place: it is loaded or reopened from one snapshot.
## Each preview request (every section switch) recomputed them, 1.06 s for 59
## sections of 4.3 million cells; they are kept per dataset id for the
## snapshot they came from and recomputed when the snapshot changes.
builder_alignment_sections_cached <- function(id, object) {
  snapshots <- get0(".builder_snapshots", envir = globalenv(), inherits = FALSE)
  snapshot <- if (is.environment(snapshots) && is.character(id)) {
    get0(id, envir = snapshots, inherits = FALSE)
  }
  identity <- tryCatch(
    .builder_worker_identity(snapshot),
    error = function(error) NULL
  )
  if (is.null(identity)) {
    return(builder_spatial_alignment_sections(object))
  }
  cache <- get0(
    ".builder_alignment_sections_cache",
    envir = globalenv(),
    inherits = FALSE
  )
  if (!is.environment(cache)) {
    cache <- new.env(parent = emptyenv())
    assign(".builder_alignment_sections_cache", cache, envir = globalenv())
  }
  ## Drop entries for datasets that have left the worker's snapshot table.
  stale <- setdiff(
    ls(cache, all.names = TRUE),
    ls(snapshots, all.names = TRUE)
  )
  if (length(stale)) {
    rm(list = stale, envir = cache)
  }
  hit <- get0(id, envir = cache, inherits = FALSE)
  if (is.list(hit) && identical(hit$identity, identity)) {
    return(hit$sections)
  }
  sections <- builder_spatial_alignment_sections(object)
  assign(id, list(identity = identity, sections = sections), envir = cache)
  sections
}

builder_alignment_preview_model <- function(
  object,
  default_projection = NULL,
  group = NULL,
  roi = NULL,
  section_id = NULL,
  assay = NULL,
  layer = NULL,
  base_coordinate_transform = NULL,
  max_cells = BUILDER_PREVIEW_MAX,
  .sections = NULL
) {
  roi <- as.character(roi %||% "")
  if (length(roi) != 1L || is.na(roi)) {
    roi <- ""
  }
  sections <- .sections %||% builder_spatial_alignment_sections(object)
  if (!length(sections)) {
    return(.builder_alignment_unavailable(
      sections,
      "Spatial or Trekker coordinates are not available for this dataset."
    ))
  }
  section_ids <- vapply(sections, `[[`, character(1), "id")
  if (is.null(section_id) || !section_id %in% section_ids) {
    section_id <- section_ids[[1L]]
  }
  section <- sections[[match(section_id, section_ids)]]

  if (identical(section$kind, "trekker")) {
    payload <- tryCatch(object@misc$trekker, error = function(error) NULL)
    required <- c("barcodes", "x", "y", "ux", "uy")
    lengths <- vapply(
      required,
      function(name) {
        length(payload[[name]] %||% NULL)
      },
      integer(1)
    )
    valid <- is.list(payload) &&
      length(unique(lengths)) == 1L &&
      lengths[[1L]] > 0L &&
      !anyNA(payload$barcodes) &&
      all(nzchar(as.character(payload$barcodes))) &&
      all(vapply(
        c("x", "y", "ux", "uy"),
        function(name) {
          values <- payload[[name]]
          is.numeric(values) &&
            !is.object(values) &&
            !anyNA(values) &&
            all(is.finite(values))
        },
        logical(1)
      ))
    if (!valid) {
      return(.builder_alignment_unavailable(
        sections,
        "Trekker does not contain a valid paired physical projection."
      ))
    }
    groups <- as.character(payload$clusters %||% rep("cells", lengths[[1L]]))
    if (length(groups) != lengths[[1L]]) {
      groups <- rep("cells", lengths[[1L]])
    }
    ## Trekker carries its own cluster vector for backwards compatibility, but
    ## alignment colours follow the Viewer Group selected in Core whenever
    ## that metadata is available for the mapped cells.
    if (!is.null(group) && group %in% colnames(object@meta.data)) {
      metadata_rows <- match(
        as.character(payload$barcodes),
        rownames(object@meta.data)
      )
      if (!anyNA(metadata_rows)) {
        groups <- as.character(object@meta.data[[group]][metadata_rows])
      }
    }
    groups[is.na(groups) | !nzchar(groups)] <- "N/A"
    transcriptome_full <- data.frame(
      cell_barcode = as.character(payload$barcodes),
      x = as.numeric(payload$ux),
      y = as.numeric(payload$uy),
      group = groups,
      stringsAsFactors = FALSE
    )
    spatial_full <- data.frame(
      cell_barcode = as.character(payload$barcodes),
      x = as.numeric(payload$x),
      y = as.numeric(payload$y),
      group = groups,
      stringsAsFactors = FALSE
    )
    keep <- .builder_alignment_sample(nrow(spatial_full), max_cells)
    return(list(
      available = TRUE,
      message = NULL,
      sections = sections,
      section = section,
      projection_name = "Trekker UMAP",
      transcriptome = transcriptome_full[keep, , drop = FALSE],
      spatial = spatial_full[keep, , drop = FALSE],
      bounds = .builder_alignment_bounds(spatial_full),
      coordinate_frame = .builder_alignment_bounds(spatial_full),
      roi_bounds = list(),
      roi = list(field = NULL, values = character(), selected = ""),
      total_cells = nrow(spatial_full),
      capped = nrow(spatial_full) > length(keep)
    ))
  }

  reduction <- builder_alignment_projection(
    setdiff(
      tryCatch(names(object@reductions), error = function(error) character()),
      if (identical(section$kind, "spatial_reduction")) {
        section$source_id
      } else {
        character()
      }
    ),
    default_projection
  )
  ## The workbench draws physical space only; the projection supplies the
  ## cell identities and Viewer Group colours. An object without any
  ## reduction (an unclustered Xenium section) takes both from its metadata.
  transcriptome_full <- if (is.null(reduction)) {
    .builder_alignment_group_frame(object, group)
  } else {
    builder_preview_frame(
      object,
      reduction,
      group,
      max_cells = .Machine$integer.max
    )
  }
  assay <- assay %||%
    tryCatch(
      SeuratObject::DefaultAssay(object),
      error = function(error) NULL
    )
  expression_cohort <- tryCatch(
    list(cells = builder_alignment_layer_cells(object, assay, layer)),
    error = function(error) list(error = conditionMessage(error))
  )
  expression_cells <- expression_cohort$cells
  if (
    is.null(expression_cells) ||
      !is.character(expression_cells) ||
      !length(expression_cells) ||
      anyNA(expression_cells) ||
      any(!nzchar(expression_cells))
  ) {
    return(.builder_alignment_unavailable(
      sections,
      expression_cohort$error %||%
        "The selected assay and layer do not provide a safe expression cohort."
    ))
  }
  physical <- if (identical(section$kind, "spatial_reduction")) {
    tryCatch(
      builder_preview_frame(
        object,
        section$source_id,
        max_cells = .Machine$integer.max
      ),
      error = function(error) NULL
    )
  } else {
    tryCatch(
      builder_spatial_contract(
        object,
        cells = expression_cells,
        image = section$source_id
      )$coordinates,
      error = function(error) NULL
    )
  }
  if (!is.null(physical)) {
    physical <- physical[
      physical$cell_barcode %in% expression_cells,
      c("cell_barcode", "x", "y"),
      drop = FALSE
    ]
    if (nrow(physical) && !is.null(base_coordinate_transform)) {
      physical <- .spx_apply_coordinate_transform(
        physical,
        base_coordinate_transform
      )
    }
  }
  if (is.null(transcriptome_full) || is.null(physical) || !nrow(physical)) {
    return(.builder_alignment_unavailable(
      sections,
      "The selected section has no safe paired spatial coordinates."
    ))
  }
  common <- intersect(
    transcriptome_full$cell_barcode,
    physical$cell_barcode
  )
  if (!length(common)) {
    return(.builder_alignment_unavailable(
      sections,
      "The transcriptome and spatial views share no cell identities."
    ))
  }
  roi_field <- section$annotations$roi$field %||% NULL
  roi_values <- character()
  roi_bounds <- list()
  roi_by_cell <- stats::setNames(
    rep(NA_character_, length(common)),
    common
  )
  if (!is.null(roi_field) && roi_field %in% colnames(object@meta.data)) {
    rows <- match(common, rownames(object@meta.data))
    roi_by_cell <- as.character(object@meta.data[[roi_field]][rows])
    roi_by_cell[is.na(roi_by_cell) | !nzchar(roi_by_cell)] <- NA_character_
    names(roi_by_cell) <- common
    roi_values <- unique(unname(roi_by_cell[!is.na(roi_by_cell)]))
    roi_bounds <- stats::setNames(
      lapply(roi_values, function(value) {
        cells <- names(roi_by_cell)[
          !is.na(roi_by_cell) & roi_by_cell == value
        ]
        .builder_alignment_bounds(physical[
          match(cells, physical$cell_barcode),
          c("x", "y"),
          drop = FALSE
        ])
      }),
      roi_values
    )
    if (nzchar(roi)) {
      if (!roi %in% roi_values) {
        return(.builder_alignment_unavailable(
          sections,
          paste0("ROI `", roi, "` is not available in this spatial section.")
        ))
      }
      common <- common[!is.na(roi_by_cell[common]) & roi_by_cell[common] == roi]
    }
  } else {
    roi <- ""
  }
  transcriptome_full <- transcriptome_full[
    match(common, transcriptome_full$cell_barcode),
    c("cell_barcode", "x", "y", "group"),
    drop = FALSE
  ]
  spatial_full <- physical[
    match(common, physical$cell_barcode),
    c("cell_barcode", "x", "y"),
    drop = FALSE
  ]
  spatial_full$group <- transcriptome_full$group
  spatial_full$roi <- unname(roi_by_cell[common])
  spatial_full$roi[is.na(spatial_full$roi)] <- ""
  coordinate_frame <- .builder_alignment_bounds(spatial_full)
  keep <- .builder_alignment_sample(nrow(spatial_full), max_cells)
  list(
    available = TRUE,
    message = NULL,
    sections = sections,
    section = section,
    projection_name = reduction,
    transcriptome = if (!is.null(reduction)) {
      transcriptome_full[keep, , drop = FALSE]
    },
    spatial = spatial_full[keep, , drop = FALSE],
    bounds = .builder_alignment_bounds(spatial_full),
    coordinate_frame = coordinate_frame,
    roi_bounds = roi_bounds,
    coordinate_transform = NULL,
    roi = list(field = roi_field, values = roi_values, selected = roi),
    total_cells = nrow(spatial_full),
    capped = nrow(spatial_full) > length(keep)
  )
}

builder_spatial_canvas_cache_sources <- function(scene, known = character()) {
  known <- unique(as.character(known))
  cache <- function(image) {
    if (is.null(image) || is.null(image$uri) || is.null(image$sourceKey)) {
      return(image)
    }
    key <- as.character(image$sourceKey)[[1L]]
    if (key %in% known) {
      image$uri <- NULL
    } else {
      known <<- c(known, key)
    }
    image
  }
  scene$image <- cache(scene$image)
  scene$roiImages <- lapply(
    scene$roiImages,
    function(images) lapply(images, cache)
  )
  list(scene = scene, known = known)
}

## The polygons stored for the section on screen, as the canvas draws them.
.builder_canvas_regions <- function(region_subset, section) {
  polygons <- region_subset$sections[[section %||% ""]]$polygons %||% list()
  lapply(unname(polygons), function(polygon) {
    list(x = I(polygon$x), y = I(polygon$y))
  })
}

## What the stored regions keep: this section and the whole dataset.
.builder_canvas_region_summary <- function(region_subset, section) {
  if (!length(region_subset$sections %||% list())) {
    return(NULL)
  }
  resolved <- region_subset$resolved
  counts <- resolved$sections[[section %||% ""]]
  list(
    kept = resolved$kept,
    total = resolved$total,
    sectionKept = counts$kept %||% NULL,
    sectionTotal = counts$total %||% NULL
  )
}

builder_spatial_canvas_scene <- function(
  preview,
  colors,
  record = NULL,
  point_appearance = NULL,
  coordinate_transform = NULL,
  roi_point_appearance = list(),
  roi_coordinate_transforms = list(),
  roi_images = list(),
  layout = "overlay",
  active_roi = NULL,
  identity,
  generation,
  reset_token = 0L,
  cell_percentage = 100,
  dataset = NULL,
  snapshot_identity = NULL,
  section = NULL,
  region_subset = list()
) {
  if (!isTRUE(preview$available)) {
    return(list(
      available = FALSE,
      message = preview$message %||% "Spatial preview is unavailable.",
      viewKey = identity,
      dataset = dataset,
      snapshotIdentity = snapshot_identity,
      section = section,
      generation = generation,
      resetToken = reset_token
    ))
  }
  points <- preview$spatial
  levels <- unique(as.character(points$group))
  palette <- builder_level_colors(levels)
  shared <- intersect(levels, names(colors %||% character()))
  palette[shared] <- colors[shared]
  counts <- table(points$group)
  roi_images <- lapply(roi_images, function(records) {
    records <- records %||% list()
    Filter(
      Negate(is.null),
      lapply(names(records), function(key) {
        image <- builder_alignment_normalize(records[[key]])
        if (is.null(image)) {
          return(NULL)
        }
        list(
          id = key,
          sourceKey = image$source_content_md5 %||%
            paste0(identity, "::roi::", key),
          uri = image$source_uri %||% image$uri,
          baseBounds = image$base_bounds,
          controls = .builder_alignment_parameters(image),
          active = isTRUE(records[[key]]$active)
        )
      })
    )
  })
  list(
    available = TRUE,
    viewKey = identity,
    dataset = dataset,
    snapshotIdentity = snapshot_identity,
    section = section,
    generation = generation,
    resetToken = reset_token,
    capped = isTRUE(preview$capped),
    regions = .builder_canvas_regions(region_subset, section),
    regionSummary = .builder_canvas_region_summary(region_subset, section),
    layout = layout,
    activeRoi = active_roi,
    roiBounds = preview$roi_bounds %||% list(),
    roiPointAppearance = roi_point_appearance,
    roiCoordinateTransforms = roi_coordinate_transforms,
    roiImages = roi_images,
    points = list(
      x = unname(as.numeric(points$x)),
      y = unname(as.numeric(points$y)),
      barcode = as.character(points$cell_barcode),
      group = as.character(points$group),
      roi = as.character(points$roi %||% rep("", nrow(points))),
      color = unname(palette[as.character(points$group)]),
      count = unname(as.integer(counts[as.character(points$group)]))
    ),
    bounds = preview$coordinate_frame %||% preview$bounds,
    image = if (is.null(record)) {
      NULL
    } else {
      list(
        sourceKey = record$source_content_md5 %||%
          paste0(identity, "::active"),
        uri = record$source_uri %||% record$uri,
        baseBounds = record$base_bounds
      )
    },
    controls = utils::modifyList(
      list(
        coordinateRotation = coordinate_transform$rotation_degrees %||% 0,
        coordinateScale = coordinate_transform$scale %||% 1,
        cell_percentage = as.numeric(cell_percentage)
      ),
      as.list(
        if (is.null(record)) {
          utils::modifyList(
            builder_alignment_defaults(),
            point_appearance %||% list()
          )
        } else {
          .builder_alignment_parameters(record)
        }
      )
    )
  )
}

#' The points to draw: three short columns, whatever the object's size.
#'
#' This runs in the worker process, so what crosses back to the page is a
#' data.frame of at most `max_cells` rows rather than anything holding a
#' reference to the object.
#'
#' @return A data.frame with x, y, group -- or `NULL` when there is nothing
#'   to draw.
builder_preview_frame <- function(
  object,
  reduction,
  group = NULL,
  max_cells = BUILDER_PREVIEW_MAX,
  .cells = NULL,
  .metadata_match = NULL
) {
  if (is.null(reduction) || !nzchar(reduction)) {
    return(NULL)
  }
  if (!reduction %in% names(object@reductions)) {
    return(NULL)
  }
  emb <- SeuratObject::Embeddings(object[[reduction]])
  if (is.null(emb) || ncol(emb) < 2) {
    return(NULL)
  }
  cells <- if (is.null(.cells)) SeuratObject::Cells(object) else .cells
  embedding_match <- builder_match_cells(
    rownames(emb),
    cells,
    mode = "exact"
  )
  metadata_match <- if (is.null(.metadata_match)) {
    builder_match_cells(
      rownames(object@meta.data),
      cells,
      mode = "exact"
    )
  } else {
    .metadata_match
  }
  assert_preview_identity <- function(match, component) {
    if (isTRUE(match$valid)) {
      return(invisible(match))
    }
    if (length(match$duplicates) || length(match$expected_duplicates)) {
      stop(
        component,
        " preview identity contains duplicate cell barcodes.",
        call. = FALSE
      )
    }
    if (length(match$blanks) || length(match$expected_blanks)) {
      stop(
        component,
        " preview identity contains blank cell barcodes.",
        call. = FALSE
      )
    }
    stop(
      component,
      " preview identity does not match the dataset.",
      call. = FALSE
    )
  }
  assert_preview_identity(embedding_match, "Projection")
  assert_preview_identity(metadata_match, "Metadata")

  ## Deterministic downsampling: the same object always previews the same way,
  ## so a difference on screen means a difference in the data. Sample indices
  ## first so we only slice the bounded subset of two embedding columns and one
  ## metadata column instead of copying the full matrix and meta.data.
  n_cells <- length(cells)
  keep <- if (n_cells > max_cells) {
    .builder_spread_sample(n_cells, max_cells)
  } else {
    seq_len(n_cells)
  }
  emb_index <- embedding_match$reorder_index[keep]

  df <- data.frame(
    cell_barcode = cells[keep],
    x = as.numeric(emb[emb_index, 1L]),
    y = as.numeric(emb[emb_index, 2L]),
    stringsAsFactors = FALSE
  )
  if (!is.null(group) && group %in% colnames(object@meta.data)) {
    meta_index <- metadata_match$reorder_index[keep]
    df$group <- as.character(object@meta.data[[group]][meta_index])
    df$group[is.na(df$group)] <- "N/A"
  } else {
    df$group <- "cells"
  }

  if (n_cells > max_cells) {
    ## Same row names as subsetting the full frame, as the preview did before.
    row.names(df) <- keep
  }
  attr(df, "reduction") <- reduction
  attr(df, "capped") <- n_cells > max_cells
  df
}

#' Build every projection thumbnail in one bounded worker pass.
#'
#' Only the existing two-dimensional embeddings and one metadata column are
#' touched. Expression assays are deliberately outside this contract.
builder_projection_preview_catalog <- function(
  object,
  projections,
  group = NULL,
  max_cells = BUILDER_PREVIEW_MAX
) {
  projections <- unique(as.character(projections %||% character()))
  projections <- projections[
    !is.na(projections) &
      nzchar(projections) &
      projections %in% names(object@reductions)
  ]
  if (!length(projections)) {
    return(list())
  }
  max_cells <- suppressWarnings(as.integer(max_cells))
  if (is.na(max_cells) || max_cells < 1L) {
    max_cells <- BUILDER_PREVIEW_MAX
  }
  cells <- SeuratObject::Cells(object)
  metadata_match <- builder_match_cells(
    rownames(object@meta.data),
    cells,
    mode = "exact"
  )
  previews <- lapply(projections, function(projection) {
    builder_preview_frame(
      object,
      reduction = projection,
      group = group,
      max_cells = max_cells,
      .cells = cells,
      .metadata_match = metadata_match
    )
  })
  names(previews) <- projections
  Filter(Negate(is.null), previews)
}

.builder_trajectory_preview_key <- function(method, name) {
  paste0(method, "::", name)
}

#' Build bounded trajectory thumbnails without consulting expression assays.
builder_trajectory_preview_catalog <- function(
  object,
  trajectories,
  max_cells = BUILDER_PREVIEW_MAX,
  max_edges = 250L
) {
  if (!is.list(trajectories) || !length(trajectories)) {
    return(list())
  }
  source <- tryCatch(object@misc$trajectories, error = function(error) NULL)
  if (!is.list(source) || !length(source)) {
    return(list())
  }
  max_cells <- suppressWarnings(as.integer(max_cells))
  max_edges <- suppressWarnings(as.integer(max_edges))
  if (is.na(max_cells) || max_cells < 1L) {
    max_cells <- BUILDER_PREVIEW_MAX
  }
  if (is.na(max_edges) || max_edges < 1L) {
    max_edges <- 250L
  }

  previews <- list()
  for (method in intersect(names(trajectories), names(source))) {
    names_for_method <- unique(as.character(
      trajectories[[method]] %||% character()
    ))
    available <- source[[method]]
    if (!is.list(available)) {
      next
    }
    for (name in intersect(names_for_method, names(available))) {
      payload <- available[[name]]
      if (!is.list(payload)) {
        next
      }
      meta <- payload$meta
      edges <- payload$edges
      if (
        !is.data.frame(meta) ||
          !all(c("DR_1", "DR_2", "pseudotime", "state") %in% names(meta))
      ) {
        next
      }
      x <- suppressWarnings(as.numeric(meta$DR_1))
      y <- suppressWarnings(as.numeric(meta$DR_2))
      pseudotime <- suppressWarnings(as.numeric(meta$pseudotime))
      cells <- rownames(meta)
      valid <- is.finite(x) &
        is.finite(y) &
        is.finite(pseudotime) &
        !is.na(cells) &
        nzchar(cells)
      if (!any(valid)) {
        next
      }
      points <- data.frame(
        cell_barcode = cells[valid],
        x = x[valid],
        y = y[valid],
        group = as.character(meta$state[valid]),
        pseudotime = pseudotime[valid],
        stringsAsFactors = FALSE
      )
      points$group[is.na(points$group) | !nzchar(points$group)] <- "N/A"
      keep <- .builder_alignment_sample(nrow(points), max_cells)
      points <- points[keep, , drop = FALSE]

      edge_frame <- data.frame(
        x = numeric(),
        y = numeric(),
        xend = numeric(),
        yend = numeric()
      )
      edge_columns <- c(
        "source_dim_1",
        "source_dim_2",
        "target_dim_1",
        "target_dim_2"
      )
      if (is.data.frame(edges) && all(edge_columns %in% names(edges))) {
        edge_frame <- data.frame(
          x = suppressWarnings(as.numeric(edges$source_dim_1)),
          y = suppressWarnings(as.numeric(edges$source_dim_2)),
          xend = suppressWarnings(as.numeric(edges$target_dim_1)),
          yend = suppressWarnings(as.numeric(edges$target_dim_2))
        )
        edge_frame <- edge_frame[
          apply(is.finite(as.matrix(edge_frame)), 1L, all),
          ,
          drop = FALSE
        ]
        if (nrow(edge_frame) > max_edges) {
          edge_frame <- edge_frame[
            .builder_spread_sample(nrow(edge_frame), max_edges),
            ,
            drop = FALSE
          ]
        }
      }
      previews[[.builder_trajectory_preview_key(method, name)]] <- list(
        points = points,
        edges = edge_frame
      )
    }
  }
  previews
}

#' The Viewer's own default qualitative palette (Flat UI Colors, Dutch then
#' Spanish: `default_colorset_base` in `inst/viewer/color_setup.R`), so the
#' preview and the colours baked into the built CRB are the ones the Viewer
#' draws for a data set that carries none. A test keeps the two in step.
builder_viewer_colorset <- function() {
  c(
    "#FFC312",
    "#C4E538",
    "#12CBC4",
    "#FDA7DF",
    "#ED4C67",
    "#F79F1F",
    "#A3CB38",
    "#1289A7",
    "#D980FA",
    "#B53471",
    "#EE5A24",
    "#009432",
    "#0652DD",
    "#9980FA",
    "#833471",
    "#EA2027",
    "#006266",
    "#1B1464",
    "#5758BB",
    "#6F1E51",
    "#40407A",
    "#706FD3",
    "#F7F1E3",
    "#34ACE0",
    "#33D9B2",
    "#2C2C54",
    "#474787",
    "#AAA69D",
    "#227093",
    "#218C74",
    "#FF5252",
    "#FF793F",
    "#D1CCC0",
    "#FFB142",
    "#FFDA79",
    "#B33939",
    "#CD6133",
    "#84817A",
    "#CC8E35",
    "#CCAE62"
  )
}

builder_preview_palette <- function(n) {
  toupper(CerebroNexus:::.cerebroExtendPalette(
    builder_viewer_colorset(),
    max(1L, n)
  ))
}


## HTML escaping and the thousands-separated counts shared by the colour picker
## (ui/core_stage/groups.R) and the alignment legend below.
builder_esc_attr <- function(x) {
  htmltools::htmlEscape(as.character(x), attribute = TRUE)
}
builder_esc_text <- function(x) {
  htmltools::htmlEscape(as.character(x), attribute = FALSE)
}
builder_count_text <- function(counts) {
  builder_esc_text(trimws(format(
    unname(as.numeric(counts)),
    big.mark = ",",
    scientific = FALSE
  )))
}

#' One bounded legend shared by both alignment plots.
builder_alignment_legend_ui <- function(frame, colors = NULL) {
  if (is.null(frame) || !nrow(frame)) {
    return(NULL)
  }
  counts <- sort(table(as.character(frame$group)), decreasing = TRUE)
  levels <- names(counts)
  palette <- builder_level_colors(levels)
  if (length(colors)) {
    shared <- intersect(levels, names(colors))
    palette[shared] <- colors[shared]
  }
  esc_attr <- builder_esc_attr
  esc_text <- builder_esc_text
  count_text <- builder_count_text(counts)
  htmltools::tags$div(
    class = "spatial-alignment-legend",
    role = "list",
    htmltools::HTML(paste0(
      '<span class="spatial-alignment-legend-item" role="listitem">',
      '<i class="spatial-alignment-legend-swatch" style="background:',
      esc_attr(unname(palette[levels])),
      '"></i><span>',
      esc_text(levels),
      "</span><small>",
      count_text,
      "</small></span>",
      collapse = ""
    ))
  )
}

## ---------------------------------------------------------------------------
## Palettes
## ---------------------------------------------------------------------------

#' A palette with fixed colours. Past them it is extended, not stretched: its
#' own colours stay, and each further level gets a generated colour as far as
#' it can be from all the others (`.cerebroExtendPalette()`, shared with the
#' Viewer), so every palette has a colour for any number of levels.
builder_palette <- function(id, label, base, note, cvd = FALSE) {
  force(base)
  list(
    id = id,
    label = label,
    cvd = cvd,
    note = note,
    colors = function(n) {
      toupper(CerebroNexus:::.cerebroExtendPalette(base, max(1L, n)))
    }
  )
}

#' The palettes on offer, in the order of the select.
#'
#' `dataset` takes the colours the data set brought for a Group (see
#' `builder_level_colors()`); it is on offer only for a data set that brought
#' some, and is then the default. `cerebro` is the Viewer's own, so "leave it
#' alone" is the default otherwise and the preview matches what the app will
#' draw. `distinct` starts from cols25, which keeps more levels apart than
#' Cerebro default. The rest exist because a lab usually has a convention to
#' match, or needs colours readable with a colour vision deficiency.
builder_palettes <- function() {
  list(
    c(
      builder_palette(
        "dataset",
        "From the data set",
        builder_viewer_colorset(),
        "The colours the data set brought; generated ones for a level without one"
      ),
      list(dataset = TRUE)
    ),
    builder_palette(
      "cerebro",
      "Cerebro default",
      builder_viewer_colorset(),
      "The Viewer's built-in palette"
    ),
    builder_palette(
      "distinct",
      "Many distinct colours",
      builder_distinct_seed(),
      "Cols25, then generated colours kept well apart, for any number of levels"
    ),
    list(
      id = "hue",
      label = "Seurat / ggplot2 default",
      cvd = FALSE,
      note = "Evenly spaced hues, as DimPlot() and ggplot2 draw a discrete colour scale",
      colors = function(n) {
        n <- max(1L, as.integer(n))
        grDevices::hcl(
          h = seq(15, 375, length.out = n + 1L)[seq_len(n)],
          c = 100,
          l = 65
        )
      }
    ),
    builder_palette(
      "okabe_ito",
      "Okabe–Ito",
      c(
        "#E69F00",
        "#56B4E9",
        "#009E73",
        "#F0E442",
        "#0072B2",
        "#D55E00",
        "#CC79A7",
        "#000000"
      ),
      "Designed for red–green colour-vision deficiency; only its first 8 colours are",
      cvd = TRUE
    )
  )
}

#' `pals::cols25()` (pals 1.10, MIT), copied here so the Builder needs no extra
#' package (checked identical to pals 1.10): the colours "Many distinct colours"
#' starts from, so a Group of up to 25 levels gets a hand-tuned palette.
builder_distinct_seed <- function() {
  c(
    "#1F78C8",
    "#FF0000",
    "#33A02C",
    "#6A33C2",
    "#FF7F00",
    "#565656",
    "#FFD700",
    "#A6CEE3",
    "#FB6496",
    "#B2DF8A",
    "#CAB2D6",
    "#FDBF6F",
    "#999999",
    "#EEE685",
    "#C8308C",
    "#FF83FA",
    "#C814FA",
    "#0000FF",
    "#36648B",
    "#00E2E5",
    "#00FF00",
    "#778B00",
    "#BEBE00",
    "#8B3B00",
    "#A52A3C"
  )
}

#' The text of a palette in the select.
builder_palette_option_label <- function(palette) {
  if (isTRUE(palette$cvd)) {
    return(sprintf("%s (colour-vision friendly)", palette$label))
  }
  palette$label
}

#' The choices of the Palette select: always the same list in the same order,
#' with "From the data set" only for a data set that brought colours.
builder_palette_choices <- function(
  palettes = builder_palettes(),
  has_dataset = FALSE
) {
  if (!isTRUE(has_dataset)) {
    palettes <- Filter(function(p) !isTRUE(p$dataset), palettes)
  }
  stats::setNames(
    vapply(palettes, function(p) p$id, character(1)),
    vapply(palettes, builder_palette_option_label, character(1))
  )
}

builder_normalize_hex_color <- function(value) {
  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !grepl("^#[0-9A-Fa-f]{6}$", value)
  ) {
    return(NULL)
  }
  toupper(value)
}

builder_group_level_label <- function(level) {
  if (identical(as.character(level), "N/A")) "Missing" else as.character(level)
}

builder_settings_color_overrides <- function(settings) {
  normalize_group <- function(values) {
    if (!is.atomic(values) || is.null(names(values))) {
      return(stats::setNames(character(), character()))
    }
    normalized <- lapply(as.character(values), builder_normalize_hex_color)
    valid <- !vapply(normalized, is.null, logical(1)) & nzchar(names(values))
    stats::setNames(
      unlist(normalized[valid], use.names = FALSE),
      names(values)[valid]
    )
  }
  legacy <- settings$colors %||% list()
  previous <- settings$color_overrides %||% list()
  canonical <- settings$group_color_overrides %||% list()
  groups <- unique(c(names(legacy), names(previous), names(canonical)))
  out <- list()
  for (group in groups) {
    source <- if (group %in% names(canonical)) {
      canonical[[group]]
    } else if (group %in% names(previous)) {
      previous[[group]]
    } else {
      legacy[[group]]
    }
    normalized <- normalize_group(source)
    if (length(normalized)) {
      out[[group]] <- normalized
    }
  }
  out
}

builder_update_color_override <- function(overrides, group, level, value) {
  normalized <- builder_normalize_hex_color(value)
  if (
    is.null(normalized) ||
      !is.character(group) ||
      length(group) != 1L ||
      is.na(group) ||
      !nzchar(group) ||
      !is.character(level) ||
      length(level) != 1L ||
      is.na(level) ||
      !nzchar(level)
  ) {
    return(overrides %||% list())
  }
  next_overrides <- overrides %||% list()
  group_overrides <- next_overrides[[group]] %||%
    stats::setNames(character(), character())
  group_overrides[[level]] <- normalized
  next_overrides[[group]] <- group_overrides
  next_overrides
}

builder_reset_color_overrides <- function(overrides, group) {
  next_overrides <- overrides %||% list()
  if (
    is.character(group) &&
      length(group) == 1L &&
      !is.na(group) &&
      nzchar(group)
  ) {
    next_overrides[[group]] <- NULL
  }
  next_overrides
}

#' A level -> hex vector for one grouping variable.
#'
#' `overrides` are the swatches the user has actually touched; everything else
#' comes from the chosen palette, so switching palette does not throw away a
#' hand-picked colour. With the `dataset` palette, a level that has a colour in
#' `dataset_colors` (what the data set brought for this Group) takes it; the
#' others get generated colours kept apart from those, or Cerebro default when
#' the data set brought none for this Group. An unknown palette is Cerebro
#' default.
builder_level_colors <- function(
  levels,
  palette_id = "cerebro",
  overrides = NULL,
  dataset_colors = NULL
) {
  if (!length(levels)) {
    return(character())
  }
  palettes <- builder_palettes()
  pal <- Filter(function(p) identical(p$id, palette_id), palettes)
  if (!length(pal)) {
    pal <- Filter(function(p) identical(p$id, "cerebro"), palettes)
  }
  out <- toupper(pal[[1L]]$colors(length(levels)))
  names(out) <- levels
  apply_colors <- function(out, colors) {
    shared <- intersect(levels, names(colors))
    if (length(shared)) {
      normalized <- lapply(colors[shared], builder_normalize_hex_color)
      valid <- !vapply(normalized, is.null, logical(1))
      if (any(valid)) {
        out[shared[valid]] <- unlist(normalized[valid], use.names = FALSE)
      }
    }
    out
  }
  if (isTRUE(pal[[1L]]$dataset) && length(dataset_colors)) {
    given <- apply_colors(
      stats::setNames(rep(NA_character_, length(levels)), levels),
      dataset_colors
    )
    given <- given[!is.na(given)]
    missing <- setdiff(levels, names(given))
    if (length(given)) {
      ## Levels the data set has no colour for get generated ones, kept apart
      ## from the colours it brought rather than repeating one of them.
      out[names(given)] <- given
      if (length(missing)) {
        extended <- CerebroNexus:::.cerebroExtendPalette(
          unname(given),
          length(given) + length(missing)
        )
        out[missing] <- toupper(extended[-seq_along(given)])
      }
    }
  }
  ## The viewer forces N/A to grey; matching it keeps the preview honest.
  if ("N/A" %in% levels) {
    out[["N/A"]] <- "#898989"
  }
  if (length(overrides)) {
    out <- apply_colors(out, overrides)
  }
  out
}

# Resolve the polygon on the full section, never the canvas sample.
builder_crop_region <- function(snapshot, section, polygons, path) {
  object <- builder_open_snapshot(snapshot)
  if (!is.null(object@misc$.cerebro_deferred_h5ad)) {
    stop("Cropping requires a materialized spatial dataset.")
  }
  points <- builder_region_section_coordinates(object, section)
  if (is.null(points)) stop("The selected section is unavailable.")
  keep <- unique(unlist(lapply(polygons, function(p) builder_polygon_contains(points, p$x, p$y))))
  cells <- intersect(colnames(object), points$cell_barcode[keep])
  if (!length(cells)) stop("No cells in this polygon. Adjust the vertices.")
  cropped <- object[, cells]
  stopifnot(identical(colnames(cropped), cells))
  cropped@misc$builder_polygon <- list(section = section, polygons = polygons)
  saveRDS(cropped, path, compress = FALSE)
  length(cells)
}

builder_polygon_contains <- function(points, x, y) {
  inside <- edge <- rep(FALSE, nrow(points))
  j <- length(x)
  for (i in seq_along(x)) {
    dx <- x[j] - x[i]
    dy <- y[j] - y[i]
    cross <- (points$x - x[i]) * dy - (points$y - y[i]) * dx
    edge <- edge | (cross == 0 &
      points$x >= min(x[i], x[j]) & points$x <= max(x[i], x[j]) &
      points$y >= min(y[i], y[j]) & points$y <= max(y[i], y[j]))
    hit <- (points$y > y[i]) != (points$y > y[j])
    inside <- xor(inside, hit & if (dy > 0) cross < 0 else cross > 0)
    j <- i
  }
  which(inside | edge)
}
