##----------------------------------------------------------------------------##
## Barcode identity, normalized spatial coordinates, and image normalization.
##
## These contracts are pure and are sourced before every Builder consumer.
## Coordinates are matched by barcode before their row order can affect a
## preview or export, and every supported raster becomes RGBA exactly once.
##----------------------------------------------------------------------------##

.builder_match_ids <- function(ids) {
  if (is.null(ids)) {
    return(character())
  }
  as.character(ids)
}

#' Match one cell-associated component to canonical dataset barcodes.
#'
#' Exact matches require the complete dataset identity. Spatial matches may be
#' a subset and may report rows outside the dataset, but only dataset rows are
#' returned in `matched_ids` and `input_index`.
builder_match_cells <- function(ids, expected, mode = c("exact", "subset")) {
  mode <- match.arg(mode)
  ids <- .builder_match_ids(ids)
  expected <- .builder_match_ids(expected)

  if (
    length(ids) > 0L &&
      identical(ids, expected) &&
      !anyNA(ids) &&
      all(nzchar(ids)) &&
      !anyDuplicated(ids)
  ) {
    index <- seq_along(ids)
    return(list(
      ids = ids,
      expected = expected,
      count = length(ids),
      valid = TRUE,
      relation = "full",
      duplicates = character(),
      expected_duplicates = character(),
      blanks = character(),
      expected_blanks = character(),
      missing = character(),
      extra = character(),
      order_matches = TRUE,
      coverage = 1,
      canonical_ids = expected,
      reorder_index = index,
      matched_ids = expected,
      input_index = index
    ))
  }

  blank <- is.na(ids) | !nzchar(ids)
  expected_blank <- is.na(expected) | !nzchar(expected)
  usable <- ids[!blank]
  expected_usable <- expected[!expected_blank]
  duplicates <- unique(usable[duplicated(usable)])
  expected_duplicates <- unique(
    expected_usable[duplicated(expected_usable)]
  )
  ## Each id vector is de-duplicated and hashed once (at 1M cells every extra
  ## unique() or %in% costs about half a second).
  unique_usable <- unique(usable)
  unique_expected <- unique(expected_usable)
  in_usable <- unique_expected %in% unique_usable
  missing <- unique_expected[!in_usable]
  extra <- unique_usable[!unique_usable %in% unique_expected]
  matched_ids <- unique_expected[in_usable]
  input_index <- match(matched_ids, ids)
  denominator <- length(unique_expected)
  coverage <- if (!denominator) 1 else length(matched_ids) / denominator
  structurally_valid <- !any(blank) &&
    !any(expected_blank) &&
    !length(duplicates) &&
    !length(expected_duplicates)
  exact <- structurally_valid &&
    !length(missing) &&
    !length(extra) &&
    length(ids) == length(expected)
  subset <- structurally_valid && length(matched_ids) > 0L
  valid <- if (identical(mode, "exact")) exact else subset
  relation <- if (!valid) {
    "invalid"
  } else if (exact) {
    "full"
  } else {
    "partial"
  }

  list(
    ids = ids,
    expected = expected,
    count = length(ids),
    valid = valid,
    relation = relation,
    duplicates = duplicates,
    expected_duplicates = expected_duplicates,
    blanks = unique(ids[blank]),
    expected_blanks = unique(expected[expected_blank]),
    missing = missing,
    extra = extra,
    order_matches = identical(ids, expected),
    coverage = coverage,
    canonical_ids = expected,
    reorder_index = match(expected, ids),
    matched_ids = matched_ids,
    input_index = input_index
  )
}

.builder_spatial_abort <- function(message) {
  stop(message, call. = FALSE)
}

.builder_spatial_plain_list <- function(value) {
  is.list(value) && !is.object(value) && length(value) > 0L
}

builder_spatial_scene_layers <- function(object, id, kind) {
  layers <- "points"
  if (!identical(kind, "spatial")) {
    return(layers)
  }
  image <- tryCatch(object[[id]], error = function(error) NULL)
  slots <- if (isS4(image)) methods::slotNames(image) else character()
  slot_value <- function(name) {
    if (!name %in% slots) {
      return(NULL)
    }
    tryCatch(methods::slot(image, name), error = function(error) NULL)
  }

  raster <- slot_value("image")
  declared_raster <- tryCatch(
    object@misc[["cerebro_spatial_images"]][[id]],
    error = function(error) NULL
  )
  raster_dimensions <- tryCatch(dim(raster), error = function(error) NULL)
  if (
    length(raster_dimensions) >= 2L ||
      .builder_spatial_plain_list(declared_raster)
  ) {
    layers <- c(layers, "raster")
  }

  boundaries <- slot_value("boundaries")
  if (.builder_spatial_plain_list(boundaries)) {
    has_boundaries <- any(vapply(
      boundaries,
      function(boundary) {
        methods::is(boundary, "Segmentation") ||
          (!methods::is(boundary, "Centroids") && !is.null(boundary))
      },
      logical(1)
    ))
    if (has_boundaries) {
      layers <- c(layers, "boundaries")
    }
  }
  if (.builder_spatial_plain_list(slot_value("molecules"))) {
    layers <- c(layers, "molecules")
  }
  layers
}

.builder_spatial_sample_candidates <- c("sample", "sample_id", "orig.ident")
.builder_spatial_roi_candidates <- c(
  "sample_roi",
  "roi",
  "roi_id",
  "region_of_interest"
)

.builder_spatial_meta_row_index <- function(meta, cells) {
  candidates <- c(
    .builder_spatial_sample_candidates,
    .builder_spatial_roi_candidates
  )
  if (
    !is.data.frame(meta) ||
      !length(cells) ||
      !ncol(meta) ||
      !any(tolower(colnames(meta)) %in% candidates)
  ) {
    return(NULL)
  }
  keys <- if ("cell_barcode" %in% colnames(meta)) {
    as.character(meta[["cell_barcode"]])
  } else {
    rownames(meta)
  }
  match(cells, keys)
}

.builder_spatial_scene <- function(
  object,
  id,
  kind,
  cells,
  unit,
  label = id,
  .row_index = NULL
) {
  meta <- object@meta.data
  row_index <- if (is.null(.row_index)) {
    .builder_spatial_meta_row_index(meta, cells)
  } else {
    .row_index
  }
  annotations <- list(
    sample = builder_viewer_spatial_annotation(
      meta,
      cells,
      .builder_spatial_sample_candidates,
      .row_index = row_index
    ),
    roi = builder_viewer_spatial_annotation(
      meta,
      cells,
      .builder_spatial_roi_candidates,
      .row_index = row_index
    )
  )
  builder_viewer_spatial_scene(
    id = id,
    label = builder_viewer_spatial_scene_label(label, annotations),
    kind = kind,
    source_id = id,
    unit = unit,
    observations = list(
      kind = "cell_or_spot",
      count = as.integer(length(unique(cells)))
    ),
    annotations = annotations,
    layers = builder_spatial_scene_layers(object, id, kind)
  )
}

## The sections by themselves: id, kind, cells, unit and label.
.builder_spatial_section_specs <- function(object) {
  if (!isS4(object) || !methods::is(object, "Seurat")) {
    return(list())
  }
  image_names <- tryCatch(
    names(methods::slot(object, "images")),
    error = function(error) character()
  )
  image_names <- image_names[!is.na(image_names) & nzchar(image_names)]
  reduction_names <- tryCatch(
    names(methods::slot(object, "reductions")),
    error = function(error) character()
  )
  reduction_names <- reduction_names[
    tolower(reduction_names) == "spatial" &
      !reduction_names %in% image_names
  ]
  reduction_names <- Filter(
    function(name) {
      dimensions <- tryCatch(
        dim(SeuratObject::Embeddings(object[[name]])),
        error = function(error) NULL
      )
      length(dimensions) == 2L && dimensions[[2L]] >= 2L
    },
    reduction_names
  )

  specs <- list()
  for (name in reduction_names) {
    cells <- tryCatch(
      rownames(SeuratObject::Embeddings(object[[name]])),
      error = function(error) character()
    )
    specs[[length(specs) + 1L]] <- list(
      id = name,
      kind = "spatial_reduction",
      cells = cells,
      unit = "Spatial coordinate units",
      label = paste0(name, " (reduction)")
    )
  }
  for (name in image_names) {
    cells <- tryCatch(
      SeuratObject::Cells(object[[name]]),
      error = function(error) character()
    )
    specs[[length(specs) + 1L]] <- list(
      id = name,
      kind = "spatial",
      cells = cells,
      unit = "Spatial coordinate units",
      label = name
    )
  }

  trekker <- tryCatch(object@misc$trekker, error = function(error) NULL)
  has_trekker_coordinates <- is.list(trekker) &&
    length(trekker$barcodes %||% character()) > 0L &&
    length(trekker$x %||% numeric()) > 0L &&
    length(trekker$y %||% numeric()) > 0L
  if (has_trekker_coordinates) {
    specs[[length(specs) + 1L]] <- list(
      id = "trekker",
      kind = "trekker",
      cells = as.character(trekker$barcodes),
      unit = "Physical coordinate units",
      label = "Trekker physical space"
    )
  }

  specs
}

#' Sections that can participate in the Builder alignment workbench.
#'
#' Seurat image names remain the stable section identifiers used by the
#' existing CRB spatial payload. A two-dimensional reduction named `spatial`
#' is also a valid physical coordinate space even when the object has no image.
#' Trekker has one physical coordinate space and therefore receives one
#' explicit pseudo-section. This function never changes coordinates.
builder_spatial_alignment_sections <- function(object) {
  specs <- .builder_spatial_section_specs(object)
  if (!length(specs)) {
    return(list())
  }

  ## Hash metadata cell keys once across all sections instead of rebuilding the
  ## full hash table twice per section (e.g. 118x for 59 sections).
  row_indices <- vector("list", length(specs))
  lengths <- vapply(specs, function(s) length(s$cells), integer(1))
  all_cells <- if (sum(lengths) > 0L) {
    unlist(lapply(specs, `[[`, "cells"), use.names = FALSE)
  } else {
    character()
  }
  all_matched <- .builder_spatial_meta_row_index(object@meta.data, all_cells)
  if (!is.null(all_matched)) {
    offset <- 0L
    for (i in seq_along(specs)) {
      n_i <- lengths[[i]]
      if (n_i > 0L) {
        row_indices[[i]] <- all_matched[(offset + 1L):(offset + n_i)]
        offset <- offset + n_i
      }
    }
  }

  lapply(seq_along(specs), function(i) {
    spec <- specs[[i]]
    .builder_spatial_scene(
      object,
      spec$id,
      spec$kind,
      spec$cells,
      spec$unit,
      spec$label,
      .row_index = row_indices[[i]]
    )
  })
}

builder_profile_spatial_reductions <- function(profile) {
  reductions <- as.character(profile$reductions %||% character())
  reductions[
    !is.na(reductions) &
      nzchar(reductions) &
      tolower(reductions) == "spatial"
  ]
}

builder_spatial_section_is_spatial <- function(kind) {
  kind %in% c("spatial", "spatial_reduction")
}

#' Pick the transcriptome projection shown beside physical space.
#'
#' UMAP is the most familiar view and wins whenever present. Otherwise the
#' user's current projection is honoured, with PCA as the final honest fallback.
builder_alignment_projection <- function(reductions, current = NULL) {
  reductions <- as.character(reductions %||% character())
  reductions <- reductions[!is.na(reductions) & nzchar(reductions)]
  if (!length(reductions)) {
    return(NULL)
  }
  find_named <- function(name) {
    match <- which(tolower(reductions) == tolower(name))
    if (length(match)) reductions[[match[[1L]]]] else NULL
  }
  umap <- find_named("umap")
  if (!is.null(umap)) {
    return(umap)
  }
  current <- as.character(current %||% character())
  if (length(current) && !is.na(current[[1L]]) && nzchar(current[[1L]])) {
    selected <- find_named(current[[1L]])
    if (!is.null(selected)) {
      return(selected)
    }
  }
  find_named("pca")
}

.builder_spatial_assert_match <- function(match) {
  if (isTRUE(match$valid)) {
    return(invisible(match))
  }
  if (length(match$duplicates) || length(match$expected_duplicates)) {
    .builder_spatial_abort(
      "Spatial cell identity contains duplicate barcodes."
    )
  }
  if (length(match$blanks) || length(match$expected_blanks)) {
    .builder_spatial_abort("Spatial cell identity contains blank barcodes.")
  }
  .builder_spatial_abort(
    "Spatial cell identity has no valid dataset barcode overlap."
  )
}

#' Admit coordinate tables without dispatching container methods.
builder_spatial_coordinate_table <- function(data) {
  invalid <- function() {
    list(valid = FALSE, data = NULL)
  }
  if (isS4(data)) {
    return(invalid())
  }

  explicit_class <- attr(data, "class", exact = TRUE)
  if (identical(explicit_class, "data.frame")) {
    row_names <- attr(data, "row.names", exact = TRUE)
    column_names <- attr(data, "names", exact = TRUE)
    safe_row_names <- !isS4(row_names) &&
      !is.object(row_names) &&
      typeof(row_names) %in% c("integer", "character")
    safe_column_names <- is.character(column_names) &&
      !is.object(column_names)
    if (!safe_row_names || !safe_column_names) {
      return(invalid())
    }
    keep <- !is.na(column_names) & nzchar(column_names)
    data <- data[, keep, drop = FALSE]
    names(data) <- make.unique(names(data))
    return(list(valid = TRUE, data = data))
  }

  dimensions <- attr(data, "dim", exact = TRUE)
  unclassed_matrix <- is.null(explicit_class) &&
    !isS4(dimensions) &&
    !is.object(dimensions) &&
    typeof(dimensions) == "integer" &&
    length(dimensions) == 2L &&
    !anyNA(dimensions) &&
    all(dimensions >= 0L)
  if (!unclassed_matrix) {
    return(invalid())
  }

  converted <- tryCatch(
    base::as.data.frame.matrix(data, stringsAsFactors = FALSE),
    error = function(error) NULL
  )
  if (is.null(converted)) {
    return(invalid())
  }
  list(valid = TRUE, data = converted)
}

#' Read coordinate columns without dispatching methods on classed numerics.
builder_spatial_coordinate_values <- function(data, columns, rows = NULL) {
  coordinate_table <- builder_spatial_coordinate_table(data)
  data <- coordinate_table$data
  valid_table <- coordinate_table$valid &&
    is.character(columns) &&
    length(columns) == 2L &&
    all(columns %in% names(data))
  if (!valid_table) {
    return(list(
      valid = FALSE,
      finite = FALSE,
      values = matrix(numeric(), nrow = 0L, ncol = 0L)
    ))
  }
  coordinate_columns <- lapply(columns, function(column) {
    .subset2(data, column)
  })
  safe_columns <- vapply(
    coordinate_columns,
    function(column) {
      !is.object(column) &&
        !isS4(column) &&
        typeof(column) %in% c("integer", "double")
    },
    logical(1)
  )
  if (!all(safe_columns)) {
    return(list(
      valid = FALSE,
      finite = FALSE,
      values = matrix(numeric(), nrow = 0L, ncol = 0L)
    ))
  }

  values <- matrix(
    unlist(coordinate_columns, recursive = FALSE, use.names = FALSE),
    nrow = nrow(data),
    ncol = 2L
  )
  colnames(values) <- columns
  if (!is.null(rows)) {
    values <- values[rows, , drop = FALSE]
  }
  list(
    valid = TRUE,
    finite = !anyNA(values) && all(is.finite(values)),
    values = values
  )
}

.builder_spatial_image_table <- function(object, image, cells) {
  images <- tryCatch(names(object@images), error = function(error) character())
  if (!length(images)) {
    .builder_spatial_abort("The object contains no spatial images.")
  }
  if (is.null(image) || !length(image) || !image[[1L]] %in% images) {
    image <- images[[1L]]
  } else {
    image <- image[[1L]]
  }
  coordinates <- tryCatch(
    SeuratObject::GetTissueCoordinates(object[[image]]),
    error = function(error) NULL
  )
  coordinate_table <- builder_spatial_coordinate_table(coordinates)
  if (!coordinate_table$valid) {
    .builder_spatial_abort(paste0(
      "The spatial image has no safe coordinate table; coordinates require ",
      "an unclassed base matrix or exact base data frame."
    ))
  }
  coordinates <- coordinate_table$data

  row_barcodes <- rownames(coordinates)
  barcode_column <- .spx_find_barcode_column(coordinates, cells)
  column_barcodes <- if (is.null(barcode_column)) {
    NULL
  } else {
    .spx_contract_barcode_values(coordinates, barcode_column)
  }
  row_overlap <- sum(row_barcodes %in% cells, na.rm = TRUE)
  column_overlap <- if (is.null(column_barcodes)) {
    0L
  } else {
    sum(column_barcodes %in% cells, na.rm = TRUE)
  }
  barcodes <- if (!is.null(column_barcodes) && column_overlap >= row_overlap) {
    column_barcodes
  } else {
    row_barcodes
  }

  list(data = coordinates, barcodes = barcodes, image = image)
}

#' Normalize spatial coordinates once for previews and exports.
#'
#' Metadata coordinates require an explicit two-column selection. Coordinate
#' aliases are inferred only for Seurat image coordinate tables, using the
#' shared bundle-safe coordinate contract.
builder_spatial_contract <- function(
  data,
  cells = NULL,
  coord_cols = NULL,
  barcodes = NULL,
  source = c("metadata", "seurat_image"),
  image = NULL
) {
  is_seurat <- isS4(data) && methods::is(data, "Seurat")
  selected_image <- NULL
  if (is_seurat) {
    object <- data
    cells <- SeuratObject::Cells(object)
    use_image <- is.null(coord_cols) || !is.null(image)
    if (use_image) {
      extracted <- .builder_spatial_image_table(object, image, cells)
      data <- extracted$data
      barcodes <- extracted$barcodes
      selected_image <- extracted$image
      source <- "seurat_image"
    } else {
      data <- object@meta.data
      source <- "metadata"
    }
  } else {
    source <- match.arg(source)
  }

  coordinate_table <- builder_spatial_coordinate_table(data)
  if (!coordinate_table$valid) {
    .builder_spatial_abort(paste0(
      "Spatial coordinates require an unclassed base matrix or exact base ",
      "data frame."
    ))
  }
  data <- coordinate_table$data
  if (!nrow(data)) {
    .builder_spatial_abort("Spatial coordinates require a non-empty table.")
  }
  if (is.null(cells)) {
    .builder_spatial_abort("Spatial coordinates require dataset cell barcodes.")
  }
  if (is.null(barcodes)) {
    barcodes <- rownames(data)
  }
  if (length(barcodes) != nrow(data)) {
    .builder_spatial_abort(
      "Spatial cell identity does not align with coordinate rows."
    )
  }

  if (identical(source, "metadata") && is.null(coord_cols)) {
    .builder_spatial_abort(
      "Metadata spatial mapping requires explicit x and y columns."
    )
  }
  if (
    is.character(coord_cols) &&
      length(coord_cols) == 2L &&
      !anyNA(coord_cols) &&
      identical(coord_cols[[1L]], coord_cols[[2L]])
  ) {
    .builder_spatial_abort(
      "Spatial x and y coordinate columns must be distinct."
    )
  }
  coordinate_match <- .spx_find_coordinate_columns(
    data,
    coord_cols = coord_cols,
    hard_error = TRUE
  )
  if (is.null(coordinate_match)) {
    .builder_spatial_abort(
      "The spatial x and y coordinate columns were not recognized."
    )
  }
  coordinate_columns <- c(
    x = unname(coordinate_match$x),
    y = unname(coordinate_match$y)
  )
  match <- builder_match_cells(barcodes, cells, mode = "subset")
  .builder_spatial_assert_match(match)
  coordinate_values <- builder_spatial_coordinate_values(
    data,
    unname(coordinate_columns),
    rows = match$input_index
  )
  if (!coordinate_values$valid) {
    .builder_spatial_abort(paste0(
      "Spatial coordinates must use unclassed base integer or ",
      "base double values."
    ))
  }
  if (!coordinate_values$finite) {
    .builder_spatial_abort("Spatial coordinates must be numeric and finite.")
  }
  values <- coordinate_values$values

  normalized <- data.frame(
    cell_barcode = match$matched_ids,
    x = as.numeric(values[, 1L]),
    y = as.numeric(values[, 2L]),
    stringsAsFactors = FALSE
  )

  list(
    coordinates = normalized,
    preview = normalized,
    export = normalized,
    match = match,
    coordinate_columns = coordinate_columns,
    source = source,
    image = selected_image
  )
}

##----------------------------------------------------------------------------##
## Region subset: keep only the cells inside drawn regions of a section.
##
## A region is a polygon in the section's raw coordinate space (the space the
## preview and the exported coordinates start from, before any rotation or
## scale of the Viewer). A section with regions keeps the cells of that section
## that fall inside at least one polygon; cells of other sections are not
## touched. The Builder resolves the regions once, in the worker, and freezes
## the identity of the cells that remain; the build repeats the same cut and
## refuses to continue when it does not reproduce that identity.
##----------------------------------------------------------------------------##

BUILDER_REGION_MAX_POLYGONS <- 32L
BUILDER_REGION_MAX_VERTICES <- 2000L
BUILDER_REGION_CLEARED_CONTENT <- c(
  "most_expressed_genes",
  "marker_genes",
  "enriched_pathways",
  "mean_expression",
  "trees"
)

builder_region_section_supported <- function(kind) {
  is.character(kind) &&
    length(kind) == 1L &&
    kind %in% c("spatial", "spatial_reduction", "trekker")
}

builder_region_has_immune <- function(manifest) {
  is.list(manifest) &&
    any(vapply(
      c("immune_repertoire", "hla_tcr_motifs"),
      function(key) {
        (manifest[[key]]$disposition %||% "") %in%
          c("preserved", "converted", "attached")
      },
      logical(1)
    ))
}

.builder_region_plain_names <- function(value) {
  is.list(value) &&
    !is.object(value) &&
    (!length(value) ||
      (is.character(names(value)) &&
        !anyNA(names(value)) &&
        all(nzchar(names(value))) &&
        !anyDuplicated(names(value))))
}

.builder_region_number_vector <- function(value) {
  is.numeric(value) &&
    !is.object(value) &&
    !anyNA(value) &&
    all(is.finite(value))
}

#' Validate the polygons drawn for one section.
#'
#' Returns a plain list of `list(x = numeric, y = numeric)`; every polygon has
#' at least three vertices and is stored without attributes.
builder_region_polygons_normalize <- function(value, context = "region") {
  fail <- function(reason) {
    stop(
      "Region polygons for ",
      context,
      " are invalid: ",
      reason,
      ".",
      call. = FALSE
    )
  }
  if (!is.list(value) || is.object(value) || !length(value)) {
    fail("at least one polygon is required")
  }
  if (length(value) > BUILDER_REGION_MAX_POLYGONS) {
    fail(paste0(
      "at most ",
      BUILDER_REGION_MAX_POLYGONS,
      " polygons are allowed"
    ))
  }
  lapply(unname(value), function(polygon) {
    x <- if (is.list(polygon)) polygon[["x"]] else NULL
    y <- if (is.list(polygon)) polygon[["y"]] else NULL
    x <- if (is.list(x)) unlist(x, use.names = FALSE) else x
    y <- if (is.list(y)) unlist(y, use.names = FALSE) else y
    if (
      !.builder_region_number_vector(x) || !.builder_region_number_vector(y)
    ) {
      fail("vertices must be finite numbers")
    }
    if (length(x) != length(y) || length(x) < 3L) {
      fail("a polygon needs at least three vertices")
    }
    if (length(x) > BUILDER_REGION_MAX_VERTICES) {
      fail(paste0(
        "a polygon may have at most ",
        BUILDER_REGION_MAX_VERTICES,
        " vertices"
      ))
    }
    list(x = as.numeric(x), y = as.numeric(y))
  })
}

#' The drawn regions after one action of the region panel.
#'
#' @param sections The stored regions: section -> `list(polygons = )`.
#' @param change `list(action, section, polygons)`; `action` is "apply" (the
#'   polygons replace those of the section), "clear" (`section` can name
#'   several) or "clear_all".
builder_region_sections_update <- function(sections, change) {
  sections <- sections %||% list()
  switch(
    change$action,
    apply = sections[[change$section]] <- list(polygons = change$polygons),
    clear = sections <- sections[setdiff(names(sections), change$section)],
    clear_all = sections <- list(),
    stop("Unknown region action: ", change$action, call. = FALSE)
  )
  sections
}

#' Which points lie inside at least one polygon (even-odd rule).
builder_region_points_inside <- function(x, y, polygons) {
  inside <- rep(FALSE, length(x))
  for (polygon in polygons) {
    px <- polygon$x
    py <- polygon$y
    count <- length(px)
    within <- rep(FALSE, length(x))
    previous <- count
    for (current in seq_len(count)) {
      crossing <- (py[[current]] > y) != (py[[previous]] > y)
      if (any(crossing)) {
        slope <- (px[[previous]] - px[[current]]) /
          (py[[previous]] - py[[current]])
        at <- slope * (y - py[[current]]) + px[[current]]
        within <- xor(within, crossing & x < at)
      }
      previous <- current
    }
    inside <- inside | within
  }
  inside
}

#' Raw coordinates of one section's cells, or `NULL` when it has none.
builder_region_section_coordinates <- function(object, section) {
  sections <- builder_spatial_alignment_sections(object)
  ids <- vapply(sections, `[[`, character(1), "id")
  if (!section %in% ids) {
    return(NULL)
  }
  kind <- sections[[match(section, ids)]]$kind
  frame <- tryCatch(
    if (identical(kind, "trekker")) {
      payload <- object@misc$trekker
      data.frame(
        cell_barcode = as.character(payload$barcodes),
        x = as.numeric(payload$x),
        y = as.numeric(payload$y),
        stringsAsFactors = FALSE
      )
    } else if (identical(kind, "spatial_reduction")) {
      embeddings <- SeuratObject::Embeddings(object[[section]])
      data.frame(
        cell_barcode = rownames(embeddings),
        x = as.numeric(embeddings[, 1L]),
        y = as.numeric(embeddings[, 2L]),
        stringsAsFactors = FALSE
      )
    } else {
      builder_spatial_contract(
        object,
        cells = SeuratObject::Cells(object),
        image = section
      )$coordinates[, c("cell_barcode", "x", "y")]
    },
    error = function(error) NULL
  )
  if (
    is.null(frame) ||
      !nrow(frame) ||
      anyNA(frame$cell_barcode) ||
      !all(is.finite(frame$x)) ||
      !all(is.finite(frame$y))
  ) {
    return(NULL)
  }
  frame
}

builder_region_has_cut <- function(subset) {
  length(subset$sections) > 0L || length(subset$excluded_sections) > 0L
}

#' Validate the stored region subset of one dataset (or `NULL`/empty).
builder_region_subset_normalize <- function(value) {
  if (is.null(value) || (is.list(value) && !length(value))) {
    return(list())
  }
  fail <- function(reason) {
    stop("Region subset is invalid: ", reason, ".", call. = FALSE)
  }
  if (
    !.builder_region_plain_names(value) ||
      !all(c("resolved", "sections") %in% names(value)) ||
      any(!names(value) %in% c("resolved", "sections", "excluded_sections", "inside_only"))
  ) {
    fail("expected sections and resolved")
  }
  sections <- value$sections
  excluded <- unlist(value$excluded_sections %||% character(), use.names = FALSE)
  if (length(excluded) && (!is.character(excluded) || anyNA(excluded) ||
      any(!nzchar(excluded)) || anyDuplicated(excluded))) {
    fail("excluded sections must have unique non-empty names")
  }
  if (!.builder_region_plain_names(sections) || !builder_region_has_cut(value) ||
      any(names(sections) %in% excluded)) {
    fail("expected non-empty regions or excluded sections")
  }
  sections <- stats::setNames(
    lapply(names(sections), function(name) {
      record <- sections[[name]]
      if (!.builder_region_plain_names(record)) {
        fail(paste0("section ", name, " is not a record"))
      }
      list(
        polygons = builder_region_polygons_normalize(
          record$polygons,
          paste0("section ", name)
        )
      )
    }),
    names(sections)
  )
  resolved <- value$resolved
  scalar_count <- function(number) {
    is.numeric(number) &&
      length(number) == 1L &&
      !is.na(number) &&
      is.finite(number) &&
      number >= 0 &&
      number == floor(number)
  }
  cells <- builder_axis_identity_normalize(resolved$cells)
  source_md5 <- resolved$source_md5
  if (
    !.builder_region_plain_names(resolved) ||
      is.null(cells) ||
      !is.character(source_md5) ||
      length(source_md5) != 1L ||
      is.na(source_md5) ||
      !grepl("^[[:xdigit:]]{32}$", source_md5) ||
      !scalar_count(resolved$kept) ||
      !scalar_count(resolved$total) ||
      resolved$kept < 1 ||
      resolved$kept > resolved$total ||
      !identical(as.numeric(cells$count), as.numeric(resolved$kept))
  ) {
    fail("the resolved cell identity is incomplete")
  }
  levels <- resolved$group_levels %||% list()
  ## A Project file reads arrays back as lists.
  if (.builder_region_plain_names(levels)) {
    levels <- lapply(levels, function(entry) {
      if (is.list(entry)) {
        as.character(unlist(entry, use.names = FALSE))
      } else {
        entry
      }
    })
  }
  if (
    !.builder_region_plain_names(levels) ||
      !all(vapply(
        levels,
        function(entry) is.character(entry) && !anyNA(entry),
        logical(1)
      ))
  ) {
    fail("group levels must be named character vectors")
  }
  counts <- resolved$sections %||% list()
  if (
    !.builder_region_plain_names(counts) ||
      !all(vapply(counts, .builder_region_plain_names, logical(1)))
  ) {
    fail("section counts must be a named list of records")
  }
  ## Missing in Projects saved before 8.6.6.
  locked <- resolved$locked %||% list()
  if (!.builder_region_plain_names(locked)) {
    fail("locked sections must be a named list")
  }
  locked <- lapply(locked, function(entry) {
    intersect(as.character(unlist(entry, use.names = FALSE)), names(sections))
  })
  out <- list(
    sections = sections,
    resolved = list(
      source_md5 = tolower(source_md5),
      cells = cells,
      kept = as.integer(resolved$kept),
      total = as.integer(resolved$total),
      group_levels = lapply(levels, unname),
      sections = lapply(counts, function(entry) {
        list(
          kept = as.integer(entry$kept %||% 0L),
          total = as.integer(entry$total %||% 0L)
        )
      }),
      locked = Filter(length, locked)
    )
  )
  if (!is.null(value$inside_only) && !identical(value$inside_only, TRUE)) {
    fail("inside-only selection must be true when present")
  }
  if (isTRUE(value$inside_only) && length(sections)) out$inside_only <- TRUE
  if (length(excluded)) {
    if (!scalar_count(resolved$excluded_by_section) ||
        resolved$excluded_by_section > resolved$total - resolved$kept) {
      fail("the excluded section count is invalid")
    }
    out$excluded_sections <- excluded
    out$resolved$excluded_by_section <- as.integer(resolved$excluded_by_section)
  }
  out
}

#' The cells that remain after cutting every section that has regions.
#'
#' @return `list(kept, total, sections)`; `kept` keeps the object's cell order.
builder_region_subset_cells <- function(
  object,
  sections,
  excluded_sections = character(),
  inside_only = FALSE
) {
  cells <- SeuratObject::Cells(object)
  dropped <- character()
  if (length(excluded_sections)) {
    slides <- Filter(
      function(spec) identical(spec$kind, "spatial") && length(spec$cells),
      .builder_spatial_section_specs(object)
    )
    ids <- vapply(slides, `[[`, character(1), "id")
    if (!all(excluded_sections %in% ids) || all(ids %in% excluded_sections)) {
      stop("Select at least one available tissue section.", call. = FALSE)
    }
    included <- unique(unlist(
      lapply(slides[!ids %in% excluded_sections], `[[`, "cells"),
      use.names = FALSE
    ))
    dropped <- setdiff(cells, included)
  }
  excluded_by_section <- length(dropped)
  counts <- list()
  selected <- vector("list", length(sections))
  names(selected) <- names(sections)
  for (section in names(sections)) {
    polygons <- builder_region_polygons_normalize(
      sections[[section]]$polygons,
      paste0("section ", section)
    )
    frame <- builder_region_section_coordinates(object, section)
    if (is.null(frame)) {
      stop(
        "Section ",
        section,
        " has no spatial coordinates to cut a region from.",
        call. = FALSE
      )
    }
    inside <- builder_region_points_inside(frame$x, frame$y, polygons)
    ## Finite but extreme vertices, as in a damaged Project file, overflow.
    if (anyNA(inside)) {
      stop(
        "The region drawn in section ",
        section,
        " has coordinates that are too large to cut cells with.",
        call. = FALSE
      )
    }
    if (!any(inside)) {
      stop(
        "The region drawn in section ",
        section,
        " contains no cells.",
        call. = FALSE
      )
    }
    if (inside_only) {
      selected[[section]] <- frame$cell_barcode[inside]
    } else {
      dropped <- c(dropped, frame$cell_barcode[!inside])
    }
    counts[[section]] <- list(
      kept = as.integer(sum(inside)),
      total = as.integer(length(inside))
    )
  }
  kept <- cells[!cells %in% dropped]
  if (inside_only && length(sections)) {
    kept <- kept[kept %in% unlist(selected, use.names = FALSE)]
  }
  if (!length(kept)) {
    stop("The drawn regions leave no cells to keep.", call. = FALSE)
  }
  list(
    kept = kept,
    total = length(cells),
    excluded_by_section = excluded_by_section,
    sections = counts
  )
}

#' The sections that show cells of a section with a region.
#'
#' The same slide can be stored twice, for example as a reduction and as an
#' image, and often turned or mirrored. A region in both would keep only the
#' cells inside both, so the page offers none in the second one.
#'
#' @return Section without a region -> the sections with one that it shares
#'   cells with. Sections with cells of their own are not listed.
builder_region_locked_sections <- function(object, drawn) {
  specs <- .builder_spatial_section_specs(object)
  ids <- vapply(specs, `[[`, character(1), "id")
  cells <- lapply(specs, `[[`, "cells")
  ## One lookup for all sections; each one would hash every cell again.
  rows <- split(
    match(unlist(cells, use.names = FALSE), SeuratObject::Cells(object)),
    factor(rep(ids, lengths(cells)), levels = unique(ids))
  )
  with_region <- logical(length(SeuratObject::Cells(object)))
  with_region[stats::na.omit(unlist(rows[drawn], use.names = FALSE))] <- TRUE
  locked <- lapply(rows[setdiff(ids, drawn)], function(own) {
    own <- own[!is.na(own) & with_region[own]]
    if (!length(own)) {
      return(character())
    }
    shown <- logical(length(with_region))
    shown[own] <- TRUE
    Filter(function(section) any(shown[rows[[section]]], na.rm = TRUE), drawn)
  })
  Filter(length, locked)
}

#' Resolve drawn regions against the open object (runs in the worker).
#'
#' `added` is the section that had no region before, if any. It is refused when
#' another region already cuts its cells.
#'
#' Returns what the plan needs without the cell names: the identity of the
#' remaining cells, the counts, and the group levels still present.
builder_region_subset_resolve <- function(
  object,
  sections,
  levels = list(),
  added = NULL,
  excluded_sections = character(),
  inside_only = FALSE
) {
  ## The page locks such a section, but only once an earlier cut has come back.
  locked <- if (length(added) && length(sections) > 1L) {
    drawn <- setdiff(names(sections), added)
    builder_region_locked_sections(object, drawn)[[added]]
  }
  if (length(locked)) {
    stop(
      "These cells are already cut in ",
      ## As the menu names it.
      paste(
        sub("^trekker$", "Trekker physical space", locked),
        collapse = " and "
      ),
      ". To draw here instead, clear that region first.",
      call. = FALSE
    )
  }
  cut <- builder_region_subset_cells(object, sections, excluded_sections, inside_only)
  metadata <- object@meta.data
  present <- lapply(names(levels %||% list()), function(group) {
    full <- as.character(levels[[group]])
    if (!group %in% colnames(metadata)) {
      return(full)
    }
    values <- as.character(metadata[cut$kept, group])
    full[full %in% values]
  })
  names(present) <- names(levels %||% list())
  list(
    cells = builder_axis_identity(cut$kept),
    kept = length(cut$kept),
    total = cut$total,
    group_levels = present,
    sections = cut$sections,
    excluded_by_section = cut$excluded_by_section,
    locked = builder_region_locked_sections(object, names(sections))
  )
}

#' Cut the Trekker payload down to the kept cells.
#'
#' Per-cell vectors, confidence, fields and evidence follow the kept cells.
#' Summaries computed on the whole slide (Moran's I, per-type field medians,
#' the QC table) are kept as they were.
builder_region_subset_trekker <- function(trekker, keep) {
  barcodes <- as.character(trekker$barcodes)
  index <- which(barcodes %in% keep)
  if (!length(index)) {
    stop("The drawn regions leave no Trekker cells to keep.", call. = FALSE)
  }
  pick <- function(values) values[index]
  for (name in c("barcodes", "x", "y", "ux", "uy", "clusters")) {
    if (!is.null(trekker[[name]])) {
      trekker[[name]] <- pick(trekker[[name]])
    }
  }
  if (is.list(trekker$conf)) {
    trekker$conf <- lapply(trekker$conf, pick)
  }
  if (is.list(trekker$fields)) {
    trekker$fields <- lapply(trekker$fields, function(field) {
      field$v <- pick(field$v)
      field
    })
  }
  kept_positions <- index - 1L
  evidence <- list()
  for (entry in trekker$evidence %||% list()) {
    old_cell <- suppressWarnings(as.integer(entry$cell))
    pos <- if (length(old_cell) == 1L && !is.na(old_cell)) {
      match(old_cell, kept_positions)
    } else {
      NA_integer_
    }
    if (!is.na(pos)) {
      entry$cell <- as.integer(pos - 1L)
      evidence[[length(evidence) + 1L]] <- entry
    }
  }
  trekker$evidence <- evidence
  if (is.list(trekker$meta)) {
    trekker$meta$n_cells <- length(index)
  }
  trekker
}

#' Cut a Seurat object down to the cells inside the frozen regions.
builder_region_subset_apply <- function(
  object,
  region_subset,
  expected = NULL
) {
  excluded <- region_subset$excluded_sections %||% character()
  cut <- builder_region_subset_cells(
    object, region_subset$sections, excluded, isTRUE(region_subset$inside_only)
  )
  if (!is.null(expected)) {
    observed <- builder_axis_identity(cut$kept)
    if (!identical(observed, builder_axis_identity_normalize(expected))) {
      stop(
        "The cells inside the drawn regions differ from the frozen plan. ",
        "Draw the regions again.",
        call. = FALSE
      )
    }
  }
  if (exists("builder_normalize_legacy_seurat_images", mode = "function")) {
    object <- builder_normalize_legacy_seurat_images(object)$object
  }
  trekker <- object@misc$trekker
  if (length(excluded)) {
    object@images[excluded] <- NULL
  }
  object <- subset(object, cells = cut$kept)
  ## Drop precomputed whole-slide summaries so they are never exported out of
  ## step with the kept cells; any analyses selected in the Builder run fresh
  ## on the kept cells after this cut.
  for (slot in BUILDER_REGION_CLEARED_CONTENT) {
    object@misc[[slot]] <- NULL
  }
  if (is.list(trekker) && length(trekker$barcodes %||% character())) {
    object@misc$trekker <- builder_region_subset_trekker(trekker, cut$kept)
  }
  object
}

#' Crop aligned spatial background images to the drawn region polygons during
#' Build. Returns an updated image collection (falling back to the original
#' record if an image cannot be decoded or is rotated).
builder_region_crop_images <- function(
  images,
  region_subset,
  crop_dir,
  coordinate_transforms = list(),
  transform_pivots = list()
) {
  if (
    !length(images %||% list()) ||
      !length(region_subset$sections %||% list())
  ) {
    return(images)
  }
  collection <- builder_image_collection_normalize(images)
  target_sections <- intersect(
    names(collection),
    names(region_subset$sections)
  )
  if (!length(target_sections)) {
    return(images)
  }
  if (!requireNamespace("png", quietly = TRUE)) {
    warning(
      "Keeping the full images: cutting them needs the 'png' package.",
      call. = FALSE
    )
    return(images)
  }
  ## An image that is not cut still shows the tissue outside the region, so
  ## say which one and why.
  keep_full <- function(what, section, label) {
    warning("Keeping the full ", what, ": ", section, "/", label, call. = FALSE)
  }
  dir.create(crop_dir, recursive = TRUE, mode = "0700", showWarnings = FALSE)
  transform_polygons <- function(polygons, section) {
    spec <- coordinate_transforms[[section]]
    pivot <- transform_pivots[[section]]
    if (!is.list(spec) || !is.numeric(pivot) || length(pivot) != 2L) {
      return(polygons)
    }
    angle <- as.numeric(spec$rotation_degrees %||% 0) * pi / 180
    sc <- as.numeric(spec$scale %||% 1)
    if (!is.finite(angle)) {
      angle <- 0
    }
    if (!is.finite(sc) || sc <= 0) {
      sc <- 1
    }
    if (angle == 0 && sc == 1) {
      return(polygons)
    }
    co <- cos(angle)
    si <- sin(angle)
    px <- pivot[[1L]]
    py <- pivot[[2L]]
    lapply(polygons, function(poly) {
      dx <- poly$x - px
      dy <- poly$y - py
      list(
        x = px + sc * (dx * co - dy * si),
        y = py + sc * (dx * si + dy * co)
      )
    })
  }
  read_rgba <- function(path) {
    ext <- tolower(tools::file_ext(path))
    arr <- if (ext == "png") {
      suppressWarnings(png::readPNG(path))
    } else if (
      ext %in% c("jpg", "jpeg") && requireNamespace("jpeg", quietly = TRUE)
    ) {
      suppressWarnings(jpeg::readJPEG(path))
    } else {
      NULL
    }
    if (is.null(arr) || !is.numeric(arr)) {
      return(NULL)
    }
    d <- dim(arr)
    if (length(d) == 2L) {
      out <- array(1, dim = c(d[[1L]], d[[2L]], 4L))
      out[,, 1L] <- arr
      out[,, 2L] <- arr
      out[,, 3L] <- arr
      out
    } else if (length(d) == 3L && d[[3L]] == 2L) {
      ## Grey with transparency
      arr[,, c(1L, 1L, 1L, 2L), drop = FALSE]
    } else if (length(d) == 3L && d[[3L]] == 3L) {
      out <- array(1, dim = c(d[[1L]], d[[2L]], 4L))
      out[,, 1L:3L] <- arr
      out
    } else if (length(d) == 3L && d[[3L]] == 4L) {
      arr
    } else {
      NULL
    }
  }
  idx <- 0L
  for (section in target_sections) {
    raw_polygons <- region_subset$sections[[section]]$polygons
    if (!length(raw_polygons %||% list())) {
      next
    }
    world_polygons <- transform_polygons(raw_polygons, section)
    px_all <- unlist(lapply(world_polygons, `[[`, "x"), use.names = FALSE)
    py_all <- unlist(lapply(world_polygons, `[[`, "y"), use.names = FALSE)
    if (!length(px_all) || !length(py_all)) {
      next
    }
    poly_xmin <- min(px_all)
    poly_xmax <- max(px_all)
    poly_ymin <- min(py_all)
    poly_ymax <- max(py_all)
    sec_images <- collection[[section]]
    for (label in names(sec_images)) {
      record <- sec_images[[label]]
      if (
        !is.list(record) ||
          !is.list(record$base_bounds) ||
          is.null(record$source_path) ||
          !isTRUE(file_test("-f", record$source_path))
      ) {
        next
      }
      rot <- as.numeric(record$rotation %||% 0)
      if (!is.finite(rot)) {
        rot <- 0
      }
      if (abs(rot) > 1e-6) {
        keep_full("rotated image", section, label)
        next
      }
      b <- record$base_bounds
      bw <- as.numeric(b$xmax) - as.numeric(b$xmin)
      bh <- as.numeric(b$ymax) - as.numeric(b$ymin)
      if (!is.finite(bw) || !is.finite(bh) || bw <= 0 || bh <= 0) {
        next
      }
      sc <- as.numeric(record$scale %||% 1)
      if (!is.finite(sc) || sc <= 0) {
        sc <- 1
      }
      dx <- as.numeric(record$dx %||% 0)
      dy <- as.numeric(record$dy %||% 0)
      if (!is.finite(dx)) {
        dx <- 0
      }
      if (!is.finite(dy)) {
        dy <- 0
      }
      cx <- (as.numeric(b$xmin) + as.numeric(b$xmax)) / 2 + dx
      cy <- (as.numeric(b$ymin) + as.numeric(b$ymax)) / 2 + dy
      ixmin <- cx - bw * sc / 2
      ixmax <- cx + bw * sc / 2
      iymin <- cy - bh * sc / 2
      iymax <- cy + bh * sc / 2
      rgba <- tryCatch(read_rgba(record$source_path), error = function(e) NULL)
      if (is.null(rgba)) {
        keep_full("image, which could not be read to cut it", section, label)
        next
      }
      H <- dim(rgba)[[1L]]
      W <- dim(rgba)[[2L]]
      u1 <- (poly_xmin - ixmin) / (ixmax - ixmin)
      u2 <- (poly_xmax - ixmin) / (ixmax - ixmin)
      v1 <- (iymax - poly_ymax) / (iymax - iymin)
      v2 <- (iymax - poly_ymin) / (iymax - iymin)
      c1 <- max(1L, as.integer(floor(u1 * W)) + 1L)
      c2 <- min(W, as.integer(ceiling(u2 * W)))
      r1 <- max(1L, as.integer(floor(v1 * H)) + 1L)
      r2 <- min(H, as.integer(ceiling(v2 * H)))
      if (c2 < c1 || r2 < r1) {
        keep_full("image, which lies outside the region", section, label)
        next
      }
      rows <- if (isTRUE(record$flip_y)) H + 1L - (r1:r2) else r1:r2
      cols <- if (isTRUE(record$flip_x)) W + 1L - (c1:c2) else c1:c2
      cropped <- rgba[rows, cols, , drop = FALSE]
      ch <- dim(cropped)[[1L]]
      cw <- dim(cropped)[[2L]]
      if (as.numeric(ch) * as.numeric(cw) <= 4000000) {
        col_x <- ixmin + ((c1:c2) - 0.5) / W * (ixmax - ixmin)
        row_y <- iymax - ((r1:r2) - 0.5) / H * (iymax - iymin)
        gx <- rep(col_x, each = ch)
        gy <- rep(row_y, times = cw)
        inside <- builder_region_points_inside(gx, gy, world_polygons)
        alpha <- cropped[,, 4L]
        alpha[!inside] <- 0
        cropped[,, 4L] <- alpha
      }
      idx <- idx + 1L
      out_path <- file.path(crop_dir, sprintf("region-crop-%03d.png", idx))
      ok <- tryCatch(
        {
          png::writePNG(cropped, out_path)
          TRUE
        },
        error = function(e) FALSE
      )
      if (!isTRUE(ok) || !isTRUE(file_test("-f", out_path))) {
        next
      }
      out_path <- normalizePath(out_path, winslash = "/", mustWork = TRUE)
      new_xmin <- ixmin + (c1 - 1) / W * (ixmax - ixmin)
      new_xmax <- ixmin + c2 / W * (ixmax - ixmin)
      new_ymax <- iymax - (r1 - 1) / H * (iymax - iymin)
      new_ymin <- iymax - r2 / H * (iymax - iymin)
      record$flip_x <- record$flip_y <- FALSE
      record$source_path <- out_path
      record$source_content_md5 <- tolower(unname(as.character(
        tools::md5sum(out_path)
      )))
      record$bytes <- unname(file.size(out_path))
      record$mime <- "image/png"
      record$width <- cw
      record$height <- ch
      record$source_width <- cw
      record$source_height <- ch
      record$extent_width <- cw
      record$extent_height <- ch
      record$display_width <- cw
      record$display_height <- ch
      if (is.list(record$source)) {
        record$source$name <- sub(
          "\\.[^.]+$",
          ".png",
          record$source$name %||% "cropped.png"
        )
        record$source$type <- "image/png"
        record$source$mime <- "image/png"
      }
      record$base_bounds <- list(
        xmin = new_xmin,
        xmax = new_xmax,
        ymin = new_ymin,
        ymax = new_ymax
      )
      record$bounds <- record$viewport_bounds <- record$base_bounds
      record$dx <- 0
      record$dy <- 0
      record$scale <- 1
      sec_images[[label]] <- record
    }
    collection[[section]] <- sec_images
  }
  collection
}
