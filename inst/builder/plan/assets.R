.builder_plan_asset_claim <- function(source, target, artifact) {
  structure(
    list(
      source = source,
      target = target,
      artifact = artifact
    ),
    class = c("builder_asset_claim", "list")
  )
}

.builder_plan_normalize_asset_claim <- function(claim) {
  fields <- c("source", "target", "artifact")
  if (
    !inherits(claim, "builder_asset_claim") ||
      !is.list(claim) ||
      length(claim) != length(fields) ||
      .builder_plan_has_reference(claim)
  ) {
    return(NULL)
  }
  claim_names <- attr(claim, "names", exact = TRUE)
  if (
    !is.character(claim_names) ||
      length(claim_names) != length(fields) ||
      anyNA(claim_names) ||
      any(!nzchar(claim_names)) ||
      anyDuplicated(claim_names) ||
      !setequal(claim_names, fields)
  ) {
    return(NULL)
  }
  plain_claim <- claim
  attributes(plain_claim) <- list(names = claim_names)
  values <- plain_claim[fields]
  values <- lapply(values, function(value) {
    if (
      !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        .builder_plan_has_reference(value)
    ) {
      return(NULL)
    }
    attributes(value) <- NULL
    if (!nzchar(trimws(value))) {
      return(NULL)
    }
    value
  })
  if (any(vapply(values, is.null, logical(1)))) {
    return(NULL)
  }
  .builder_plan_asset_claim(
    values$source,
    values$target,
    values$artifact
  )
}

.builder_plan_asset_set <- function(value) {
  if (is.null(value)) {
    value <- character()
  }
  if (is.character(value)) {
    valid <- .builder_plan_character_set(value)
    claims <- if (valid) {
      .builder_plan_legacy_asset_claims(value)
    } else {
      list()
    }
    return(list(valid = valid, targets = value, claims = claims))
  }
  if (inherits(value, "builder_asset_claim")) {
    value <- list(value)
  }
  if (!is.list(value)) {
    return(list(valid = FALSE, targets = character(), claims = list()))
  }
  if (!length(value)) {
    return(list(valid = TRUE, targets = character(), claims = list()))
  }
  claims <- lapply(value, .builder_plan_normalize_asset_claim)
  valid <- !any(vapply(claims, is.null, logical(1)))
  if (!valid) {
    return(list(valid = FALSE, targets = character(), claims = list()))
  }
  if (length(.builder_plan_dedupe_claims(claims)) != length(claims)) {
    return(list(valid = FALSE, targets = character(), claims = list()))
  }
  list(
    valid = TRUE,
    targets = vapply(claims, `[[`, character(1), "target"),
    claims = claims
  )
}

.builder_plan_internal_asset_claims <- function(paths, entry) {
  lapply(paths, function(path) {
    .builder_plan_asset_claim(
      paste0("builder_dataset:", entry$id),
      path,
      path
    )
  })
}

.builder_plan_legacy_asset_claims <- function(paths) {
  lapply(paths, function(path) {
    structure(
      list(
        source = NULL,
        target = path,
        artifact = NULL
      ),
      class = c("builder_asset_claim", "list")
    )
  })
}

.builder_plan_dedupe_claims <- function(claims) {
  out <- list()
  for (claim in claims) {
    duplicate <- any(vapply(out, identical, logical(1), y = claim))
    if (!duplicate) {
      out[[length(out) + 1L]] <- claim
    }
  }
  out
}

.builder_plan_claim_target_conflict <- function(claims) {
  targets <- vapply(claims, `[[`, character(1), "target")
  any(vapply(
    unique(targets),
    function(target) {
      matching <- claims[targets == target]
      if (length(matching) < 2L) {
        return(FALSE)
      }
      incomplete <- any(vapply(
        matching,
        function(claim) {
          !builder_has_text(claim$source) ||
            !builder_has_text(claim$artifact)
        },
        logical(1)
      ))
      incomplete ||
        any(!vapply(matching[-1L], identical, logical(1), y = matching[[1L]]))
    },
    logical(1)
  ))
}

.builder_plan_source_snapshot_identity <- function(entry) {
  source_identity <- .builder_plan_entry_source_identity(entry)
  candidates <- Filter(
    Negate(is.null),
    list(entry$snapshot, entry$snapshot_identity)
  )
  owned_available <- exists(
    ".builder_snapshot_owned",
    mode = "function",
    inherits = TRUE
  )
  if (owned_available) {
    for (snapshot in candidates) {
      valid_time <- is.list(snapshot) &&
        inherits(snapshot$created_at, "POSIXt") &&
        length(snapshot$created_at) == 1L &&
        !is.na(snapshot$created_at) &&
        is.finite(as.numeric(snapshot$created_at))
      valid_bytes <- is.list(snapshot) &&
        is.numeric(snapshot$closure_bytes) &&
        length(snapshot$closure_bytes) == 1L &&
        !is.na(snapshot$closure_bytes) &&
        is.finite(snapshot$closure_bytes) &&
        snapshot$closure_bytes >= 0
      valid_md5 <- is.list(snapshot) &&
        builder_has_text(snapshot$object_md5 %||% "") &&
        grepl("^[[:xdigit:]]{32}$", snapshot$object_md5)
      valid_shape <- is.list(snapshot) &&
        is.null(attr(snapshot, "class", exact = TRUE)) &&
        builder_has_text(snapshot$path %||% "") &&
        builder_has_text(snapshot$object_file %||% "") &&
        identical(
          snapshot$object_file,
          file.path(snapshot$path, "object.rds")
        ) &&
        builder_has_text(snapshot$owner_token %||% "") &&
        valid_time &&
        valid_md5 &&
        valid_bytes &&
        !.builder_plan_has_reference(snapshot)
      owned <- valid_shape &&
        isTRUE(tryCatch(
          .builder_snapshot_owned(snapshot, verify_content = FALSE),
          error = function(error) FALSE
        ))
      if (owned) {
        return(c(
          list(
            available = TRUE,
            snapshot = snapshot,
            source = source_identity
          ),
          snapshot
        ))
      }
    }
  }
  list(
    available = FALSE,
    snapshot = NULL,
    source = source_identity,
    reason = paste0(
      "No Builder-owned snapshot with a matching owner marker and MD5 ",
      "was available to planning."
    )
  )
}

.builder_plan_backend <- function(settings, filename) {
  recommendations <- settings$recommendations
  backend <- settings$expression_backend
  if (is.null(backend) && is.null(recommendations)) {
    backend <- "embedded"
  }
  if (
    !builder_has_text(backend %||% "") ||
      !backend %in% c("embedded", "h5")
  ) {
    return(list(valid = FALSE, error_code = "invalid_expression_backend"))
  }
  stem <- tools::file_path_sans_ext(basename(filename))
  sidecars <- switch(
    backend,
    embedded = character(),
    h5 = paste0(stem, ".h5")
  )
  supplied <- settings$sidecars
  if (!is.null(supplied) && !identical(supplied, sidecars)) {
    return(list(valid = FALSE, error_code = "invalid_backend_sidecars"))
  }
  list(
    valid = TRUE,
    error_code = NULL,
    mode = backend,
    sidecars = sidecars,
    dataset_file = filename
  )
}

.builder_plan_analysis_graph <- function(analyses, has_marker_genes) {
  nodes <- lapply(analyses, function(id) {
    dependencies <- if (identical(id, "enriched_pathways")) {
      if ("marker_genes" %in% analyses || isTRUE(has_marker_genes)) {
        "marker_genes"
      } else {
        character()
      }
    } else {
      character()
    }
    list(id = id, dependencies = dependencies)
  })
  names(nodes) <- analyses
  nodes
}

## The entry as its artifact will see it once the drawn regions have been cut:
## the frozen identity of the remaining cells and the group levels that are
## still present. Without regions the entry is returned unchanged.
.builder_plan_region_entry <- function(entry) {
  region_subset <- entry$settings$spatial_region_subset
  if (!length(region_subset$sections %||% list())) {
    return(entry)
  }
  resolved <- region_subset$resolved
  if (is.list(entry$dataset_profile)) {
    entry$dataset_profile$identity$cells <- list(
      axis_identity = resolved$cells
    )
  }
  for (group in names(resolved$group_levels %||% list())) {
    entry$levels[[group]] <- resolved$group_levels[[group]]
  }
  if (is.list(entry$profile)) {
    entry$profile$n_cells <- resolved$kept
  }
  entry
}

## TRUE for a Project CRB built for an app: it holds every cell, and the drawn
## regions as extra sections.
.builder_plan_reuses_full_crb <- function(entry) {
  identical(entry$load_state %||% "loaded", "artifact_ready") &&
    length(entry$project_artifact$plan_item$spatial_subset_sections) > 0L
}

## The spatial sections the dataset's CRB will have.
.builder_plan_profile_sections <- function(profile) {
  spatial <- if (is.list(profile$spatial)) profile$spatial else list()
  sections <- spatial[["section_names"]] %||%
    spatial[["sections"]] %||%
    character()
  if (!is.character(sections) || anyNA(sections)) character() else sections
}

## TRUE when the build keeps every cell and adds the drawn regions as sections
## of their own: in an app whose regions all lie in spatial sections. CRB files
## alone, and a region drawn on a Trekker slide (which is no spatial section),
## are cut down to the cells inside the regions.
.builder_plan_region_adds_sections <- function(entry, make_app = FALSE) {
  if (!isTRUE(make_app)) {
    return(FALSE)
  }
  if (identical(entry$load_state %||% "loaded", "artifact_ready")) {
    return(.builder_plan_reuses_full_crb(entry))
  }
  regions <- names(entry$settings$spatial_region_subset$sections)
  length(regions) > 0L &&
    all(regions %in% .builder_plan_profile_sections(entry$dataset_profile))
}

## The sections added for drawn regions are drawn like their source sections.
.builder_plan_subset_point_appearance <- function(appearance, subset_sections) {
  for (source in intersect(names(subset_sections), names(appearance))) {
    appearance[[subset_sections[[source]]]] <- appearance[[source]]
  }
  appearance
}

## A region subset must belong to the snapshot the build will open, and it
## cannot yet carry trajectories or immune repertoire tables (their per-cell
## values are not cut).
.builder_plan_region_error <- function(
  entry,
  manifest = NULL,
  make_app = FALSE
) {
  region_subset <- entry$settings$spatial_region_subset
  if (!length(region_subset$sections %||% list())) {
    return(NULL)
  }
  name <- entry$settings$name %||% entry$id
  if (
    !identical(entry$load_state %||% "loaded", "artifact_ready") &&
      !identical(
        region_subset$resolved$source_md5,
        tolower(as.character(entry$snapshot$object_md5 %||% ""))
      )
  ) {
    return(builder_plan_error(
      paste0(
        "The region kept for dataset “",
        name,
        "” was drawn on a different copy of the data. Draw it again."
      ),
      "stale_region_subset"
    ))
  }
  if (.builder_plan_region_adds_sections(entry, make_app)) {
    return(NULL)
  }
  if (.builder_plan_reuses_full_crb(entry)) {
    return(builder_plan_error(
      paste0(
        "The saved CRB of dataset “",
        name,
        "” was built for an app and contains all cells. Reload the dataset ",
        "from its source file to build a CRB with only the region."
      ),
      "region_subset_reuses_full_crb"
    ))
  }
  if (identical(as.double(region_subset$resolved$kept), 0)) {
    return(builder_plan_error(
      "The drawn regions leave no common cells for a cropped CRB.",
      "empty_region_subset"
    ))
  }
  if (length(unlist(entry$settings$included_trajectories, use.names = FALSE))) {
    return(builder_plan_error(
      paste0(
        "Dataset “",
        name,
        "” keeps a region, which cannot be combined with trajectories yet. ",
        "Remove the trajectories or clear the region."
      ),
      "region_subset_with_trajectories"
    ))
  }
  if (builder_region_has_immune(manifest)) {
    return(builder_plan_error(
      paste0(
        "Dataset “",
        name,
        "” keeps a region, which cannot be combined with immune repertoire ",
        "tables yet. Exclude the immune repertoire content or clear the ",
        "region."
      ),
      "region_subset_with_immune_repertoire"
    ))
  }
  NULL
}

.builder_plan_artifact_identity <- function(
  entry,
  included_groups,
  included_projections,
  analyses = character(),
  included_trajectories = list(),
  cell_cycle = character()
) {
  profile <- if (is.list(entry$dataset_profile)) {
    entry$dataset_profile
  } else {
    list()
  }
  identity <- if (is.list(profile$identity)) profile$identity else list()
  settings <- if (is.list(entry$settings)) entry$settings else list()
  feature_record <- function() {
    assays <- profile$assays
    if (!is.list(assays) || !length(assays)) {
      return(identity$features)
    }
    assay <- settings$assay
    layer <- settings$layer
    if (
      !is.character(assay) ||
        length(assay) != 1L ||
        is.na(assay) ||
        !is.character(layer) ||
        length(layer) != 1L ||
        is.na(layer)
    ) {
      stop("invalid_artifact_identity", call. = FALSE)
    }
    record <- assays[[assay]]$layers[[layer]]$features
    if (!is.list(record)) {
      stop("invalid_artifact_identity", call. = FALSE)
    }
    record
  }
  axis_ids <- function(axis) {
    record <- if (identical(axis, "features")) {
      feature_record()
    } else {
      identity[[axis]]
    }
    if (!is.list(record)) {
      stop("invalid_artifact_identity", call. = FALSE)
    }
    compact <- builder_axis_identity_normalize(record$axis_identity)
    if (!is.null(compact)) {
      return(compact)
    }
    values <- record$canonical_ids %||% record$ids
    if (is.null(values)) {
      stop("invalid_artifact_identity", call. = FALSE)
    }
    if (!is.character(values) || anyNA(values)) {
      stop("invalid_artifact_identity", call. = FALSE)
    }
    builder_axis_identity(unname(values))
  }
  levels <- if (is.list(entry$levels)) entry$levels else list()
  group_levels <- lapply(included_groups, function(group) {
    values <- levels[[group]] %||% character()
    if (!is.character(values) || anyNA(values)) character() else unname(values)
  })
  names(group_levels) <- included_groups
  policy <- settings$metadata_policy
  source_metadata <- if (is.list(policy)) {
    policy$retained %||% policy$included %||% character()
  } else {
    character()
  }
  nUMI <- builder_qc_field(settings, entry$profile, "nUMI")
  nGene <- builder_qc_field(settings, entry$profile, "nGene")
  ## "nUMI" and "nGene" are the CRB's own QC columns, filled from the chosen
  ## nUMI/nGene source columns; source columns of those names are not
  ## exported (.addExportMetaData()).
  additional_metadata <- setdiff(
    source_metadata,
    c("cell_barcode", "nUMI", "nGene", included_groups, cell_cycle, nUMI, nGene)
  )
  generated_metadata <- if ("percent_mt_ribo" %in% analyses) {
    c("percent_mt", "percent_ribo")
  } else {
    character()
  }
  metadata <- make.unique(c(
    "cell_barcode",
    included_groups,
    ## Without a chosen QC column the CRB has no such column.
    if (!is.null(nUMI)) "nUMI",
    if (!is.null(nGene)) "nGene",
    setdiff(cell_cycle, included_groups),
    additional_metadata,
    ## The source's own cell_barcode column, renamed by the build.
    if (is.list(policy)) policy$columns$cell_barcode$renamed_to,
    setdiff(generated_metadata, source_metadata)
  ))
  spatial <- if (is.list(profile$spatial)) profile$spatial else list()
  ## `sections` is only the interface preview, capped at a few dozen; the build
  ## writes every section, so the plan expects the full `section_names`. A
  ## profile that kept only the capped preview cannot say what the build will
  ## write: it has to be read again.
  if (
    is.null(spatial[["section_names"]]) &&
      isTRUE(spatial[["sections_truncated"]])
  ) {
    stop("invalid_artifact_identity", call. = FALSE)
  }
  spatial_sections <- .builder_plan_profile_sections(profile)
  list(
    schema_version = 3L,
    cells = axis_ids("cells"),
    features = axis_ids("features"),
    group_levels = group_levels,
    projections = unname(included_projections),
    trajectories = included_trajectories,
    source_metadata = unname(source_metadata),
    metadata = unname(metadata),
    spatial_sections = unname(spatial_sections)
  )
}

.builder_plan_release_manifest <- function(manifests) {
  ids <- unique(unlist(lapply(manifests, names), use.names = FALSE))
  out <- lapply(ids, function(id) {
    entries <- lapply(manifests, function(manifest) manifest[[id]])
    present <- !vapply(entries, is.null, logical(1))
    entries <- entries[present]
    dataset_ids <- names(manifests)[present]
    visible <- vapply(
      entries,
      function(entry) isTRUE(entry$page_visible),
      logical(1)
    )
    candidates <- if (any(visible)) which(visible) else seq_along(entries)
    rank <- c(
      blocking = 5L,
      checking = 4L,
      attention = 3L,
      valid = 2L,
      not_applicable = 1L
    )
    statuses <- vapply(entries, `[[`, "", "status")
    exemplar <- candidates[[which.max(unname(rank[statuses[candidates]]))]]
    record <- entries[[exemplar]]
    if (.builder_plan_has_reference(record)) {
      stop("unsafe_reference", call. = FALSE)
    }
    record$page_visible <- any(visible)
    record$dataset_ids <- dataset_ids
    record$dataset_entries <- entries
    if (length(entries) > 1L) {
      record$evidence <- lapply(entries, `[[`, "evidence")
      names(record$evidence) <- dataset_ids
    }
    record
  })
  names(out) <- ids
  out
}
