## Unified Spatial Data Model — Single Authoritative Contract & Validator.
##
## Keep this file PURE BASE R (base + tools + stats + utils only): the runtime
## copy in `inst/viewer/core/spatial_model.R` is sourced by self-contained
## `createShinyApp()` bundles where the CerebroNexus package namespace is not
## loaded.
##
## Core invariants:
## 1. Canonical 1:1 observation cardinality (`cardinality = "1:1_canonical"`).
##    Each row in `observations` has a stable cross-section `observation_id`,
##    explicit `entity_type`, `section_id`, `local_id`, and `raw_barcode`.
##    Any upstream aggregation/filtering from raw physical entities MUST be
##    recorded in `provenance$ingestion`.
## 2. `coord_systems` is a manifest-level coordinate-system registry (id, unit,
##    axis_orientation, canonical, supported_transforms, source). Alternate
##    coordinate systems never silently overwrite canonical coordinates.
## 3. View filtering (`spatialModelViewMask`) and hard subsetting
##    (`spatialModelHardSubset`) are distinct operations: view filters return
##    an observation mask and mark derived artifacts `stale_for_view_mask`
##    without mutating data; hard cuts produce a new revision, update
##    `cell_fingerprint` with `previous` + `change_reason`, prune attachments,
##    and invalidate dependent derived artifacts.
## 4. Per-observation measurements are described by versioned descriptors
##    (dtype, unit, range, direction, scale/quantization, missing_semantics,
##    filter_contract, capabilities) rather than untyped column role tags.
## 5. `cell_attachments` stores ONLY manifests (sidecar or lazy legacy ref),
##    never eager base64 blobs in new objects, and forbids dangling
##    `observation_id` references.
## 6. `extensions` distinguish `required = TRUE` (unknown -> hard error) from
##    `required = FALSE` (unknown -> tolerated).

CEREBRO_SPATIAL_MODEL_VERSION <- "0.1.0"

.sm0_valid_entity_types <- function() {
  c("cell", "nucleus", "spot", "bead", "bin")
}

.sm0_valid_dtypes <- function() {
  c("double", "integer", "factor", "character", "logical")
}

.sm0_valid_directions <- function() {
  c("higher_is_better", "lower_is_better", "neutral")
}

.sm0_valid_scales <- function() {
  c("raw", "quantized_uint8")
}

.sm0_valid_filter_contracts <- function() {
  c("view_mask_only", "hard_subset_recompute", "none")
}

.sm0_valid_transforms <- function() {
  c("rigid", "scale", "axis_flip", "transpose")
}

.sm0_known_extensions <- function() {
  c(
    "cerebro.spatial.trekker_positioning",
    "cerebro.spatial.histology_alignment"
  )
}

.sm0_non_empty_scalar_chr <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

.sm0_md5_lines <- function(lines) {
  tmp <- tempfile("sm0-hash-")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(charToRaw(paste(as.character(lines), collapse = "\n")), tmp)
  unname(as.character(tools::md5sum(tmp)))
}

#' Build a stable cross-section observation ID from section and local ID.
spatialModelObservationId <- function(section_id, local_id) {
  sec <- as.character(section_id)
  loc <- as.character(local_id)
  if (length(sec) == 1L && length(loc) > 1L) {
    sec <- rep(sec, length(loc))
  }
  if (length(sec) != length(loc)) {
    stop("`section_id` and `local_id` must have matching lengths.", call. = FALSE)
  }
  paste0(sec, "::", loc)
}

#' Compute a deterministic fingerprint for the canonical observation set,
#' optional coordinate hash, and optional expression matrix hash. Changes
#' whenever logical membership, canonical coordinates, or expression values
#' change.
spatialModelFingerprint <- function(
  observation_ids,
  coord_hash = NULL,
  expression_hash = NULL,
  previous = NULL,
  change_reason = NULL,
  algorithm = "md5-sorted"
) {
  ids <- sort(as.character(observation_ids))
  payload <- c(
    paste0("alg:", algorithm),
    paste0("n:", length(ids)),
    if (.sm0_non_empty_scalar_chr(coord_hash)) paste0("coord:", coord_hash) else "coord:none",
    if (.sm0_non_empty_scalar_chr(expression_hash)) paste0("expr:", expression_hash) else "expr:none",
    ids
  )
  list(
    algorithm = algorithm,
    value = .sm0_md5_lines(payload),
    previous = previous,
    change_reason = change_reason,
    inputs = list(
      n_observations = length(ids),
      coord_hash = coord_hash,
      expression_hash = expression_hash
    )
  )
}

#' Update expression hash on a model, bumping revision and invalidating any
#' derived artifacts whose `depends_on$expression_hash` no longer matches.
spatialModelUpdateExpressionHash <- function(
  model,
  expression_hash,
  reason = "expression_updated"
) {
  out <- model
  out$revision <- as.integer(model$revision) + 1L
  out$cell_fingerprint <- spatialModelFingerprint(
    observation_ids = out$observations$observation_id,
    coord_hash = model$cell_fingerprint$inputs$coord_hash,
    expression_hash = expression_hash,
    previous = model$cell_fingerprint$value,
    change_reason = reason
  )
  out$derived_artifacts <- lapply(out$derived_artifacts, function(art) {
    if (is.list(art) && is.list(art$depends_on)) {
      old_eh <- art$depends_on$expression_hash
      if (!is.null(old_eh) && !identical(old_eh, expression_hash)) {
        art$status <- "invalidated"
        art$invalidation_reason <- reason
      }
    }
    art
  })
  out
}

#' Compute a deterministic hash of canonical coordinates across sections
#' (rounded to fixed tolerance so serialization noise does not churn hashes).
spatialModelCoordHash <- function(sections, digits = 4L) {
  sec_names <- sort(names(sections))
  lines <- character()
  for (nm in sec_names) {
    sec <- sections[[nm]]
    coords <- sec$coordinates
    if (is.data.frame(coords) && nrow(coords)) {
      ord <- order(as.character(coords$observation_id))
      coords <- coords[ord, , drop = FALSE]
      lines <- c(
        lines,
        paste0("sec:", nm, "|cs:", sec$canonical_coord_system),
        sprintf(
          "%s:%.4f:%.4f",
          as.character(coords$observation_id),
          round(as.numeric(coords$x), digits),
          round(as.numeric(coords$y), digits)
        )
      )
    }
  }
  .sm0_md5_lines(lines)
}

#' Construct a measurement descriptor.
spatialModelMeasurementDescriptor <- function(
  id,
  column,
  dtype = "double",
  namespace = "cerebro.core",
  unit = NULL,
  range = NULL,
  direction = "neutral",
  scale = "raw",
  quantization = NULL,
  capabilities = c("color"),
  filter_contract = "view_mask_only",
  label = id,
  description = ""
) {
  list(
    id = id,
    namespace = namespace,
    column = column,
    dtype = dtype,
    unit = unit,
    range = range,
    direction = direction,
    scale = scale,
    quantization = quantization,
    capabilities = unique(as.character(capabilities)),
    filter_contract = filter_contract,
    label = label,
    description = description
  )
}

#' Construct a coordinate-system registry entry.
spatialModelCoordSystem <- function(
  id,
  unit = "um",
  axis_orientation = c("x_right", "y_up"),
  canonical = TRUE,
  source = "unspecified"
) {
  list(
    id = id,
    unit = unit,
    axis_orientation = as.character(axis_orientation),
    canonical = isTRUE(canonical),
    source = source
  )
}

#' Construct an assay / feature-space descriptor (supports multi-omics: RNA,
#' protein, metabolite, ATAC, etc.).
spatialModelAssayDescriptor <- function(
  id,
  modality = "rna",
  feature_namespace = "gene_symbol",
  value_type = "counts_or_lognorm",
  unit = "umi",
  n_features = NA_integer_,
  expression_hash = NULL
) {
  list(
    id = id,
    modality = modality,
    feature_namespace = feature_namespace,
    value_type = value_type,
    unit = unit,
    n_features = as.integer(n_features),
    expression_hash = expression_hash
  )
}

#' Construct an empty or populated source_manifest data.frame recording all
#' input files (parsed and unparsed) for full provenance traceability.
spatialModelSourceManifest <- function(
  path = character(),
  size_bytes = numeric(),
  md5 = character(),
  role = character(),
  parsed = logical(),
  reason = character()
) {
  data.frame(
    path = as.character(path),
    size_bytes = as.numeric(size_bytes),
    md5 = as.character(md5),
    role = as.character(role),
    parsed = as.logical(parsed),
    reason = as.character(reason),
    stringsAsFactors = FALSE
  )
}

#' Validate a Unified Spatial Data Model object.
#' Returns list(valid = logical(1), errors = character(), warnings = character()).
validateSpatialModel <- function(
  model,
  known_extensions = .sm0_known_extensions(),
  coord_tolerance = 1e-6
) {
  errors <- character()
  warnings <- character()
  add_err <- function(code, msg) {
    errors <<- c(errors, paste0("[", code, "] ", msg))
  }
  add_warn <- function(code, msg) {
    warnings <<- c(warnings, paste0("[", code, "] ", msg))
  }

  if (!is.list(model) || is.object(model)) {
    add_err("invalid_root", "Model must be a plain list.")
    return(list(valid = FALSE, errors = errors, warnings = warnings))
  }

  required_top <- c(
    "schema_version",
    "dataset_id",
    "revision",
    "provenance",
    "cell_fingerprint",
    "observations",
    "coord_systems",
    "sections",
    "measurements",
    "derived_artifacts",
    "cell_attachments",
    "extensions"
  )
  missing_top <- setdiff(required_top, names(model))
  if (length(missing_top)) {
    add_err(
      "missing_top_fields",
      paste("Missing required top-level fields:", paste(missing_top, collapse = ", "))
    )
    return(list(valid = FALSE, errors = errors, warnings = warnings))
  }

  if (!identical(model$schema_version, CEREBRO_SPATIAL_MODEL_VERSION)) {
    add_err(
      "unsupported_schema_version",
      paste0(
        "Unsupported schema_version `",
        as.character(model$schema_version)[1L],
        "` (expected `",
        CEREBRO_SPATIAL_MODEL_VERSION,
        "`)."
      )
    )
  }
  if (!.sm0_non_empty_scalar_chr(model$dataset_id)) {
    add_err("invalid_dataset_id", "dataset_id must be a non-empty string.")
  }
  if (!is.numeric(model$revision) || length(model$revision) != 1L || is.na(model$revision) || model$revision < 1) {
    add_err("invalid_revision", "revision must be a positive integer.")
  }

  ## 1. Observations & stable observation_id
  obs <- model$observations
  obs_ids <- character()
  if (!is.data.frame(obs)) {
    add_err("invalid_observations", "observations must be a data.frame.")
  } else {
    req_obs_cols <- c("observation_id", "section_id", "local_id", "raw_barcode", "entity_type")
    miss_obs <- setdiff(req_obs_cols, colnames(obs))
    if (length(miss_obs)) {
      add_err(
        "missing_observation_columns",
        paste("observations missing required columns:", paste(miss_obs, collapse = ", "))
      )
    } else {
      obs_ids <- as.character(obs$observation_id)
      if (!length(obs_ids)) {
        add_err("empty_observations", "observations must contain at least one row.")
      }
      if (anyNA(obs_ids) || any(!nzchar(trimws(obs_ids)))) {
        add_err("blank_observation_id", "observations contains blank or NA observation_id.")
      }
      if (anyDuplicated(obs_ids)) {
        add_err("duplicate_observation_id", "observations contains duplicate observation_id values.")
      }
      sec_bc <- paste0(as.character(obs$section_id), "\t", as.character(obs$raw_barcode))
      if (anyDuplicated(sec_bc)) {
        add_err(
          "duplicate_barcode",
          "observations contains duplicate (section_id, raw_barcode) pairs."
        )
      }
      bad_entity <- setdiff(unique(as.character(obs$entity_type)), .sm0_valid_entity_types())
      if (length(bad_entity)) {
        add_err(
          "invalid_entity_type",
          paste("Unknown entity_type:", paste(bad_entity, collapse = ", "))
        )
      }
    }
  }

  ## 2. Provenance (ingestion aggregation/drop audit)
  prov <- model$provenance
  if (!is.list(prov) || !is.list(prov$ingestion)) {
    add_err("missing_ingestion_provenance", "provenance$ingestion must be a list.")
  } else if (!.sm0_non_empty_scalar_chr(prov$ingestion$source_type)) {
    add_err("missing_source_type", "provenance$ingestion$source_type is required.")
  }

  ## 3. Coordinate systems registry
  cs_reg <- model$coord_systems
  if (!is.list(cs_reg) || !length(cs_reg) || is.null(names(cs_reg))) {
    add_err("invalid_coord_systems", "coord_systems must be a non-empty named list.")
  } else {
    for (nm in names(cs_reg)) {
      entry <- cs_reg[[nm]]
      if (!is.list(entry) || !identical(entry$id, nm)) {
        add_err("invalid_coord_system_entry", paste0("coord_system `", nm, "` must have matching id."))
        next
      }
      if (!.sm0_non_empty_scalar_chr(entry$unit)) {
        add_err("invalid_coord_system_unit", paste0("coord_system `", nm, "` missing unit."))
      }
      if (!is.character(entry$axis_orientation) || length(entry$axis_orientation) != 2L) {
        add_err("invalid_axis_orientation", paste0("coord_system `", nm, "` must declare 2 axis_orientation strings."))
      }
      bad_tr <- setdiff(as.character(entry$supported_transforms), .sm0_valid_transforms())
      if (length(bad_tr)) {
        add_err(
          "unsupported_transform",
          paste0("coord_system `", nm, "` has unsupported transforms: ", paste(bad_tr, collapse = ", "))
        )
      }
    }
  }

  ## 4. Sections & coordinates
  sections <- model$sections
  if (!is.list(sections) || !length(sections) || is.null(names(sections))) {
    add_err("invalid_sections", "sections must be a non-empty named list.")
  } else {
    for (sec_id in names(sections)) {
      sec <- sections[[sec_id]]
      if (!is.list(sec)) {
        add_err("invalid_section", paste0("section `", sec_id, "` must be a list."))
        next
      }
      canon_cs <- sec$canonical_coord_system
      if (!.sm0_non_empty_scalar_chr(canon_cs) || !(canon_cs %in% names(cs_reg))) {
        add_err(
          "unregistered_coord_system",
          paste0("section `", sec_id, "` references unregistered canonical_coord_system `", as.character(canon_cs)[1L], "`.")
        )
      }
      coords <- sec$coordinates
      if (!is.data.frame(coords) || !all(c("observation_id", "x", "y") %in% colnames(coords))) {
        add_err(
          "invalid_section_coordinates",
          paste0("section `", sec_id, "` coordinates must be a data.frame with observation_id, x, y.")
        )
        next
      }
      c_ids <- as.character(coords$observation_id)
      if (anyDuplicated(c_ids)) {
        add_err("duplicate_coord_observation_id", paste0("section `", sec_id, "` has duplicate observation_id in coordinates."))
      }
      if (length(obs_ids) && any(!(c_ids %in% obs_ids))) {
        add_err("dangling_coordinate_observation", paste0("section `", sec_id, "` coordinates reference unknown observation_id."))
      }
      if (!is.numeric(coords$x) || !is.numeric(coords$y) || any(!is.finite(coords$x)) || any(!is.finite(coords$y))) {
        add_err("non_finite_coordinates", paste0("section `", sec_id, "` has non-finite coordinates."))
      }
      ## Alternate coordinate systems must be registered and never silently
      ## conflict if claiming the canonical_coord_system id.
      if (is.list(sec$alternate_coords) && length(sec$alternate_coords)) {
        for (alt_cs in names(sec$alternate_coords)) {
          if (!(alt_cs %in% names(cs_reg))) {
            add_err(
              "unregistered_alternate_coord_system",
              paste0("section `", sec_id, "` alternate_coords references unregistered `", alt_cs, "`.")
            )
            next
          }
          alt_df <- sec$alternate_coords[[alt_cs]]
          if (!is.data.frame(alt_df) || !all(c("observation_id", "x", "y") %in% colnames(alt_df))) {
            add_err("invalid_alternate_coords", paste0("section `", sec_id, "` alternate_coords `", alt_cs, "` malformed."))
            next
          }
          if (identical(alt_cs, canon_cs)) {
            ## Same coord system cannot disagree with canonical coords beyond tolerance.
            idx <- match(alt_df$observation_id, coords$observation_id)
            if (anyNA(idx) ||
                max(abs(alt_df$x - coords$x[idx])) > coord_tolerance ||
                max(abs(alt_df$y - coords$y[idx])) > coord_tolerance) {
              add_err(
                "coordinate_conflict",
                paste0("section `", sec_id, "` has conflicting coordinates in coord_system `", alt_cs, "`.")
              )
            }
          }
        }
      }
    }
  }

  ## 5. Measurement descriptors
  meas <- model$measurements
  if (!is.list(meas)) {
    add_err("invalid_measurements", "measurements must be a list.")
  } else if (length(meas)) {
    for (nm in names(meas)) {
      d <- meas[[nm]]
      if (!is.list(d) || !identical(d$id, nm)) {
        add_err("invalid_measurement_descriptor", paste0("measurement `", nm, "` missing matching id."))
        next
      }
      if (!(d$dtype %in% .sm0_valid_dtypes())) {
        add_err("invalid_measurement_dtype", paste0("measurement `", nm, "` has invalid dtype."))
      }
      if (!(d$direction %in% .sm0_valid_directions())) {
        add_err("invalid_measurement_direction", paste0("measurement `", nm, "` has invalid direction."))
      }
      if (!(d$scale %in% .sm0_valid_scales())) {
        add_err("invalid_measurement_scale", paste0("measurement `", nm, "` has invalid scale."))
      }
      if (identical(d$scale, "quantized_uint8") && (!is.list(d$quantization) || is.null(d$quantization$method))) {
        add_err("missing_quantization_metadata", paste0("quantized measurement `", nm, "` must declare quantization metadata."))
      }
      if (!(d$filter_contract %in% .sm0_valid_filter_contracts())) {
        add_err("invalid_filter_contract", paste0("measurement `", nm, "` has invalid filter_contract."))
      }
      if (is.data.frame(obs) && !(d$column %in% colnames(obs))) {
        add_err("missing_measurement_column", paste0("measurement `", nm, "` references missing column `", d$column, "`."))
      } else if (is.data.frame(obs) && nrow(obs)) {
        col_val <- obs[[d$column]]
        dtype_ok <- switch(
          d$dtype,
          double = is.numeric(col_val),
          integer = is.integer(col_val) || (is.numeric(col_val) && all(is.na(col_val) | (is.finite(col_val) & abs(col_val - round(col_val)) < 1e-8))),
          character = is.character(col_val),
          factor = is.factor(col_val) || is.character(col_val),
          logical = is.logical(col_val),
          FALSE
        )
        if (!isTRUE(dtype_ok)) {
          add_err(
            "measurement_dtype_mismatch",
            paste0("measurement `", nm, "` declares dtype `", d$dtype, "` but column `", d$column, "` is `", class(col_val)[1L], "`.")
          )
        }
        if (isTRUE(dtype_ok) && is.numeric(col_val) && is.numeric(d$range) && length(d$range) == 2L && all(is.finite(d$range))) {
          fin <- col_val[is.finite(col_val)]
          if (length(fin) && (min(fin) < d$range[1L] - 1e-6 || max(fin) > d$range[2L] + 1e-6)) {
            add_err(
              "measurement_range_violation",
              paste0("measurement `", nm, "` values [", signif(min(fin), 4), ", ", signif(max(fin), 4), "] exceed declared range [", d$range[1L], ", ", d$range[2L], "].")
            )
          }
        }
      }
    }
  }

  ## 6. Derived artifacts (provenance & status)
  arts <- model$derived_artifacts
  if (!is.list(arts)) {
    add_err("invalid_derived_artifacts", "derived_artifacts must be a list.")
  } else if (length(arts)) {
    for (nm in names(arts)) {
      a <- arts[[nm]]
      if (!is.list(a) || !is.list(a$depends_on) || !(.sm0_non_empty_scalar_chr(a$status))) {
        add_err("invalid_derived_artifact", paste0("derived_artifact `", nm, "` must declare depends_on and status."))
      }
    }
  }

  ## 7. Cell attachments (manifest only, no dangling observation_ids)
  atts <- model$cell_attachments
  if (!is.data.frame(atts)) {
    add_err("invalid_cell_attachments", "cell_attachments must be a data.frame manifest.")
  } else if (nrow(atts)) {
    req_att_cols <- c("attachment_id", "observation_id", "section_id", "media_type", "storage")
    miss_att <- setdiff(req_att_cols, colnames(atts))
    if (length(miss_att)) {
      add_err("missing_attachment_columns", paste("cell_attachments missing:", paste(miss_att, collapse = ", ")))
    } else {
      if (anyDuplicated(atts$attachment_id)) {
        add_err("duplicate_attachment_id", "cell_attachments has duplicate attachment_id.")
      }
      if (length(obs_ids) && any(!(as.character(atts$observation_id) %in% obs_ids))) {
        add_err("dangling_attachment", "cell_attachments contains observation_id not present in observations.")
      }
      bad_storage <- setdiff(unique(as.character(atts$storage)), c("sidecar", "legacy_embedded_ref"))
      if (length(bad_storage)) {
        add_err(
          "invalid_attachment_storage",
          paste("cell_attachments storage must be 'sidecar' or 'legacy_embedded_ref', got:", paste(bad_storage, collapse = ", "))
        )
      }
      if ("data_uri" %in% colnames(atts)) {
        add_err("embedded_base64_forbidden", "cell_attachments manifest must not embed raw data_uri payloads.")
      }
    }
  }

  ## 8. Extensions (unknown required -> fail; unknown optional -> warn)
  exts <- model$extensions
  if (!is.list(exts)) {
    add_err("invalid_extensions", "extensions must be a list.")
  } else if (length(exts)) {
    for (nm in names(exts)) {
      ext <- exts[[nm]]
      if (!is.list(ext) || !.sm0_non_empty_scalar_chr(ext$namespace) || !.sm0_non_empty_scalar_chr(ext$schema_version)) {
        add_err("invalid_extension_entry", paste0("extension `", nm, "` must declare namespace and schema_version."))
        next
      }
      if (!(ext$namespace %in% known_extensions)) {
        if (isTRUE(ext$required)) {
          add_err("unknown_required_extension", paste0("Unknown required extension `", ext$namespace, "`."))
        } else {
          add_warn("unknown_optional_extension", paste0("Ignoring unknown optional extension `", ext$namespace, "`."))
        }
      }
    }
  }

  ## 9. Cell fingerprint consistency
  fp <- model$cell_fingerprint
  if (!is.list(fp) || !.sm0_non_empty_scalar_chr(fp$value) || !.sm0_non_empty_scalar_chr(fp$algorithm)) {
    add_err("invalid_fingerprint", "cell_fingerprint must be a list with algorithm and value.")
  }

  ## 10. Optional first-class source_manifest, assays, and relations
  if (!is.null(model$source_manifest)) {
    smf <- model$source_manifest
    req_smf <- c("path", "size_bytes", "role", "parsed", "reason")
    if (!is.data.frame(smf) || !all(req_smf %in% colnames(smf))) {
      add_err("invalid_source_manifest", "source_manifest must be a data.frame with path, size_bytes, role, parsed, reason.")
    }
  }
  if (!is.null(model$assays)) {
    if (!is.list(model$assays)) {
      add_err("invalid_assays", "assays must be a named list of assay descriptors.")
    } else if (length(model$assays)) {
      valid_mod <- c("rna", "protein", "metabolite", "atac", "other")
      for (anm in names(model$assays)) {
        a <- model$assays[[anm]]
        if (!is.list(a) || !identical(a$id, anm) || !(a$modality %in% valid_mod)) {
          add_err("invalid_assay_descriptor", paste0("assay `", anm, "` must have matching id and valid modality."))
        }
      }
    }
  }
  if (!is.null(model$relations) && !is.list(model$relations)) {
    add_err("invalid_relations", "relations must be a list.")
  }

  list(valid = length(errors) == 0L, errors = errors, warnings = warnings)
}

#' Selective columnar reader contract for observations.
#' Works on in-memory data.frames or custom columnar reader callbacks without
#' hydrating unused columns.
spatialModelReadColumns <- function(model, columns, observation_ids = NULL) {
  cols <- unique(as.character(columns))
  if (is.function(model$columnar_reader)) {
    return(model$columnar_reader(cols, observation_ids))
  }
  obs <- model$observations
  missing <- setdiff(cols, colnames(obs))
  if (length(missing)) {
    stop("Requested columns not found: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (is.null(observation_ids)) {
    return(obs[, cols, drop = FALSE])
  }
  idx <- match(as.character(observation_ids), as.character(obs$observation_id))
  if (anyNA(idx)) {
    stop("Requested observation_ids not found.", call. = FALSE)
  }
  obs[idx, cols, drop = FALSE]
}

#' View-level filtering (non-destructive).
#' Returns an observation mask and marks derived artifacts as
#' `stale_for_view_mask` without mutating the underlying model.
spatialModelViewMask <- function(model, predicates) {
  obs <- model$observations
  mask <- rep(TRUE, nrow(obs))
  applied <- list()
  for (meas_id in names(predicates)) {
    desc <- model$measurements[[meas_id]]
    if (is.null(desc)) {
      stop("Unknown measurement descriptor `", meas_id, "`.", call. = FALSE)
    }
    if (!identical(desc$filter_contract, "view_mask_only")) {
      stop(
        "Measurement `",
        meas_id,
        "` has filter_contract `",
        desc$filter_contract,
        "` and cannot be used as a view mask.",
        call. = FALSE
      )
    }
    rule <- predicates[[meas_id]]
    vals <- spatialModelReadColumns(model, desc$column)[[1L]]
    keep <- rep(TRUE, length(vals))
    if (!is.null(rule$min)) {
      keep <- keep & !is.na(vals) & vals >= rule$min
    }
    if (!is.null(rule$max)) {
      keep <- keep & !is.na(vals) & vals <= rule$max
    }
    if (!is.null(rule$values)) {
      keep <- keep & !is.na(vals) & (vals %in% rule$values)
    }
    mask <- mask & keep
    applied[[meas_id]] <- rule
  }
  artifact_status <- lapply(model$derived_artifacts, function(a) {
    if (all(mask)) a$status else "stale_for_view_mask"
  })
  list(
    mask = mask,
    kept_observation_ids = as.character(obs$observation_id[mask]),
    n_kept = sum(mask),
    n_total = length(mask),
    predicates = applied,
    artifact_status = artifact_status
  )
}

## Pure base R ray-casting point-in-polygon helper (for hard region subsetting).
.sm0_points_in_polygon <- function(x, y, px, py) {
  n <- length(px)
  if (n < 3L) {
    return(rep(FALSE, length(x)))
  }
  inside <- rep(FALSE, length(x))
  j <- n
  for (i in seq_len(n)) {
    xi <- px[[i]]
    yi <- py[[i]]
    xj <- px[[j]]
    yj <- py[[j]]
    cond <- ((yi > y) != (yj > y)) &
      (x < (xj - xi) * (y - yi) / ((yj - yi) + 0.0) + xi)
    inside[cond] <- !inside[cond]
    j <- i
  }
  inside
}

#' Hard dataset subsetting by drawn polygons in a section's canonical
#' coordinate system. Produces a NEW revision, updates `cell_fingerprint` with
#' `previous` + `change_reason`, prunes `cell_attachments`, and invalidates
#' dependent `derived_artifacts`.
spatialModelHardSubset <- function(
  model,
  section_id,
  polygons,
  reason = "region_subset"
) {
  if (!(section_id %in% names(model$sections))) {
    stop("Unknown section `", section_id, "`.", call. = FALSE)
  }
  sec <- model$sections[[section_id]]
  coords <- sec$coordinates
  inside <- rep(FALSE, nrow(coords))
  for (poly in polygons) {
    inside <- inside | .sm0_points_in_polygon(coords$x, coords$y, poly$x, poly$y)
  }
  if (!any(inside)) {
    stop("Region subset in section `", section_id, "` keeps zero observations.", call. = FALSE)
  }
  dropped_ids <- as.character(coords$observation_id[!inside])
  keep_obs <- !(as.character(model$observations$observation_id) %in% dropped_ids)

  out <- model
  out$revision <- as.integer(model$revision) + 1L
  out$observations <- model$observations[keep_obs, , drop = FALSE]
  rownames(out$observations) <- NULL
  kept_ids <- as.character(out$observations$observation_id)

  ## Subset section coordinates and alternate coords
  for (nm in names(out$sections)) {
    s <- out$sections[[nm]]
    s$coordinates <- s$coordinates[
      as.character(s$coordinates$observation_id) %in% kept_ids,
      ,
      drop = FALSE
    ]
    rownames(s$coordinates) <- NULL
    if (is.list(s$alternate_coords) && length(s$alternate_coords)) {
      s$alternate_coords <- lapply(s$alternate_coords, function(df) {
        sub <- df[as.character(df$observation_id) %in% kept_ids, , drop = FALSE]
        rownames(sub) <- NULL
        sub
      })
    }
    out$sections[[nm]] <- s
  }

  ## Prune cell_attachments so no dangling references remain
  if (nrow(out$cell_attachments)) {
    out$cell_attachments <- out$cell_attachments[
      as.character(out$cell_attachments$observation_id) %in% kept_ids,
      ,
      drop = FALSE
    ]
    rownames(out$cell_attachments) <- NULL
  }

  ## Recompute honest fingerprint & record previous + change_reason
  new_coord_hash <- spatialModelCoordHash(out$sections)
  out$cell_fingerprint <- spatialModelFingerprint(
    observation_ids = kept_ids,
    coord_hash = new_coord_hash,
    previous = model$cell_fingerprint$value,
    change_reason = paste0(reason, ":", section_id)
  )

  ## Invalidate derived artifacts whose dependency fingerprint changed
  out$derived_artifacts <- lapply(out$derived_artifacts, function(art) {
    if (!identical(art$depends_on$observation_fingerprint, out$cell_fingerprint$value)) {
      art$status <- "invalidated"
      art$invalidation_reason <- paste0(reason, ":", section_id)
    }
    art
  })

  out$provenance$transforms <- c(
    out$provenance$transforms,
    list(list(
      op = reason,
      section_id = section_id,
      coord_system = sec$canonical_coord_system,
      dropped_count = length(dropped_ids),
      kept_count = length(kept_ids),
      previous_fingerprint = model$cell_fingerprint$value,
      new_fingerprint = out$cell_fingerprint$value
    ))
  )
  out
}

#' Read-only, idempotent adapter projecting a legacy Cerebro (.crb) object
#' (including legacy `crb$trekker` or standard `crb$spatial`) into the
#' Unified Spatial Data Model without mutating `crb` in place and without
#' eagerly decoding base64 evidence images.
spatialModelFromLegacyCerebro <- function(
  crb,
  dataset_id = NULL,
  coord_tolerance = 1e-4
) {
  if (is.null(crb)) {
    stop("`crb` cannot be NULL.", call. = FALSE)
  }
  exp_info <- tryCatch(crb$getExperiment(), error = function(e) list())
  if (is.null(dataset_id)) {
    dataset_id <- if (.sm0_non_empty_scalar_chr(exp_info$experiment_name)) {
      exp_info$experiment_name
    } else {
      "legacy_cerebro"
    }
  }
  md <- tryCatch(crb$getMetaData(), error = function(e) data.frame())
  tk <- tryCatch(crb$getTrekker(), error = function(e) NULL)
  sp_names <- tryCatch(crb$availableSpatial(), error = function(e) character())

  coord_systems <- list()
  sections <- list()
  measurements <- list()
  derived_artifacts <- list()
  attachments <- data.frame(
    attachment_id = character(),
    observation_id = character(),
    section_id = character(),
    media_type = character(),
    storage = character(),
    legacy_key = character(),
    stringsAsFactors = FALSE
  )
  extensions <- list()
  obs_list <- list()

  if (!is.null(tk)) {
    sec_id <- "trekker"
    cs_id <- "trekker_legacy_canonical"
    coord_systems[[cs_id]] <- spatialModelCoordSystem(
      id = cs_id,
      unit = "um",
      axis_orientation = c("x_right", "y_up"),
      canonical = TRUE,
      source = if (is.list(tk$meta) && .sm0_non_empty_scalar_chr(tk$meta$coord_source)) {
        tk$meta$coord_source
      } else {
        "legacy_crb_trekker"
      }
    )
    barcodes <- as.character(tk$barcodes)
    obs_ids <- spatialModelObservationId(sec_id, barcodes)
    obs_df <- data.frame(
      observation_id = obs_ids,
      section_id = rep(sec_id, length(barcodes)),
      local_id = barcodes,
      raw_barcode = barcodes,
      entity_type = rep("nucleus", length(barcodes)),
      stringsAsFactors = FALSE
    )
    if (!is.null(tk$clusters) && !is.null(tk$celltype)) {
      cl <- as.integer(tk$clusters)
      obs_df$cluster <- cl
      obs_df$cell_type <- as.character(tk$celltype[cl + 1L])
    }
    ## Quantized legacy fields -> preserve quantization metadata honestly
    if (is.list(tk$fields)) {
      for (fnm in names(tk$fields)) {
        f <- tk$fields[[fnm]]
        if (!is.list(f) || length(f$v) != length(barcodes)) {
          next
        }
        mn <- if (is.null(f$min)) 0 else as.numeric(f$min)
        mx <- if (is.null(f$max)) 1 else as.numeric(f$max)
        obs_df[[fnm]] <- mn + (as.numeric(f$v) / 255) * (mx - mn)
        measurements[[fnm]] <- spatialModelMeasurementDescriptor(
          id = fnm,
          column = fnm,
          dtype = "double",
          namespace = "cerebro.spatial",
          range = c(mn, mx),
          direction = if (identical(fnm, "position_confidence")) "higher_is_better" else "neutral",
          scale = "quantized_uint8",
          quantization = list(min = mn, max = mx, bits = 8L, method = "linear_uint8_legacy"),
          capabilities = if (identical(fnm, "position_confidence")) c("color", "filter", "uncertainty") else c("color"),
          filter_contract = "view_mask_only",
          label = if (.sm0_non_empty_scalar_chr(f$label)) f$label else fnm,
          description = if (.sm0_non_empty_scalar_chr(f$desc)) f$desc else ""
        )
      }
    }
    if (is.list(tk$conf) && length(tk$conf$prop_top) == length(barcodes)) {
      obs_df$conf_prop_top <- as.numeric(tk$conf$prop_top)
      measurements[["conf_prop_top"]] <- spatialModelMeasurementDescriptor(
        id = "conf_prop_top",
        column = "conf_prop_top",
        dtype = "double",
        namespace = "cerebro.spatial.trekker_positioning",
        range = c(0, 1),
        direction = "higher_is_better",
        scale = "raw",
        capabilities = c("color", "filter", "uncertainty"),
        filter_contract = "view_mask_only",
        label = "Top bead-cluster UMI share"
      )
    }
    coords_df <- data.frame(
      observation_id = obs_ids,
      x = as.numeric(tk$x),
      y = as.numeric(tk$y),
      stringsAsFactors = FALSE
    )
    ## Detect coordinate conflict if legacy crb$spatial ALSO has a "trekker" section
    if (sec_id %in% sp_names) {
      sp_dat <- crb$getSpatialData(sec_id, hydrate_molecules = FALSE, hydrate_expression = FALSE)
      sp_c <- sp_dat$coordinates
      sp_bc <- if ("cell_barcode" %in% colnames(sp_c)) as.character(sp_c$cell_barcode) else rownames(sp_c)
      common <- intersect(barcodes, sp_bc)
      if (length(common)) {
        i_tk <- match(common, barcodes)
        i_sp <- match(common, sp_bc)
        x_col <- if ("x" %in% colnames(sp_c)) "x" else colnames(sp_c)[1L]
        y_col <- if ("y" %in% colnames(sp_c)) "y" else colnames(sp_c)[2L]
        dx <- max(abs(coords_df$x[i_tk] - as.numeric(sp_c[[x_col]][i_sp])))
        dy <- max(abs(coords_df$y[i_tk] - as.numeric(sp_c[[y_col]][i_sp])))
        if (dx > coord_tolerance || dy > coord_tolerance) {
          stop(
            "Coordinate conflict between legacy `crb$trekker` and `crb$spatial[['trekker']]` (max delta: ",
            signif(max(dx, dy), 4),
            "). Refusing to silently merge.",
            call. = FALSE
          )
        }
      }
    }
    sections[[sec_id]] <- list(
      id = sec_id,
      canonical_coord_system = cs_id,
      coordinates = coords_df,
      alternate_coords = list()
    )
    obs_list[[sec_id]] <- obs_df

    ## Lazy legacy evidence manifest (NEVER eagerly decode base64 here!)
    if (is.list(tk$evidence) && length(tk$evidence)) {
      ev_bcs <- vapply(
        tk$evidence,
        function(e) if (is.null(e$bc)) "" else as.character(e$bc)[1L],
        character(1)
      )
      keep_ev <- nzchar(ev_bcs) & (ev_bcs %in% barcodes)
      if (any(!keep_ev)) {
        stop(
          "Legacy `crb$trekker$evidence` contains unmapped barcodes not in `tk$barcodes`.",
          call. = FALSE
        )
      }
      attachments <- data.frame(
        attachment_id = paste0("legacy_trekker_ev_", seq_along(ev_bcs)),
        observation_id = spatialModelObservationId(sec_id, ev_bcs),
        section_id = rep(sec_id, length(ev_bcs)),
        media_type = rep("image/jpeg", length(ev_bcs)),
        storage = rep("legacy_embedded_ref", length(ev_bcs)),
        legacy_key = ev_bcs,
        stringsAsFactors = FALSE
      )
    }

    extensions[["trekker_positioning"]] <- list(
      namespace = "cerebro.spatial.trekker_positioning",
      schema_version = "0.1.0",
      required = FALSE
    )
  }

  ## Standard spatial sections (skip "trekker" if already projected above)
  for (sec_id in setdiff(sp_names, names(sections))) {
    sp_dat <- crb$getSpatialData(sec_id, hydrate_molecules = FALSE, hydrate_expression = FALSE)
    sp_c <- sp_dat$coordinates
    bc <- if ("cell_barcode" %in% colnames(sp_c)) as.character(sp_c$cell_barcode) else rownames(sp_c)
    x_col <- if ("x" %in% colnames(sp_c)) "x" else if ("imagecol" %in% colnames(sp_c)) "imagecol" else colnames(sp_c)[1L]
    y_col <- if ("y" %in% colnames(sp_c)) "y" else if ("imagerow" %in% colnames(sp_c)) "imagerow" else colnames(sp_c)[2L]
    cs_id <- paste0("spatial_", sec_id, "_canonical")
    coord_systems[[cs_id]] <- spatialModelCoordSystem(
      id = cs_id,
      unit = "px_or_um",
      axis_orientation = c("x_right", "y_up"),
      canonical = TRUE,
      source = paste0("legacy_crb_spatial:", sec_id)
    )
    obs_ids <- spatialModelObservationId(sec_id, bc)
    obs_df <- data.frame(
      observation_id = obs_ids,
      section_id = rep(sec_id, length(bc)),
      local_id = bc,
      raw_barcode = bc,
      entity_type = rep("cell", length(bc)),
      stringsAsFactors = FALSE
    )
    sections[[sec_id]] <- list(
      id = sec_id,
      canonical_coord_system = cs_id,
      coordinates = data.frame(
        observation_id = obs_ids,
        x = as.numeric(sp_c[[x_col]]),
        y = as.numeric(sp_c[[y_col]]),
        stringsAsFactors = FALSE
      ),
      alternate_coords = list()
    )
    obs_list[[sec_id]] <- obs_df
  }

  if (!length(obs_list)) {
    stop("Legacy Cerebro object contains neither spatial nor trekker data.", call. = FALSE)
  }

  ## Row-bind observations across sections, filling missing columns with NA
  all_cols <- unique(unlist(lapply(obs_list, colnames)))
  obs_all <- do.call(
    rbind,
    lapply(obs_list, function(df) {
      for (col in setdiff(all_cols, colnames(df))) {
        df[[col]] <- NA
      }
      df[, all_cols, drop = FALSE]
    })
  )
  rownames(obs_all) <- NULL

  coord_hash <- spatialModelCoordHash(sections)
  old_fp <- tryCatch(crb$cell_fingerprint, error = function(e) NULL)
  fp <- spatialModelFingerprint(
    observation_ids = obs_all$observation_id,
    coord_hash = coord_hash,
    previous = if (.sm0_non_empty_scalar_chr(old_fp)) old_fp else NULL,
    change_reason = "legacy_crb_readonly_projection"
  )

  if (!is.null(tk) && !is.null(tk$moran)) {
    derived_artifacts[["moran_i"]] <- list(
      id = "moran_i",
      kind = "spatial_features",
      section_id = "trekker",
      status = "valid",
      depends_on = list(
        observation_fingerprint = fp$value,
        coord_system = "trekker_legacy_canonical",
        algorithm_version = "vendor_trekker_moransi"
      ),
      payload = tk$moran
    )
  }
  if (!is.null(tk) && !is.null(tk$qc)) {
    derived_artifacts[["trekker_qc"]] <- list(
      id = "trekker_qc",
      kind = "section_qc",
      section_id = "trekker",
      status = "valid",
      depends_on = list(
        observation_fingerprint = fp$value,
        coord_system = "trekker_legacy_canonical",
        algorithm_version = "vendor_trekker_summary"
      ),
      payload = tk$qc
    )
  }

  list(
    schema_version = CEREBRO_SPATIAL_MODEL_VERSION,
    dataset_id = dataset_id,
    revision = 1L,
    provenance = list(
      ingestion = list(
        source_type = if (!is.null(tk)) "legacy_crb_trekker" else "legacy_crb_spatial"
      ),
      transforms = list()
    ),
    cell_fingerprint = fp,
    observations = obs_all,
    coord_systems = coord_systems,
    sections = sections,
    measurements = measurements,
    derived_artifacts = derived_artifacts,
    cell_attachments = attachments,
    extensions = extensions
  )
}
