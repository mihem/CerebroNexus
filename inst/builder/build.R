##----------------------------------------------------------------------------##
## Frozen BuildPlan execution and staged-artifact verification.
##
## The coordinator creates the stage. This module never chooses a publication
## target and never moves an artifact into the final release directory.
##----------------------------------------------------------------------------##

.builder_build_text <- function(value) {
  is.character(value) && length(value) == 1L && !is.na(value) && nzchar(value)
}

builder_build_queue_note <- function(plan) {
  items <- plan$items %||% list()
  reused <- sum(vapply(
    items,
    function(item) is.list(item$reused_artifact %||% NULL),
    logical(1)
  ))
  rebuilding <- length(items) - reused
  parts <- character()
  if (reused > 0L) {
    parts <- c(parts, paste("Reusing", reused, "CRBs"))
  }
  if (rebuilding > 0L) {
    parts <- c(
      parts,
      paste(
        "Building",
        rebuilding,
        if (rebuilding == 1L) "dataset" else "datasets"
      )
    )
  }
  paste0(paste(parts, collapse = " · "), "…")
}

## Session reuse records ----------------------------------------------------
## After a published build, the coordinator's release identity already holds
## the MD5 of every CRB and sidecar, so recording them for the next build
## needs no hashing on the Shiny process.

builder_build_retention_root <- function(root = tempdir()) {
  path <- file.path(root, "builder-reuse")
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, mode = "0700", showWarnings = FALSE)
  }
  if (!dir.exists(path)) {
    return(NULL)
  }
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

.builder_build_published_reuse_record <- function(item, value, prefix) {
  root <- value$release$target %||% ""
  entries <- value$release$identity$entries %||% list()
  verification <- value$verifications[[item$id]] %||% NULL
  built <- value$built[[item$id]] %||% ""
  if (
    !.builder_build_text(root) ||
      !length(entries) ||
      !is.list(verification) ||
      !.builder_build_text(built) ||
      !identical(basename(built), item$filename)
  ) {
    return(NULL)
  }
  files <- entries[vapply(
    entries,
    function(entry) identical(entry$type, "file"),
    logical(1)
  )]
  file_paths <- vapply(files, function(entry) entry$path %||% "", "")
  primary_index <- match(paste0(prefix, item$filename), file_paths)
  primary <- if (is.na(primary_index)) NULL else files[[primary_index]]
  if (!is.list(primary) || !.builder_build_text(primary$md5 %||% "")) {
    return(NULL)
  }
  companions <- builder_verification_companions(item, verification)
  relative <- substring(file_paths, nchar(prefix) + 1L)
  selected <- startsWith(file_paths, prefix) &
    vapply(
      relative,
      function(path) {
        any(path == companions | startsWith(path, paste0(companions, "/")))
      },
      logical(1)
    )
  if (length(companions) && !any(selected)) {
    return(NULL)
  }
  fingerprint <- function(entry) {
    list(md5 = tolower(entry$md5), size = as.double(entry$size))
  }
  list(
    path = file.path(root, primary$path),
    fingerprint = fingerprint(primary),
    members = lapply(unname(which(selected)), function(index) {
      list(
        resolved_path = file.path(root, files[[index]]$path),
        target = relative[[index]],
        fingerprint = fingerprint(files[[index]])
      )
    }),
    verification = verification
  )
}

builder_build_reuse_records <- function(plan, value) {
  if (!inherits(plan, "builder_build_plan") || !is.list(value)) {
    return(list())
  }
  items <- plan$items %||% list()
  names(items) <- vapply(items, `[[`, character(1), "id")
  records <- if (identical(value$state, "needs_decision")) {
    value$retained_artifacts %||% list()
  } else if (
    identical(value$state, "success") &&
      isTRUE(value$published)
  ) {
    prefix <- if (isTRUE(plan$make_app)) "cerebro_app/private-data/" else ""
    Filter(
      Negate(is.null),
      lapply(items, .builder_build_published_reuse_record, value, prefix)
    )
  } else {
    list()
  }
  records <- records[intersect(names(records), names(items))]
  lapply(names(records), function(id) {
    record <- records[[id]]
    verification <- record$verification
    record$verification <- NULL
    list(
      id = id,
      key = builder_plan_reuse_key(items[[id]]),
      record = record,
      md5 = record$fingerprint$md5 %||% NULL,
      verification = verification
    )
  })
}

## The deep read-back opens and hydrates the whole CRB. A reused CRB whose
## copy matched an MD5 already read back against the same expectation in this
## session takes that verification, rebased onto the staged copy, after a
## cheap check that its sidecars are where the record says.
.builder_build_reused_verification <- function(verification, target, item) {
  if (
    !is.list(verification) ||
      !isTRUE(verification$valid) ||
      !.builder_build_text(verification$path %||% "")
  ) {
    return(NULL)
  }
  tryCatch(
    {
      if (identical(item$expression_backend, "h5")) {
        .builder_build_sidecar_path(target, item)
      } else if (length(item$sidecars)) {
        stop("The staged CRB sidecar does not match BuildPlan.", call. = FALSE)
      }
      directory <- dirname(target)
      rebase <- function(path) {
        if (.builder_build_text(path %||% "")) {
          file.path(directory, basename(path))
        } else {
          path
        }
      }
      spatial <- verification$spatial_molecule_backend %||% NULL
      if (!is.null(spatial)) {
        spatial_path <- file.path(directory, spatial$location)
        if (
          !dir.exists(spatial_path) ||
            nzchar(Sys.readlink(spatial_path)) ||
            !.builder_build_path_within(spatial_path, directory)
        ) {
          stop("The reused CRB spatial sidecar is missing.", call. = FALSE)
        }
        verification$spatial_molecule_path <- normalizePath(
          spatial_path,
          winslash = "/",
          mustWork = TRUE
        )
      }
      .builder_build_assert_reused_companions(verification, directory, item)
      verification$path <- target
      verification$file_fingerprint <- .builder_build_runtime_function(
        ".bundlePreflightFingerprint"
      )(target)
      preflight <- verification$bundle_preflight
      if (is.list(preflight)) {
        if (is.list(preflight$spatial_backend)) {
          preflight$spatial_backend$root <- rebase(
            preflight$spatial_backend$root
          )
        }
        if (is.list(preflight$dataset_info)) {
          preflight$dataset_info$path <- target
        }
        verification$bundle_preflight <- preflight
      }
      verification
    },
    error = function(error) NULL
  )
}

.builder_build_progress_phases <- c(
  "datasets",
  "viewer",
  "verify",
  "publish"
)

.builder_build_progress_phase <- function(phase) {
  if (
    !is.character(phase) ||
      length(phase) != 1L ||
      !phase %in% .builder_build_progress_phases
  ) {
    stop("The worker reported an unsupported build phase.", call. = FALSE)
  }
  phase
}

builder_build_progress_note <- function(plan, phase) {
  phase <- .builder_build_progress_phase(phase)
  switch(
    phase,
    datasets = builder_build_queue_note(plan),
    viewer = "Packaging Viewer…",
    verify = "Verifying staged output…",
    publish = "Publishing release atomically…"
  )
}

## Progress records are either a bare phase (settlement) or a detail record
## naming the dataset and step, so the overlay can say what is running.
.builder_build_progress_detail_fields <- c(
  "dataset_index",
  "dataset_count",
  "dataset_name",
  "step_label",
  "step_index",
  "step_count",
  "steps_done",
  "steps_total",
  "started_at"
)

.builder_build_progress_record <- function(phase, detail = NULL) {
  if (!is.list(detail) || !length(detail)) {
    return(phase)
  }
  text <- function(value) {
    if (.builder_build_text(value)) substr(value, 1L, 200L) else NULL
  }
  count <- function(value) {
    value <- suppressWarnings(as.integer(value))
    if (length(value) == 1L && !is.na(value) && value >= 0L) value else NULL
  }
  started <- suppressWarnings(as.numeric(detail$started_at))
  record <- list(
    schema_version = 1L,
    phase = phase,
    dataset_index = count(detail$dataset_index),
    dataset_count = count(detail$dataset_count),
    dataset_name = text(detail$dataset_name),
    step_label = text(detail$step_label),
    step_index = count(detail$step_index),
    step_count = count(detail$step_count),
    steps_done = count(detail$steps_done),
    steps_total = count(detail$steps_total),
    started_at = if (length(started) == 1L && is.finite(started)) {
      started
    } else {
      NULL
    }
  )
  Filter(Negate(is.null), record)
}

builder_build_progress_write <- function(path, phase, detail = NULL) {
  phase <- .builder_build_progress_phase(phase)
  if (!.builder_build_text(path) || !dir.exists(dirname(path))) {
    return(FALSE)
  }
  temporary <- tempfile(".progress-", tmpdir = dirname(path))
  on.exit(unlink(temporary, force = TRUE), add = TRUE)
  saved <- try(
    saveRDS(
      .builder_build_progress_record(phase, detail),
      temporary,
      version = 2
    ),
    silent = TRUE
  )
  if (inherits(saved, "try-error")) {
    return(FALSE)
  }
  try(Sys.chmod(temporary, mode = "0600"), silent = TRUE)
  moved <- isTRUE(file.rename(temporary, path))
  if (!moved && file.exists(path)) {
    unlink(path, force = TRUE)
    moved <- isTRUE(file.rename(temporary, path))
  }
  if (moved) {
    try(Sys.chmod(path, mode = "0600"), silent = TRUE)
  }
  moved
}

builder_build_progress_detail <- function(path) {
  if (!.builder_build_text(path) || !file.exists(path)) {
    return(NULL)
  }
  record <- try(readRDS(path), silent = TRUE)
  detailed <- is.list(record) && identical(record$schema_version, 1L)
  phase <- try(
    .builder_build_progress_phase(if (detailed) record$phase else record),
    silent = TRUE
  )
  if (inherits(phase, "try-error")) {
    return(NULL)
  }
  if (!detailed) {
    return(list(phase = phase))
  }
  value <- .builder_build_progress_record(
    phase,
    record[intersect(names(record), .builder_build_progress_detail_fields)]
  )
  if (is.list(value)) value else list(phase = phase)
}

builder_build_progress_read <- function(path) {
  builder_build_progress_detail(path)$phase
}

builder_build_progress_remove <- function(path) {
  if (!.builder_build_text(path)) {
    return(FALSE)
  }
  if (file.exists(path)) {
    unlink(path, force = TRUE)
  }
  unlink(paste0(path, ".cancel"), force = TRUE)
  !file.exists(path)
}

builder_build_cancel_requested <- function(path) {
  .builder_build_text(path) && file.exists(paste0(path, ".cancel"))
}

builder_build_request_cancel <- function(path) {
  if (!.builder_build_text(path) || !dir.exists(dirname(path))) {
    return(FALSE)
  }
  marker <- paste0(path, ".cancel")
  created <- isTRUE(file.create(marker))
  if (created) {
    Sys.chmod(marker, mode = "0600")
  }
  created
}

builder_build_check_cancel <- function(path) {
  if (builder_build_cancel_requested(path)) {
    stop(structure(
      list(
        message = "Build stopped by the user. The staged output was not published.",
        call = NULL
      ),
      class = c("builder_build_cancelled", "error", "condition")
    ))
  }
  invisible(NULL)
}

builder_build_progress_finish <- function(plan, path, current_note = NULL) {
  phase <- builder_build_progress_read(path)
  builder_build_progress_remove(path)
  note <- if (is.null(phase)) {
    NULL
  } else {
    builder_build_progress_note(plan, phase)
  }
  list(
    phase = phase,
    note = note,
    defer_settlement = identical(phase, "viewer") &&
      !identical(current_note, note)
  )
}

.builder_build_cancel_callback <- function(path) {
  if (is.null(path)) {
    return(NULL)
  }
  function() builder_build_check_cancel(path)
}

# Hooks wrap their own errors as dataset failures; a Stop must still unwind.
.builder_build_raise_cancel <- function(value) {
  if (inherits(value, "builder_build_cancelled")) {
    stop(value)
  }
  value
}

.builder_build_hook_accepts <- function(hook, argument) {
  arguments <- names(formals(hook))
  argument %in% arguments || "..." %in% arguments
}

.builder_build_progress_callback <- function(path) {
  started_at <- as.numeric(Sys.time())
  function(phase, detail = NULL) {
    if (is.null(path)) {
      return(invisible(FALSE))
    }
    builder_build_check_cancel(path)
    if (is.list(detail)) {
      detail$started_at <- started_at
    }
    invisible(builder_build_progress_write(path, phase, detail))
  }
}

.builder_build_copy_file <- function(
  source,
  target,
  .sysname = unname(Sys.info()[["sysname"]]),
  .command = system2,
  .fallback = file.copy
) {
  if (
    !.builder_build_text(source) ||
      !.builder_build_text(target) ||
      !file.exists(source) ||
      dir.exists(source) ||
      file.exists(target) ||
      dir.exists(target)
  ) {
    return(FALSE)
  }
  cloned <- FALSE
  command_args <- if (identical(.sysname, "Darwin")) {
    c("-c", "--", shQuote(source), shQuote(target))
  } else if (identical(.sysname, "Linux")) {
    c("--reflink=auto", "--", shQuote(source), shQuote(target))
  } else {
    NULL
  }
  copy_command <- unname(Sys.which("cp"))
  if (length(command_args) && nzchar(copy_command)) {
    status <- suppressWarnings(tryCatch(
      .command(
        copy_command,
        command_args,
        stdout = FALSE,
        stderr = FALSE
      ),
      error = function(error) 1L
    ))
    cloned <- isTRUE(status == 0L) && file.exists(target)
    if (!cloned) {
      unlink(target, force = TRUE)
    }
  }
  cloned ||
    .fallback(
      source,
      target,
      overwrite = FALSE,
      copy.mode = TRUE
    )
}

.builder_build_number_equal <- function(left, right, tolerance = 1e-12) {
  is.numeric(left) &&
    is.numeric(right) &&
    !is.object(left) &&
    !is.object(right) &&
    length(left) == 1L &&
    length(right) == 1L &&
    is.finite(left) &&
    is.finite(right) &&
    abs(as.numeric(left) - as.numeric(right)) <= tolerance
}

.builder_build_value_equal <- function(left, right, tolerance = 1e-12) {
  isTRUE(all.equal(
    left,
    right,
    tolerance = tolerance,
    check.attributes = TRUE
  ))
}

.builder_build_path_within <- function(path, stage, must_exist = TRUE) {
  if (!.builder_build_text(path)) {
    return(FALSE)
  }
  canonical <- tryCatch(
    normalizePath(path, winslash = "/", mustWork = must_exist),
    error = function(error) NULL
  )
  if (is.null(canonical)) {
    return(FALSE)
  }
  identical(canonical, stage) || startsWith(canonical, paste0(stage, "/"))
}

.builder_build_safe_relative <- function(path) {
  if (!.builder_build_text(path) || grepl("\\", path, fixed = TRUE)) {
    return(FALSE)
  }
  if (
    startsWith(path, "/") ||
      startsWith(path, "//") ||
      grepl("^[A-Za-z]:", path)
  ) {
    return(FALSE)
  }
  components <- strsplit(path, "/", fixed = TRUE)[[1L]]
  length(components) > 0L &&
    all(nzchar(components)) &&
    !any(components %in% c(".", ".."))
}

.builder_build_copy_verified <- function(
  source,
  target,
  fingerprint,
  .copy = .builder_build_copy_file,
  .digest_file = tools::md5sum
) {
  copied <- is.function(.copy) && isTRUE(.copy(source, target))
  valid <- copied &&
    .builder_build_text(target) &&
    file.exists(target) &&
    !dir.exists(target) &&
    is.list(fingerprint) &&
    .builder_build_text(fingerprint$md5 %||% NULL) &&
    isTRUE(tryCatch(
      identical(
        unname(as.character(.digest_file(target))),
        as.character(fingerprint$md5)
      ),
      error = function(error) FALSE
    ))
  if (!valid && file.exists(target)) {
    unlink(target, force = TRUE)
  }
  valid
}

.builder_build_failure <- function(message, failures = character()) {
  list(
    state = "failure",
    publishable = FALSE,
    error = message,
    failures = failures,
    built = character(),
    labels = character(),
    verifications = list(),
    analysis_log = character(),
    failed_analyses = character(),
    retry_closure = character(),
    spatial_images = list(),
    spatial_image_settings = list(),
    app_dir = NULL,
    app_verification = NULL,
    app_tree_identity = NULL
  )
}

.builder_build_condition_diagnostics <- function(
  condition,
  calls = sys.calls()
) {
  render_call <- function(call) {
    if (is.null(call)) {
      return("")
    }
    paste(deparse(call, width.cutoff = 500L), collapse = " ")
  }
  rendered_calls <- vapply(
    tail(as.list(calls), 64L),
    render_call,
    character(1),
    USE.NAMES = FALSE
  )
  list(
    class = class(condition),
    message = conditionMessage(condition),
    call = if (is.null(conditionCall(condition))) {
      NULL
    } else {
      render_call(conditionCall(condition))
    },
    calls = rendered_calls,
    calls_truncated = length(calls) > length(rendered_calls),
    captured_at = Sys.time()
  )
}

.builder_build_cleanup_spatial_assets <- function(stage) {
  exists <- function(value) {
    file.exists(value) || dir.exists(value) || .builder_app_is_link(value)
  }
  for (name in c(".spatial", ".builder-spatial-assets")) {
    path <- file.path(stage, name)
    if (!exists(path)) {
      next
    }
    if (
      .builder_app_is_link(path) ||
        !.builder_build_path_within(path, stage, must_exist = TRUE)
    ) {
      stop("Builder spatial asset staging is unsafe to clean.", call. = FALSE)
    }
    unlink(path, recursive = TRUE, force = TRUE)
    if (exists(path)) {
      stop("Builder spatial asset staging could not be cleaned.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

.builder_build_field <- function(object, name) {
  if (is.environment(object)) {
    return(get0(name, envir = object, inherits = FALSE))
  }
  if (is.list(object)) {
    return(object[[name]])
  }
  NULL
}

.builder_build_runtime_function <- function(name) {
  value <- get0(name, mode = "function", inherits = TRUE)
  if (is.null(value)) {
    value <- get(name, envir = asNamespace("CerebroNexus"), inherits = FALSE)
  }
  value
}

.builder_build_identity <- function(object, axis) {
  expression <- .builder_build_field(object, "expression")
  ids <- if (identical(axis, "cells")) {
    colnames(expression)
  } else {
    rownames(expression)
  }
  if (length(ids)) {
    return(as.character(ids))
  }
  fallback <- if (identical(axis, "cells")) {
    metadata <- .builder_build_field(object, "meta_data")
    if (
      is.data.frame(metadata) &&
        "cell_barcode" %in% colnames(metadata)
    ) {
      metadata[["cell_barcode"]]
    } else {
      rownames(metadata)
    }
  } else {
    rownames(.builder_build_field(object, "gene_data"))
  }
  as.character(fallback %||% character())
}

.builder_build_sidecar_path <- function(path, item) {
  if (
    length(item$sidecars) != 1L ||
      !.builder_build_safe_relative(item$sidecars[[1L]])
  ) {
    stop("The staged CRB sidecar does not match BuildPlan.", call. = FALSE)
  }
  root <- normalizePath(dirname(path), winslash = "/", mustWork = TRUE)
  sidecar <- file.path(dirname(path), item$sidecars[[1L]])
  info <- tryCatch(
    fs::file_info(sidecar, fail = TRUE, follow = FALSE),
    error = function(error) NULL
  )
  if (
    nzchar(Sys.readlink(sidecar)) ||
      is.null(info) ||
      !identical(as.character(info$type), "file") ||
      !.builder_build_path_within(sidecar, root, must_exist = TRUE)
  ) {
    stop("The staged CRB sidecar does not match BuildPlan.", call. = FALSE)
  }
  normalizePath(sidecar, winslash = "/", mustWork = TRUE)
}

.builder_build_h5_identities <- function(path, item) {
  if (!identical(item$expression_backend, "h5")) {
    return(NULL)
  }
  if (!requireNamespace("HDF5Array", quietly = TRUE)) {
    stop(
      "HDF5Array is required to verify the staged H5 sidecar.",
      call. = FALSE
    )
  }
  sidecar <- .builder_build_sidecar_path(path, item)
  matrix <- tryCatch(
    DelayedArray::t(HDF5Array::TENxMatrix(sidecar, group = "expression")),
    error = function(error) NULL
  )
  if (is.null(matrix)) {
    stop("The staged H5 sidecar cannot be reopened.", call. = FALSE)
  }
  list(
    cells = as.character(colnames(matrix) %||% character()),
    features = as.character(rownames(matrix) %||% character())
  )
}

.builder_crb_visible_pages <- function(object) {
  present <- function(field) {
    value <- .builder_build_field(object, field)
    !is.null(value) && length(value) > 0L
  }
  extra <- .builder_build_field(object, "extra_material")
  immune <- .builder_build_field(object, "immune_repertoire")
  ## A repertoire kept in its sidecar file is listed by the descriptor.
  immune_file <- .builder_build_field(object, "immune_repertoire_backend")
  file_backed <- is.list(immune_file) && !length(immune)
  tcr_chains <- if (file_backed) {
    as.character(immune_file$chains %||% character())
  } else {
    tryCatch(
      hla_detect_chains(immune),
      error = function(error) character()
    )
  }
  pages <- c(
    if (present("marker_genes")) "marker_genes",
    if (present("most_expressed_genes")) "most_expressed_genes",
    if (present("enriched_pathways")) "enriched_pathways",
    if (!is.null(extra) && length(extra$tables) > 0L) "extra_material",
    if (present("immune_repertoire") || file_backed) "immune_repertoire",
    if (present("trajectories")) "trajectory",
    if (present("spatial")) "spatial",
    if (present("trekker")) "trekker",
    if (any(tcr_chains %in% c("TRA", "TRB"))) {
      "hla_tcr_motifs"
    }
  )
  as.character(pages)
}

## Whether anything (file, directory or link, even a dangling one) occupies
## `path`. Sys.readlink() gives NA for a path that does not exist.
.builder_build_occupied <- function(path) {
  link <- Sys.readlink(path)
  file.exists(path) || dir.exists(path) || (!is.na(link) && nzchar(link))
}

## The immune repertoire file a staged CRB names: one regular file next to it,
## at the sidecar name and with the MD5 its descriptor records. A sidecar the
## CRB does not name is refused.
.builder_build_verify_immune_sidecar <- function(path, serialized) {
  backend <- tryCatch(
    .builder_build_runtime_function(".immuneRepertoireBackend")(
      serialized,
      path
    ),
    error = function(error) error
  )
  if (inherits(backend, "condition")) {
    stop(
      "The staged CRB immune repertoire sidecar is invalid: ",
      conditionMessage(backend),
      call. = FALSE
    )
  }
  candidates <- .builder_immune_sidecar_names(path)
  present <- candidates[vapply(
    file.path(dirname(path), candidates),
    .builder_build_occupied,
    logical(1)
  )]
  if (is.null(backend)) {
    if (length(present)) {
      stop(
        "The staged CRB has an immune repertoire sidecar it does not use.",
        call. = FALSE
      )
    }
    return(NULL)
  }
  location <- backend$file
  if (!location %in% candidates || !identical(present, location)) {
    stop(
      "The staged CRB immune repertoire sidecar does not match its descriptor.",
      call. = FALSE
    )
  }
  sidecar <- file.path(dirname(path), location)
  identity <- tryCatch(
    .builder_app_capture_file_identity(sidecar, location),
    error = function(error) NULL
  )
  if (
    is.null(identity) ||
      !.builder_build_path_within(sidecar, dirname(path)) ||
      !identical(identity$md5, tolower(backend$md5))
  ) {
    stop(
      "The staged CRB immune repertoire sidecar does not match its descriptor.",
      call. = FALSE
    )
  }
  list(type = "file", location = location, md5 = identity$md5)
}

## The Viewer Pack BuildPlan gives a staged CRB. A planned pack must be a real
## directory next to the CRB that validates against it, holding exactly its
## manifest and the assets the manifest lists, with their MD5s; an unplanned
## pack is refused.
.builder_build_verify_viewer_pack <- function(path, item, serialized) {
  planned <- builder_planned_viewer_pack(item)
  pack <- file.path(dirname(path), .builder_viewer_pack_name(path))
  present <- .builder_build_occupied(pack)
  if (is.null(planned)) {
    if (present) {
      stop(
        "The staged CRB has a Viewer Pack that BuildPlan does not plan.",
        call. = FALSE
      )
    }
    return(NULL)
  }
  if (!identical(planned, basename(pack)) || !present) {
    stop("The staged CRB is missing its planned Viewer Pack.", call. = FALSE)
  }
  info <- tryCatch(
    fs::file_info(pack, fail = TRUE, follow = FALSE),
    error = function(error) NULL
  )
  if (
    is.null(info) ||
      !identical(as.character(info$type), "directory") ||
      nzchar(Sys.readlink(pack)) ||
      !.builder_build_path_within(pack, dirname(path))
  ) {
    stop("The staged CRB Viewer Pack is not a directory.", call. = FALSE)
  }
  tree <- tryCatch(.builder_app_tree_identity(pack), error = identity)
  if (inherits(tree, "condition")) {
    stop(
      "The staged CRB Viewer Pack is unsafe: ",
      conditionMessage(tree),
      call. = FALSE
    )
  }
  check <- tryCatch(
    ## The export validated this pack in full moments ago in this process;
    ## that check is reused while the pack's files and the CRB are unchanged.
    .builder_build_runtime_function(".validateViewerPack")(
      path,
      pack,
      full = TRUE,
      payload = serialized,
      reuse = TRUE
    ),
    error = function(error) {
      list(valid = FALSE, reason = conditionMessage(error))
    }
  )
  if (!isTRUE(check$valid)) {
    stop(
      "The staged CRB Viewer Pack is invalid: ",
      check$reason %||% "unknown reason",
      call. = FALSE
    )
  }
  assets <- check$manifest$assets
  files <- c("manifest.json", as.character(assets$path))
  directories <- unique(unlist(
    lapply(files, function(file) {
      parts <- strsplit(file, "/", fixed = TRUE)[[1L]]
      if (length(parts) < 2L) {
        return(character())
      }
      vapply(
        seq_len(length(parts) - 1L),
        function(index) paste(parts[seq_len(index)], collapse = "/"),
        character(1)
      )
    }),
    use.names = FALSE
  ))
  expected <- c(
    stats::setNames(rep("directory", length(directories)), directories),
    stats::setNames(rep("file", length(files)), files)
  )
  expected <- expected[order(names(expected), method = "radix")]
  observed <- vapply(tree$entries, `[[`, character(1), "type")
  observed_md5 <- vapply(
    tree$entries[as.character(assets$path)],
    function(entry) as.character(entry$md5 %||% NA_character_),
    character(1)
  )
  if (
    anyDuplicated(files) ||
      !all(vapply(files, .builder_build_safe_relative, logical(1))) ||
      !identical(observed, expected) ||
      !identical(
        unname(observed_md5),
        tolower(as.character(assets$checksum))
      )
  ) {
    stop(
      "The staged CRB Viewer Pack differs from its manifest.",
      call. = FALSE
    )
  }
  if (!identical(.builder_app_tree_identity(pack, .previous = tree), tree)) {
    stop(
      "The staged CRB Viewer Pack changed while it was verified.",
      call. = FALSE
    )
  }
  list(type = "directory", location = basename(pack))
}

## A reused CRB's verification must name the Viewer Pack BuildPlan gives it,
## and every companion it names must sit next to the staged copy.
.builder_build_assert_reused_companions <- function(
  verification,
  directory,
  item
) {
  if (
    !identical(
      verification$viewer_pack$location %||% NULL,
      builder_planned_viewer_pack(item)
    )
  ) {
    stop("The reused CRB Viewer Pack differs from BuildPlan.", call. = FALSE)
  }
  companions <- list(
    directory = verification$viewer_pack,
    file = verification$immune_sidecar
  )
  for (type in names(companions)) {
    companion <- companions[[type]]
    if (is.null(companion)) {
      next
    }
    target <- file.path(directory, companion$location %||% "")
    info <- tryCatch(
      fs::file_info(target, fail = TRUE, follow = FALSE),
      error = function(error) NULL
    )
    if (
      !identical(companion$type, type) ||
        !.builder_build_safe_relative(companion$location %||% "") ||
        is.null(info) ||
        !identical(as.character(info$type), type) ||
        nzchar(Sys.readlink(target)) ||
        !.builder_build_path_within(target, directory)
    ) {
      stop("A reused CRB companion is missing.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' Reopen and compare one staged CRB with its frozen expectation.
.builder_build_normalize_spatial_descriptor <- function(
  path,
  serialized
) {
  stored <- .builder_build_field(serialized, "spatial_molecule_backend")
  if (!is.list(stored) || !"root" %in% names(stored)) {
    return(serialized)
  }
  portable <- stored[c("type", "location")]
  if (is.environment(serialized)) {
    assign("spatial_molecule_backend", portable, envir = serialized)
  } else {
    serialized[["spatial_molecule_backend"]] <- portable
  }
  temporary <- tempfile(".crb-portable-", tmpdir = dirname(path))
  backup <- tempfile(".crb-legacy-", tmpdir = dirname(path))
  on.exit(unlink(c(temporary, backup), force = TRUE), add = TRUE)
  codec <- .builder_build_runtime_function(".cerebroPayloadCodec")(path)
  written <- try(
    .builder_build_runtime_function(".writeCerebroPayload")(
      serialized,
      temporary,
      codec
    ),
    silent = TRUE
  )
  if (inherits(written, "try-error") || !file.exists(temporary)) {
    stop(
      "The staged CRB legacy descriptor could not be normalized.",
      call. = FALSE
    )
  }
  if (!file.rename(path, backup)) {
    stop(
      "The staged CRB could not be protected before normalization.",
      call. = FALSE
    )
  }
  if (!file.rename(temporary, path)) {
    restored <- file.rename(backup, path)
    if (!isTRUE(restored)) {
      stop(
        "The staged CRB normalization failed and its staged backup could not be restored.",
        call. = FALSE
      )
    }
    stop(
      "The staged CRB legacy descriptor could not be replaced.",
      call. = FALSE
    )
  }
  unlink(backup, force = TRUE)
  serialized
}

builder_verify_crb <- function(
  path,
  item,
  .read_payload = .builder_build_runtime_function(".readCerebroPayload"),
  .backend_descriptor = .builder_build_runtime_function(".cerebroBackend"),
  .read_crb = NULL,
  .hydrate_crb = .builder_build_runtime_function(".hydrateCerebroPayload")
) {
  if (!file.exists(path) || dir.exists(path) || nzchar(Sys.readlink(path))) {
    stop("The staged CRB is missing or is not a regular file.", call. = FALSE)
  }
  if (identical(item$expression_backend, "h5")) {
    .builder_build_sidecar_path(path, item)
  } else if (length(item$sidecars)) {
    stop("The staged CRB sidecar does not match BuildPlan.", call. = FALSE)
  }
  serialized <- tryCatch(.read_payload(path), error = function(error) error)
  backend_descriptor <- if (inherits(serialized, "condition")) {
    serialized
  } else {
    tryCatch(
      .backend_descriptor(serialized),
      error = function(error) error
    )
  }
  if (inherits(backend_descriptor, "condition")) {
    stop(
      "The staged CRB cannot be reopened: ",
      conditionMessage(backend_descriptor),
      call. = FALSE
    )
  }
  if (!identical(backend_descriptor$type, item$expression_backend)) {
    stop(
      "The staged CRB expression backend differs from BuildPlan.",
      call. = FALSE
    )
  }
  expected_location <- if (length(item$sidecars) == 1L) {
    item$sidecars[[1L]]
  } else {
    NULL
  }
  if (!identical(backend_descriptor$location, expected_location)) {
    stop(
      "The staged CRB sidecar location differs from BuildPlan.",
      call. = FALSE
    )
  }
  spatial_backend_descriptor <- tryCatch(
    .builder_build_runtime_function(".spatialMoleculeBackend")(
      serialized,
      path
    ),
    error = function(error) error
  )
  if (inherits(spatial_backend_descriptor, "condition")) {
    stop(
      "The staged CRB spatial molecule backend is invalid: ",
      conditionMessage(spatial_backend_descriptor),
      call. = FALSE
    )
  }
  if (!is.null(spatial_backend_descriptor)) {
    serialized <- .builder_build_normalize_spatial_descriptor(
      path,
      serialized
    )
    spatial_backend_descriptor <- .builder_build_runtime_function(
      ".spatialMoleculeBackend"
    )(serialized, path)
  }
  fingerprint_file <- .builder_build_runtime_function(
    ".bundlePreflightFingerprint"
  )
  file_fingerprint <- fingerprint_file(path)
  spatial_backend_path <- NULL
  if (!is.null(spatial_backend_descriptor)) {
    expected_spatial_location <- paste0(
      tools::file_path_sans_ext(basename(path)),
      ".spatial"
    )
    spatial_backend_path <- spatial_backend_descriptor$root
    spatial_info <- tryCatch(
      fs::file_info(spatial_backend_path, fail = TRUE, follow = FALSE),
      error = function(error) NULL
    )
    if (
      !identical(spatial_backend_descriptor$type, "directory") ||
        !identical(
          spatial_backend_descriptor$location,
          expected_spatial_location
        ) ||
        is.null(spatial_info) ||
        !identical(as.character(spatial_info$type), "directory") ||
        nzchar(Sys.readlink(spatial_backend_path)) ||
        !.builder_build_path_within(
          spatial_backend_path,
          dirname(path),
          must_exist = TRUE
        )
    ) {
      stop(
        "The staged CRB spatial molecule sidecar does not match its descriptor.",
        call. = FALSE
      )
    }
    spatial_backend_path <- normalizePath(
      spatial_backend_path,
      winslash = "/",
      mustWork = TRUE
    )
  }
  object <- tryCatch(
    if (is.function(.read_crb)) {
      .read_crb(path)
    } else {
      .hydrate_crb(serialized, path)
    },
    error = function(error) error
  )
  if (inherits(object, "condition")) {
    stop(
      "The staged CRB cannot be reopened: ",
      conditionMessage(object),
      call. = FALSE
    )
  }
  expectation <- item$artifact_identity
  expected_axis <- function(value) {
    compact <- builder_axis_identity_normalize(value)
    if (!is.null(compact)) {
      return(compact)
    }
    if (is.character(value) && !anyNA(value)) {
      return(builder_axis_identity(value))
    }
    NULL
  }
  expected_cells <- expected_axis(expectation$cells)
  expected_features <- expected_axis(expectation$features)
  if (is.null(expected_cells) || is.null(expected_features)) {
    stop("BuildPlan contains an invalid dataset identity.", call. = FALSE)
  }
  cells <- .builder_build_identity(object, "cells")
  features <- .builder_build_identity(object, "features")
  h5_identity <- .builder_build_h5_identities(path, item)
  if (!is.null(h5_identity)) {
    if (
      !identical(
        builder_axis_identity(h5_identity$cells),
        expected_cells
      )
    ) {
      stop(
        "The staged H5 sidecar cell identity differs from BuildPlan.",
        call. = FALSE
      )
    }
    if (
      !identical(
        builder_axis_identity(h5_identity$features),
        expected_features
      )
    ) {
      stop(
        "The staged H5 sidecar feature identity differs from BuildPlan.",
        call. = FALSE
      )
    }
  }
  if (!length(cells)) {
    cells <- h5_identity$cells %||% character()
  }
  if (!length(features)) {
    features <- h5_identity$features %||% character()
  }
  cell_identity <- builder_axis_identity(cells)
  feature_identity <- builder_axis_identity(features)
  if (!identical(cell_identity, expected_cells)) {
    stop("The staged CRB cell identity differs from BuildPlan.", call. = FALSE)
  }
  if (!identical(feature_identity, expected_features)) {
    stop(
      "The staged CRB feature identity differs from BuildPlan.",
      call. = FALSE
    )
  }
  groups_value <- .builder_build_field(object, "groups")
  groups <- names(groups_value)
  expected_groups <- names(expectation$group_levels)
  if (!identical(groups, expected_groups)) {
    stop(
      "The staged CRB grouping variables differ from BuildPlan.",
      call. = FALSE
    )
  }
  for (group in expected_groups) {
    if (
      !identical(
        as.character(groups_value[[group]]),
        expectation$group_levels[[group]]
      )
    ) {
      stop(
        "The staged CRB group levels differ from BuildPlan: ",
        group,
        call. = FALSE
      )
    }
  }
  projections <- as.character(names(.builder_build_field(
    object,
    "projections"
  )))
  if (!identical(projections, as.character(expectation$projections))) {
    stop("The staged CRB projections differ from BuildPlan.", call. = FALSE)
  }
  if (!is.null(expectation$trajectories)) {
    trajectories <- .builder_build_field(object, "trajectories")
    trajectory_identity <- lapply(trajectories %||% list(), names)
    if (!identical(trajectory_identity, expectation$trajectories)) {
      stop(
        "The staged CRB trajectories differ from BuildPlan.",
        call. = FALSE
      )
    }
  }
  metadata <- colnames(.builder_build_field(object, "meta_data"))
  if (!identical(metadata, expectation$metadata)) {
    stop("The staged CRB metadata differs from BuildPlan.", call. = FALSE)
  }
  spatial_sections <- names(.builder_build_field(object, "spatial"))
  spatial_sections <- spatial_sections %||% character()
  if (!identical(spatial_sections, expectation$spatial_sections)) {
    stop(
      "The staged CRB spatial sections differ from BuildPlan.",
      call. = FALSE
    )
  }
  spatial <- .builder_build_field(object, "spatial")
  embedded_sections <- names(spatial)[vapply(
    spatial,
    function(section) {
      is.list(section) &&
        (length(section$histology_images %||% list()) > 0L ||
          !is.null(section[["histology_image", exact = TRUE]]) ||
          !is.null(section[["histology_image_bounds", exact = TRUE]]))
    },
    logical(1)
  )]
  ## Stored inside the CRB, exactly the sections given an image carry one.
  expected_embedded <- if (identical(item$spatial_image_storage, "embedded")) {
    intersect(
      spatial_sections,
      names(builder_image_collection_normalize(item$images %||% list()))
    )
  } else {
    character()
  }
  ## The plan of a reused CRB lists only the pictures the user added, not the
  ## copies cut for the added sections (which are missing if cutting failed).
  cut_copies <- unname(item$spatial_subset_sections[expected_embedded])
  embedded_sections <- setdiff(
    embedded_sections,
    setdiff(cut_copies, expected_embedded)
  )
  if (!setequal(embedded_sections, expected_embedded)) {
    stop(
      "The staged CRB embedded Spatial images differ from BuildPlan: ",
      paste(
        union(
          setdiff(embedded_sections, expected_embedded),
          setdiff(expected_embedded, embedded_sections)
        ),
        collapse = ", "
      ),
      ".",
      call. = FALSE
    )
  }
  expected_coordinate_transforms <- item$spatial_coordinate_transforms %||%
    list()
  legacy_artifact_matches <- NULL
  for (section in names(expected_coordinate_transforms)) {
    observed_spatial <- spatial[[section]]
    coordinates <- if (is.list(observed_spatial)) {
      observed_spatial$coordinates
    } else {
      NULL
    }
    valid_coordinates <- is.data.frame(coordinates) &&
      all(c("x", "y") %in% names(coordinates)) &&
      is.numeric(coordinates$x) &&
      is.numeric(coordinates$y) &&
      !is.object(coordinates$x) &&
      !is.object(coordinates$y) &&
      all(is.finite(coordinates$x)) &&
      all(is.finite(coordinates$y))
    if (!isTRUE(valid_coordinates)) {
      stop(
        "The staged CRB spatial coordinates are invalid for transformed FOV: ",
        section,
        call. = FALSE
      )
    }
    observed_transform <- observed_spatial$coordinate_transform
    expected_transform <- expected_coordinate_transforms[[section]]
    valid_pivot <- is.numeric(observed_transform$pivot) &&
      !is.object(observed_transform$pivot) &&
      identical(names(observed_transform$pivot), c("x", "y")) &&
      length(observed_transform$pivot) == 2L &&
      all(is.finite(observed_transform$pivot))
    observed_fingerprint <- tryCatch(
      .spx_coordinate_transform_fingerprint(coordinates),
      error = function(error) NULL
    )
    fingerprint_version <- observed_transform$coordinate_fingerprint_version
    fingerprint_matches <-
      !is.null(observed_fingerprint) &&
      (is.null(fingerprint_version) || identical(fingerprint_version, 2L)) &&
      identical(
        observed_transform$transformed_coordinate_fingerprint,
        observed_fingerprint
      )
    if (
      !fingerprint_matches &&
        !is.null(observed_fingerprint) &&
        is.null(fingerprint_version)
    ) {
      legacy_fingerprint <- tryCatch(
        .spx_coordinate_transform_fingerprint(coordinates, .legacy = TRUE),
        error = function(error) NULL
      )
      fingerprint_matches <- !is.null(legacy_fingerprint) &&
        identical(
          observed_transform$transformed_coordinate_fingerprint,
          legacy_fingerprint
        )
      # Legacy coordinate hashes included the exporting R version. Across R
      # versions, accept only the exact immutable CRB frozen in the reuse plan,
      # just as legacy Project configuration identities require a content hash.
      # A newly built, untrusted, or modified CRB cannot take this path.
      if (!fingerprint_matches) {
        if (is.null(legacy_artifact_matches)) {
          expected_md5 <- item$reused_artifact$fingerprint$md5 %||% NULL
          legacy_artifact_matches <- .builder_build_text(expected_md5) &&
            identical(unname(as.character(tools::md5sum(path))), expected_md5)
        }
        old_hash <- observed_transform$transformed_coordinate_fingerprint
        fingerprint_matches <- isTRUE(legacy_artifact_matches) &&
          .builder_build_text(old_hash) &&
          grepl("^[0-9a-f]{32}$", old_hash)
      }
    }
    # A floating-point rotation is not losslessly invertible, so hashing the
    # inverse can reject an otherwise exact staged export. The source hash is
    # provenance; staged integrity is bound to the actual transformed values
    # below, while the frozen plan still binds the rotation and scale.
    valid_source_fingerprint <-
      is.character(observed_transform$source_coordinate_fingerprint) &&
      !is.object(observed_transform$source_coordinate_fingerprint) &&
      length(observed_transform$source_coordinate_fingerprint) == 1L &&
      !is.na(observed_transform$source_coordinate_fingerprint) &&
      grepl(
        "^[0-9a-f]{32}$",
        observed_transform$source_coordinate_fingerprint
      )
    if (
      !is.list(observed_transform) ||
        !identical(observed_transform$schema_version, 1L) ||
        !.builder_build_number_equal(
          observed_transform$rotation_degrees %||% NA_real_,
          expected_transform$rotation_degrees
        ) ||
        !.builder_build_number_equal(
          observed_transform$scale %||% NA_real_,
          expected_transform$scale
        ) ||
        !isTRUE(valid_pivot) ||
        !identical(observed_transform$pivot_method, "bounds_center") ||
        !identical(
          observed_transform$convention,
          "counterclockwise_degrees"
        ) ||
        !isTRUE(fingerprint_matches) ||
        !isTRUE(valid_source_fingerprint)
    ) {
      stop(
        "The staged CRB spatial coordinate transform differs from BuildPlan: ",
        section,
        call. = FALSE
      )
    }
  }
  expected_trekker_alignment <- item$trekker_alignment %||% NULL
  if (!is.null(expected_trekker_alignment)) {
    observed_trekker <- .builder_build_field(object, "trekker")
    if (
      !is.list(observed_trekker) ||
        !is.null(observed_trekker$histology_image) ||
        !is.null(observed_trekker$histology_image_bounds) ||
        !.builder_build_value_equal(
          observed_trekker$histology_alignment,
          builder_alignment_payload(expected_trekker_alignment)
        )
    ) {
      stop(
        "The staged CRB Trekker alignment differs from BuildPlan.",
        call. = FALSE
      )
    }
  }
  backend <- .builder_build_field(object, "expression_backend")
  backend_type <- if (is.null(backend)) "embedded" else backend$type
  if (!identical(backend_type, item$expression_backend)) {
    stop(
      "The staged CRB expression backend differs from BuildPlan.",
      call. = FALSE
    )
  }
  if (length(item$sidecars)) {
    expected_location <- item$sidecars[[1L]]
    if (!identical(backend$location, expected_location)) {
      stop(
        "The staged CRB sidecar location differs from BuildPlan.",
        call. = FALSE
      )
    }
  }
  visible <- .builder_crb_visible_pages(object)
  expected_visible <- item$viewer_page_expectations$visible_conditional %||%
    character()
  if (!setequal(visible, expected_visible)) {
    stop(
      "The staged CRB Viewer page contract differs from BuildPlan",
      " (CRB shows: ",
      paste(sort(visible), collapse = ", "),
      "; plan expects: ",
      paste(sort(expected_visible), collapse = ", "),
      ").",
      call. = FALSE
    )
  }
  immune_sidecar <- .builder_build_verify_immune_sidecar(path, serialized)
  viewer_pack <- .builder_build_verify_viewer_pack(path, item, serialized)
  bundle_preflight <- if (is.null(file_fingerprint)) {
    NULL
  } else {
    tryCatch(
      list(
        backend = .builder_build_runtime_function(".readBundleBackend")(
          path,
          object
        ),
        spatial_catalog = .builder_build_runtime_function(
          ".readBundleSpatialCatalog"
        )(
          object,
          item$name %||% basename(path)
        ),
        spatial_backend = spatial_backend_descriptor,
        immune_backend = .builder_build_runtime_function(
          ".immuneRepertoireBackend"
        )(
          object,
          path
        ),
        viewer_pack_valid = is.list(viewer_pack),
        dataset_info = .builder_build_runtime_function(
          ".readBundleDatasetInfo"
        )(
          object,
          item$name %||% basename(path),
          path
        )
      ),
      error = function(error) NULL
    )
  }
  if (
    !is.null(file_fingerprint) &&
      !identical(file_fingerprint, fingerprint_file(path))
  ) {
    stop("The staged CRB changed while it was verified.", call. = FALSE)
  }
  list(
    valid = TRUE,
    path = path,
    cell_count = as.integer(cell_identity$count),
    feature_count = as.integer(feature_identity$count),
    cell_identity = cell_identity,
    feature_identity = feature_identity,
    groups = groups,
    projections = projections,
    metadata = metadata,
    spatial_sections = spatial_sections,
    image_sections = character(),
    backend = backend,
    spatial_molecule_backend = if (is.null(spatial_backend_descriptor)) {
      NULL
    } else {
      spatial_backend_descriptor[c("type", "location")]
    },
    spatial_molecule_path = spatial_backend_path,
    viewer_pack = viewer_pack,
    immune_sidecar = immune_sidecar,
    file_fingerprint = file_fingerprint,
    bundle_preflight = bundle_preflight,
    page_contract = list(visible_conditional = visible)
  )
}

.builder_build_prepare_immune <- function(object, item) {
  if (!methods::is(object, "Seurat")) {
    return(object)
  }
  immune_record <- item$manifest[["immune_repertoire"]]
  motif_record <- item$manifest[["hla_tcr_motifs"]]
  if (is.null(immune_record) && is.null(motif_record)) {
    return(object)
  }
  clear_sources <- function(value) {
    value@misc$immune_repertoire <- NULL
    value@misc$bcr_data <- NULL
    value@misc$tcr_data <- NULL
    value
  }
  included_selection <- function(record) {
    if (
      !is.list(record) ||
        !(record$disposition %||% "") %in%
          c("preserved", "converted", "attached")
    ) {
      return(character())
    }
    record$evidence$selected_sources %||% character()
  }
  hidden <- function(record) {
    is.list(record) &&
      (record$disposition %||% "") %in% c("filtered", "stored_only")
  }
  selected_candidates <- function(record, selected) {
    candidates <- record$evidence$selected_candidates %||% list()
    if (!is.list(candidates)) {
      return(list())
    }
    candidates[intersect(selected, names(candidates))]
  }
  candidate_flag <- function(record, selected, flag) {
    candidates <- selected_candidates(record, selected)
    if (!length(selected) || length(candidates) != length(selected)) {
      return(NA)
    }
    flags <- vapply(
      candidates,
      function(candidate) isTRUE(candidate[[flag]]),
      logical(1)
    )
    any(flags)
  }
  full_selected <- included_selection(immune_record)
  motif_selected <- included_selection(motif_record)
  if (
    length(full_selected) &&
      length(motif_selected) &&
      !all(motif_selected %in% full_selected)
  ) {
    stop(
      "The frozen immune sources cannot be realized by one frozen immune payload.",
      call. = FALSE
    )
  }
  motif_exportable <- candidate_flag(
    motif_record,
    motif_selected,
    "full_ir_ready"
  )
  if (length(motif_selected) && !isTRUE(motif_exportable)) {
    stop(
      "The frozen motif source cannot be exported as one immune payload.",
      call. = FALSE
    )
  }
  if (length(motif_selected) && !length(full_selected)) {
    stop(
      "The frozen immune payload cannot hide only one Viewer page.",
      call. = FALSE
    )
  }
  if (
    length(motif_selected) &&
      hidden(immune_record)
  ) {
    stop(
      "The frozen immune payload cannot hide only one Viewer page.",
      call. = FALSE
    )
  }
  if (length(full_selected) && hidden(motif_record)) {
    full_has_motif <- candidate_flag(
      immune_record,
      full_selected,
      "hla_tcr_ready"
    )
    if (is.na(full_has_motif) || isTRUE(full_has_motif)) {
      stop(
        "The frozen immune payload cannot hide only one Viewer page.",
        call. = FALSE
      )
    }
  }
  selected <- if (length(full_selected)) full_selected else motif_selected
  selected_record <- if (length(full_selected)) immune_record else motif_record
  filtered <- vapply(
    Filter(Negate(is.null), list(immune_record, motif_record)),
    function(record) {
      (record$disposition %||% "") %in% c("filtered", "stored_only")
    },
    logical(1)
  )
  if (!length(selected) && length(filtered) && any(filtered)) {
    return(clear_sources(object))
  }
  if (!length(selected)) {
    return(object)
  }
  if (identical(selected, "unified_misc")) {
    object@misc$bcr_data <- NULL
    object@misc$tcr_data <- NULL
    return(object)
  }
  if (identical(selected, "metadata")) {
    candidate <- selected_record$evidence$selected_candidates[["metadata"]]
    sample_column <- candidate$normalized$sample_column %||% NULL
    object <- clear_sources(object)
    return(addImmuneRepertoire(
      object,
      sample_col = sample_column,
      groups = item$included_groups,
      from_metadata = TRUE,
      verbose = FALSE
    ))
  }
  supported_legacy <- c("legacy_bcr", "legacy_tcr")
  if (length(setdiff(selected, supported_legacy))) {
    stop(
      "The frozen immune source is not supported at build time.",
      call. = FALSE
    )
  }
  bcr <- if ("legacy_bcr" %in% selected) object@misc$bcr_data else NULL
  tcr <- if ("legacy_tcr" %in% selected) object@misc$tcr_data else NULL
  object <- clear_sources(object)
  addImmuneRepertoire(
    object,
    tcr = tcr,
    bcr = bcr,
    from_metadata = FALSE,
    verbose = FALSE
  )
}

.builder_build_select_trajectories <- function(
  trajectories,
  included,
  default = NULL
) {
  # A missing field identifies a legacy BuildPlan. Preserve its historical
  # payload; an explicit empty list means the user chose no trajectories.
  if (is.null(included)) {
    return(trajectories)
  }
  if (!is.list(trajectories) || !is.list(included)) {
    stop("The frozen trajectory selection is invalid.", call. = FALSE)
  }
  missing_methods <- setdiff(names(included), names(trajectories))
  missing_names <- unlist(
    lapply(names(included), function(method) {
      setdiff(included[[method]], names(trajectories[[method]]))
    }),
    use.names = FALSE
  )
  if (length(missing_methods) || length(missing_names)) {
    stop(
      "A frozen included trajectory is missing from the built object.",
      call. = FALSE
    )
  }
  if (
    is.list(default) &&
      .builder_build_text(default$method) &&
      .builder_build_text(default$name) &&
      default$method %in% names(included) &&
      default$name %in% included[[default$method]]
  ) {
    method <- default$method
    included[[method]] <- c(
      default$name,
      included[[method]][included[[method]] != default$name]
    )
    included <- c(included[method], included[names(included) != method])
  }
  selected <- lapply(names(included), function(method) {
    trajectories[[method]][included[[method]]]
  })
  names(selected) <- names(included)
  selected
}

## A table-backed content the plan filters out ("filtered" or "stored_only")
## must not reach the CRB: the Viewer shows a page for whatever the object
## still holds, and the staged CRB is checked against the planned pages.
.builder_build_prepare_hidden_tables <- function(object, item) {
  for (id in c(
    "marker_genes",
    "most_expressed_genes",
    "mean_expression",
    "enriched_pathways",
    "gene_lists",
    "extra_material"
  )) {
    record <- item$manifest[[id]]
    if (
      is.list(record) &&
        (record$disposition %||% "") %in% c("filtered", "stored_only")
    ) {
      object@misc[[id]] <- NULL
    }
  }
  object
}

.builder_build_prepare_qc <- function(object, item) {
  fields <- unique(c(item$nUMI, item$nGene))
  fields <- fields[vapply(fields, .builder_build_text, logical(1))]
  missing <- setdiff(fields, colnames(object@meta.data))
  if (length(missing)) {
    stop(
      "The source object is missing selected QC metadata: ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  for (field in fields) {
    values <- builder_qc_numeric_values(object@meta.data[[field]])
    if (is.null(values)) {
      stop(
        "Selected QC metadata `",
        field,
        "` must contain only numeric values.",
        call. = FALSE
      )
    }
    object@meta.data[[field]] <- values
  }
  object
}

.builder_build_prepare_trekker <- function(object, item) {
  if (!methods::is(object, "Seurat")) {
    return(object)
  }
  trekker <- object@misc$trekker
  if (is.null(trekker) || !length(trekker)) {
    return(object)
  }
  if (!is.list(trekker)) {
    stop("Trekker data must be a list.", call. = FALSE)
  }

  group <- item$default_group %||% NULL
  trekker$builder_group <- group
  trekker$builder_colors <- if (is.null(group)) {
    NULL
  } else {
    (item$colors %||% list())[[group]] %||% NULL
  }
  barcodes <- as.character(trekker$barcodes %||% character())
  if (
    !is.null(group) &&
      length(barcodes) &&
      group %in% colnames(object@meta.data) &&
      all(barcodes %in% rownames(object@meta.data))
  ) {
    trekker$builder_group_values <- as.character(
      object@meta.data[barcodes, group, drop = TRUE]
    )
  }

  alignment <- builder_alignment_normalize(
    item$trekker_alignment %||% NULL,
    section_id = "trekker",
    section_kind = "trekker"
  )
  trekker$histology_image <- NULL
  trekker$histology_image_bounds <- NULL
  if (!is.null(alignment)) {
    trekker$histology_alignment <- builder_alignment_payload(alignment)
  }
  object@misc$trekker <- trekker
  object
}

## A metadata-only h5ad shell (`@misc$.cerebro_deferred_h5ad`) holds empty
## placeholder matrices. It is built either from a full read of the file
## (.builder_build_hydrate_deferred()) or, when only the expression file needs
## the matrix, by the usual export with that file written block by block from
## the h5ad (.builder_build_deferred_h5ad_stream()); nothing is ever built from
## the placeholders.
.builder_build_deferred_h5ad <- function(object) {
  deferred <- tryCatch(
    object@misc$.cerebro_deferred_h5ad,
    error = function(error) NULL
  )
  if (is.list(deferred)) deferred else NULL
}

.builder_build_deferred_h5ad_unchanged <- function(deferred) {
  info <- file.info(deferred$file %||% "")
  !is.na(info$size) &&
    identical(as.double(info$size), as.double(deferred$source$size)) &&
    identical(as.double(info$mtime), as.double(deferred$source$modified))
}

## The h5ad matrix behind the exported layer, as a stream source, when the
## Build needs the matrix for nothing but the H5 expression file: no analyses,
## no spatial data (whose sections hold expression), the H5 backend, and a CSR
## matrix in an unchanged file. NULL otherwise.
.builder_build_deferred_h5ad_stream <- function(object, item) {
  deferred <- .builder_build_deferred_h5ad(object)
  if (
    is.null(deferred) ||
      !isTRUE(getOption("cerebro.builder.h5ad_streaming", TRUE)) ||
      !identical(item$expression_backend, "h5") ||
      length(item$analyses %||% list()) ||
      length(item$spatial_region_subset$sections %||% list()) ||
      length(.builder_deferred_stream_blockers(object)) ||
      isTRUE(item$has_trekker) ||
      !.builder_build_deferred_h5ad_unchanged(deferred)
  ) {
    return(NULL)
  }
  path <- deferred$layer_sources[[item$layer %||% ""]]
  if (!is.character(path) || length(path) != 1L || !nzchar(path)) {
    return(NULL)
  }
  .builder_build_runtime_function(".h5adStreamSource")(
    deferred$file,
    path,
    as.numeric(deferred$n_cells),
    as.numeric(deferred$n_genes)
  )
}

## Read a metadata-only h5ad dataset in full for a Build that needs its
## matrices. The file must be the one that was opened, and the full read must
## have the cells, features, assays, layers, metadata columns and projections
## the plan was made from.
.builder_build_hydrate_deferred <- function(object) {
  deferred <- .builder_build_deferred_h5ad(object)
  reload <- "Add the file again before building."
  ## Before anything is read: a matrix beyond a dgCMatrix cannot be.
  stored <- .builder_deferred_oversize_values(object)
  if (!is.null(stored)) {
    blockers <- .builder_deferred_stream_blockers(object)
    stop(
      if (length(blockers)) {
        .builder_build_runtime_function(".h5adUnbuildableAdvice")(
          stored,
          blockers
        )
      } else {
        paste0(
          .builder_build_runtime_function(".h5adOversizeAdvice")(stored),
          " Change those settings and build again."
        )
      },
      call. = FALSE
    )
  }
  if (!.builder_build_deferred_h5ad_unchanged(deferred)) {
    stop(
      "The h5ad file changed or moved since it was added. ",
      reload,
      call. = FALSE
    )
  }
  read <- builder_read_object(deferred$file, metadata_only = FALSE)
  if (!is.null(read$error)) {
    stop(read$error, call. = FALSE)
  }
  full <- read$object
  layers <- function(value) {
    lapply(value@assays, function(assay) sort(SeuratObject::Layers(assay)))
  }
  same <- identical(colnames(full), colnames(object)) &&
    identical(rownames(full), rownames(object)) &&
    identical(names(full@assays), names(object@assays)) &&
    identical(layers(full), layers(object)) &&
    identical(colnames(full@meta.data), colnames(object@meta.data)) &&
    identical(names(full@reductions), names(object@reductions))
  if (!same) {
    stop(
      "The full read of the h5ad file does not match the dataset that was ",
      "inspected. ",
      reload,
      call. = FALSE
    )
  }
  full
}

## Cut the object down to the cells inside the frozen regions, before any
## analysis or export sees the rest. Per-cell content the cut does not
## follow (trajectories, immune repertoire tables) is refused instead of
## being exported out of step with the cells. When a section also carries a
## coordinate transform (rotation or scale), keep its pre-cut bounds center so
## the exported points and any aligned histology image stay where the canvas
## showed them.
.builder_build_prepare_region_subset <- function(object, item) {
  region_subset <- item$spatial_region_subset
  if (!length(region_subset$sections %||% list())) {
    return(object)
  }
  ## An app keeps every cell. Its plan lists no earlier analysis tables, as for
  ## a cropped CRB, so they are left out here too.
  if (length(item$spatial_subset_sections)) {
    object@misc[BUILDER_REGION_CLEARED_CONTENT] <- NULL
    return(object)
  }
  if (
    length(unlist(item$included_trajectories, use.names = FALSE)) ||
      builder_region_has_immune(item$manifest)
  ) {
    stop(
      "A region subset cannot be combined with trajectories or immune ",
      "repertoire tables yet.",
      call. = FALSE
    )
  }
  transform_pivots <- list()
  for (section in names(item$spatial_coordinate_transforms %||% list())) {
    frame <- builder_region_section_coordinates(object, section)
    if (!is.null(frame) && nrow(frame)) {
      transform_pivots[[section]] <- .spx_coordinate_transform_identity(
        frame
      )$pivot
    }
  }
  object <- builder_region_subset_apply(
    object,
    region_subset,
    expected = item$artifact_identity$cells
  )
  if (length(transform_pivots)) {
    object@misc$.builder_region_transform_pivots <- transform_pivots
  }
  object
}

.builder_build_prepare <- function(object, item) {
  if (
    !is.null(.builder_build_deferred_h5ad(object)) &&
      is.null(.builder_build_deferred_h5ad_stream(object, item))
  ) {
    object <- .builder_build_hydrate_deferred(object)
  }
  if (methods::is(object, "Seurat")) {
    object <- .builder_build_prepare_region_subset(object, item)
    object@reductions <- object@reductions[item$included_projections]
    object@misc$trajectories <- .builder_build_select_trajectories(
      object@misc$trajectories %||% list(),
      item$included_trajectories,
      item$default_trajectory
    )
    object <- builder_prepare_export_layer(object, item$assay, item$layer)
    object <- .builder_build_prepare_qc(object, item)
    object <- .builder_build_prepare_immune(object, item)
    object <- .builder_build_prepare_hidden_tables(object, item)
    for (group in names(item$artifact_identity$group_levels)) {
      values <- object@meta.data[[group]]
      object@meta.data[[group]] <- factor(
        as.character(values),
        levels = item$artifact_identity$group_levels[[group]]
      )
    }
    object <- .builder_build_prepare_trekker(object, item)
    if (length(item$tables %||% list())) {
      object <- builder_attach_tables(
        object,
        builder_materialize_tables(item$tables)
      )
    }
    if (length(item$marker_imports %||% list())) {
      object <- builder_attach_marker_imports(object, item$marker_imports)
    }
  }
  object
}

.builder_build_apply_metadata_policy <- function(object, item) {
  if (!methods::is(object, "Seurat")) {
    return(object)
  }
  retained <- unique(c(
    item$included_groups,
    item$cell_cycle %||% character(),
    item$nUMI,
    item$nGene,
    item$metadata_policy$retained %||% item$metadata_policy$included,
    item$artifact_identity$source_metadata
  ))
  retained <- setdiff(retained, "cell_barcode")
  ## The export writes its own cell_barcode column; a source column of that
  ## name is kept under the name the plan chose.
  renamed_to <- item$metadata_policy$columns$cell_barcode$renamed_to
  source_names <- colnames(object@meta.data)
  if (
    is.character(renamed_to) &&
      length(renamed_to) == 1L &&
      "cell_barcode" %in% source_names
  ) {
    source_names[source_names == "cell_barcode"] <- renamed_to
    colnames(object@meta.data) <- source_names
    retained <- c(retained, renamed_to)
  }
  missing <- setdiff(retained, colnames(object@meta.data))
  if (length(missing)) {
    stop(
      "The source object is missing retained metadata: ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  object@meta.data <- object@meta.data[, retained, drop = FALSE]
  object
}

.builder_build_export <- function(object, item, path, on_progress = NULL) {
  if (!is.null(.builder_build_deferred_h5ad(object))) {
    stream <- .builder_build_deferred_h5ad_stream(object, item)
    if (is.null(stream)) {
      stop(
        "This dataset was opened without its expression matrix. ",
        "Reload it from its source file before building.",
        call. = FALSE
      )
    }
    ## The export writes the H5 expression file from the h5ad block by block
    ## (R/h5ad_stream.R); everything else comes from the object as usual.
    previous <- options(cerebro.expression_stream = stream)
    on.exit(
      {
        options(previous)
        .builder_build_runtime_function(".h5adStreamDrop")(stream)
      },
      add = TRUE
    )
  }
  transform_pivots <- if (methods::is(object, "Seurat")) {
    pivots <- object@misc$.builder_region_transform_pivots
    object@misc$.builder_region_transform_pivots <- NULL
    pivots
  } else {
    NULL
  }
  coordinate_transforms <- item$spatial_coordinate_transforms %||% NULL
  if (
    is.list(coordinate_transforms) &&
      !is.object(coordinate_transforms) &&
      !length(coordinate_transforms)
  ) {
    coordinate_transforms <- NULL
  }
  if (is.list(coordinate_transforms) && is.list(transform_pivots)) {
    for (section in intersect(
      names(coordinate_transforms),
      names(transform_pivots)
    )) {
      coordinate_transforms[[section]]$pivot <- transform_pivots[[section]]
    }
  }
  object <- .builder_build_apply_metadata_policy(object, item)
  region_sections <- names(item$spatial_region_subset$sections)
  subset_sections <- item$spatial_subset_sections
  subset_cells <- if (length(subset_sections)) {
    builder_region_subset_cells(
      object,
      item$spatial_region_subset$sections[names(subset_sections)],
      allow_empty = TRUE
    )$section_cells
  }
  exportFromSeurat(
    object = object,
    assay = item$assay,
    slot = item$layer,
    file = path,
    experiment_name = item$name,
    organism = item$organism,
    groups = item$included_groups,
    main_group = item$default_group,
    cell_cycle = item$cell_cycle %||% NULL,
    nUMI = item$nUMI,
    nGene = item$nGene,
    add_all_meta_data = TRUE,
    projections = as.character(item$included_projections),
    expression_matrix_mode = item$expression_backend,
    codec = "qs2",
    viewer_binary = .builder_viewer_pack_options$mode,
    viewer_binary_threshold = .builder_viewer_pack_options$threshold,
    spatial_coordinate_transforms = coordinate_transforms,
    .on_progress = on_progress,
    .finalize_export = if (length(item$images) || length(region_sections)) {
      function(export) {
        if (length(subset_sections)) {
          for (section in names(subset_sections)) {
            source <- export$spatial[[section]]
            cells <- subset_cells[[section]]
            coordinates <- source[["coordinates"]]
            keep <- rownames(coordinates) %in% cells
            if (sum(keep) != length(cells)) {
              stop("Could not match all region cells in section ", section, ".")
            }
            subset <- source
            subset$coordinates <- coordinates[keep, , drop = FALSE]
            if (!inherits(source$expression, "CerebroSpatialExpressionRef")) {
              subset$expression <- source$expression[,
                rownames(subset$coordinates),
                drop = FALSE
              ]
            }
            subset[c(
              "boundaries",
              "molecules",
              "histology_images",
              "histology_image",
              "histology_image_bounds",
              "histology_alignment"
            )] <- NULL
            export$addSpatialData(subset_sections[[section]], subset)
          }
        } else {
          for (section in intersect(region_sections, names(export$spatial))) {
            export$spatial[[section]]$region_subset_label <- paste0(
              section,
              "_subset_1"
            )
          }
        }
        if (length(item$images)) {
          external <- .builder_apply_external_spatial_appearance(
            export,
            item$images
          )
          if (!is.null(external$error)) {
            stop(external$error, call. = FALSE)
          }
          if (identical(item$spatial_image_storage, "embedded")) {
            .builder_embed_spatial_images(export, item$images)
          }
        }
      }
    },
    verbose = FALSE
  )
  path
}

.builder_build_attach_extras <- function(path, object, item) {
  trekker <- if (methods::is(object, "Seurat")) {
    tryCatch(object@misc$trekker, error = function(error) NULL)
  } else {
    NULL
  }
  if (!is.null(trekker) && length(trekker) && !is.list(trekker)) {
    stop("Trekker data must be a list.", call. = FALSE)
  }
  ## Trekker and the external Spatial appearance are part of the exported
  ## object (see .builder_build_export()); the written CRB is not read back.
  result <- list(
    applied = character(),
    trekker = is.list(trekker) && length(trekker) > 0L
  )
  external <- .builder_build_materialize_spatial_images(item, dirname(path))
  result$external_images <- external$images
  result$external_settings <- external$settings
  result
}

## The centers the sections were turned around: kept from before the cut, or
## taken from the sections themselves when every cell is kept.
.builder_build_region_pivots <- function(object, item) {
  if (!methods::is(object, "Seurat")) {
    return(list())
  }
  pivots <- object@misc$.builder_region_transform_pivots %||% list()
  for (section in intersect(
    names(item$spatial_subset_sections),
    names(item$spatial_coordinate_transforms)
  )) {
    frame <- builder_region_section_coordinates(object, section)
    if (!is.null(frame) && nrow(frame)) {
      pivots[[section]] <- .spx_coordinate_transform_identity(frame)$pivot
    }
  }
  pivots
}

## The same centers, as an already built CRB recorded them.
.builder_build_region_crb_pivots <- function(path, item) {
  sections <- intersect(
    names(item$spatial_region_subset$sections),
    names(item$spatial_coordinate_transforms)
  )
  if (!length(sections)) {
    return(list())
  }
  spatial <- .builder_build_field(
    .builder_build_runtime_function("readCerebro")(path),
    "spatial"
  )
  lapply(
    stats::setNames(nm = sections),
    function(section) spatial[[section]]$coordinate_transform$pivot
  )
}

## The images of an item with drawn regions: an app gets a cut copy for every
## added section, a CRB cut down to the regions gets its images cut.
.builder_build_region_images <- function(item, crop_dir, pivots) {
  images <- item$images %||% list()
  if (
    !length(images) ||
      !length(item$spatial_region_subset$sections %||% list()) ||
      !exists("builder_region_crop_images", mode = "function")
  ) {
    return(list(images = item$images, warnings = character()))
  }
  subset_sections <- item$spatial_subset_sections
  crop_only <- length(subset_sections) > 0L
  ## Warnings of the Build worker only reach its log; hand them to the
  ## result, which lists them under "Build details".
  warnings <- character()
  cropped <- withCallingHandlers(
    builder_region_crop_images(
      images = if (crop_only) {
        images[intersect(names(subset_sections), names(images))]
      } else {
        images
      },
      region_subset = item$spatial_region_subset,
      crop_dir = crop_dir,
      coordinate_transforms = item$spatial_coordinate_transforms %||% list(),
      transform_pivots = pivots(),
      crop_only = crop_only
    ),
    warning = function(warning) {
      warnings <<- c(
        warnings,
        paste0(item$name, ": ", conditionMessage(warning))
      )
      invokeRestart("muffleWarning")
    }
  )
  if (crop_only) {
    names(cropped) <- unname(subset_sections[names(cropped)])
    cropped <- c(images, cropped)
  }
  list(images = cropped, warnings = warnings)
}

.builder_build_materialize_spatial_images <- function(item, stage) {
  opaque_component <- function(value, prefix) {
    original <- enc2utf8(as.character(value)[[1L]])
    digest <- substr(
      as.character(digest::digest(
        charToRaw(original),
        algo = "md5",
        serialize = FALSE
      )),
      1L,
      12L
    )
    paste0(prefix, "-", digest)
  }
  images <- list()
  settings <- list()
  materialized_paths <- character()
  ## Embedded section images are already in the CRB (.builder_build_export());
  ## only a Trekker image is still a file beside the App.
  collection_input <- if (identical(item$spatial_image_storage, "embedded")) {
    list()
  } else {
    item$images %||% list()
  }
  if (!is.null(item$trekker_alignment)) {
    collection_input[["trekker"]] <- item$trekker_alignment
  }
  collection <- builder_image_collection_normalize(collection_input)
  for (section_id in names(collection)) {
    section_dir <- file.path(
      stage,
      ".spatial",
      opaque_component(item$id, "d"),
      opaque_component(section_id, "s")
    )
    dir.create(
      section_dir,
      recursive = TRUE,
      mode = "0700",
      showWarnings = FALSE
    )
    for (label in names(collection[[section_id]])) {
      record <- collection[[section_id]][[label]]
      source_path <- tryCatch(
        normalizePath(record$source_path, winslash = "/", mustWork = TRUE),
        error = function(error) NULL
      )
      if (is.null(source_path) || !isTRUE(file_test("-f", source_path))) {
        stop("A Builder Spatial image asset is missing.", call. = FALSE)
      }
      source <- record[["source", exact = TRUE]]
      image_name <- if (is.list(source)) {
        source$name %||% source_path
      } else {
        source_path
      }
      ## The image was decoded and checked when it was added, and its bytes'
      ## MD5 recorded. The same bytes need no second decode (2.13 s for the 44
      ## EAE images against 0.06 s for their MD5): only the type, the size and
      ## the MD5 are used below.
      recorded_md5 <- record$source_content_md5
      ext <- .builder_file_extension(image_name)
      inspected <- if (
        is.character(recorded_md5) &&
          length(recorded_md5) == 1L &&
          grepl("^[[:xdigit:]]{32}$", recorded_md5) &&
          ext %in% c("png", "jpg", "jpeg") &&
          identical(
            unname(as.character(tools::md5sum(source_path))),
            recorded_md5
          )
      ) {
        list(
          mime = if (identical(ext, "png")) "image/png" else "image/jpeg",
          bytes = unname(file.size(source_path)),
          source_content_md5 = recorded_md5
        )
      } else {
        builder_read_image(source_path, filename = image_name)
      }
      if (!is.null(inspected$error)) {
        stop(inspected$error, call. = FALSE)
      }
      if (
        !is.null(record$source_content_md5) &&
          !identical(record$source_content_md5, inspected$source_content_md5)
      ) {
        stop(
          "A Builder Spatial image failed its integrity check.",
          call. = FALSE
        )
      }
      extension <- switch(
        inspected$mime,
        `image/png` = "png",
        `image/jpeg` = "jpg",
        stop("Builder image has an unsupported MIME type.", call. = FALSE)
      )
      filename <- paste0(
        opaque_component(
          paste(
            label,
            if (is.list(source)) source$name %||% "" else "",
            inspected$source_content_md5,
            sep = "::"
          ),
          "i"
        ),
        ".",
        extension
      )
      materialized <- file.path(section_dir, filename)
      if (materialized %in% materialized_paths || file.exists(materialized)) {
        stop("Builder Spatial image asset paths must be unique.", call. = FALSE)
      }
      if (!.builder_build_copy_file(source_path, materialized)) {
        stop("A Builder Spatial image could not be copied.", call. = FALSE)
      }
      if (
        !identical(unname(file.size(materialized)), inspected$bytes) ||
          !identical(
            unname(as.character(tools::md5sum(materialized))),
            inspected$source_content_md5
          )
      ) {
        unlink(materialized, force = TRUE)
        stop(
          "A Builder Spatial image copy failed its integrity check.",
          call. = FALSE
        )
      }
      materialized_paths <- c(materialized_paths, materialized)
      materialized <- normalizePath(
        materialized,
        winslash = "/",
        mustWork = TRUE
      )
      descriptor <- list(
        path = materialized,
        bounds = unlist(record$base_bounds[c("xmin", "xmax", "ymin", "ymax")])
      )
      if (.builder_alignment_valid_bounds(record$viewport_bounds)) {
        descriptor$viewport_bounds <- unlist(record$viewport_bounds[c(
          "xmin",
          "xmax",
          "ymin",
          "ymax"
        )])
      }
      descriptor$label <- record$image_label %||% label
      scope <- intersect(c("roi_field", "roi_value"), names(record))
      descriptor[scope] <- record[scope]
      images[[item$id]][[section_id]][[label]] <- descriptor
      settings[[item$id]][[section_id]][[label]] <-
        builder_alignment_viewer_setting(record)
    }
  }
  list(images = images, settings = settings)
}

## The worker's App tree identity is a diagnostic the coordinator compares with
## its own full read of the same tree, and the coordinator separately checks
## every private-data copy against the inputs it hashes itself. Seeding the
## copied CRB and sidecar entries from the request's input MD5s therefore
## skips a whole re-read of the data here without weakening either check: a
## bad copy still fails publication.
.builder_build_app_tree_seed <- function(app_dir, request) {
  entries <- list()
  record_entry <- function(target, size, md5) {
    if (is.null(target)) {
      return(invisible(NULL))
    }
    fingerprint <- tryCatch(
      .builder_app_file_fingerprint(fs::file_info(
        file.path(app_dir, target),
        fail = TRUE,
        follow = FALSE
      )),
      error = function(error) NULL
    )
    if (
      is.list(fingerprint) &&
        identical(fingerprint$type, "file") &&
        identical(fingerprint$size, as.double(size))
    ) {
      entries[[target]] <<- c(
        list(path = target),
        fingerprint,
        list(md5 = tolower(md5))
      )
    }
  }
  for (content in request$content_identities %||% list()) {
    expected_files <- Filter(
      function(entry) is.list(entry) && identical(entry$type, "file"),
      c(
        list(content$crb),
        unname(content$backend$entries %||% list()),
        unname(content$spatial_molecules$entries %||% list()),
        unname(content$viewer_pack$entries %||% list()),
        unname(content$immune_sidecar$entries %||% list())
      )
    )
    for (expected in expected_files) {
      record_entry(expected$path, expected$size, expected$md5)
    }
  }
  spatial_images <- request$spatial_images %||% list()
  spatial_identities <- request$spatial_image_identities %||% list()
  for (dataset in names(spatial_images)) {
    sections <- spatial_images[[dataset]] %||% list()
    for (section in names(sections)) {
      records <- sections[[section]] %||% list()
      for (label in names(records)) {
        record <- records[[label]]
        identity <- tryCatch(
          spatial_identities[[dataset]][[section]][[label]],
          error = function(error) NULL
        )
        if (
          is.list(record) &&
            is.list(identity) &&
            identical(identity$type, "file")
        ) {
          target <- tryCatch(
            .builder_app_spatial_target(dataset, section, label, record$path),
            error = function(error) NULL
          )
          record_entry(target, identity$size, identity$md5)
        }
      }
    }
  }
  list(entries = entries)
}

builder_build_hooks <- function() {
  list(
    open_snapshot = builder_open_snapshot,
    prepare = .builder_build_prepare,
    run_analyses = function(object, item, on_progress = function(...) NULL) {
      settings <- item
      settings$groups <- item$included_groups
      builder_run_analyses(
        object,
        item$analyses,
        settings,
        on_progress = on_progress
      )
    },
    export = .builder_build_export,
    attach_extras = .builder_build_attach_extras,
    verify = builder_verify_crb,
    build_app = builder_build_app
  )
}

#' Execute one frozen BuildPlan without publishing its outputs.
builder_execute_plan <- function(
  plan,
  stage,
  snapshots,
  hooks = builder_build_hooks(),
  auth_material = NULL,
  objects = list(),
  on_progress = NULL,
  check_cancel = NULL
) {
  on.exit(auth_material <- NULL, add = TRUE)
  if (!inherits(plan, "builder_build_plan") || !is.list(plan$items)) {
    stop("Build execution requires a frozen BuildPlan.", call. = FALSE)
  }
  if (!.builder_build_text(stage) || !dir.exists(stage)) {
    stop("Build execution requires an existing assigned stage.", call. = FALSE)
  }
  if (nzchar(Sys.readlink(stage))) {
    stop("The assigned stage cannot be a symbolic link.", call. = FALSE)
  }
  stage <- normalizePath(stage, winslash = "/", mustWork = TRUE)
  auth_enabled <- isTRUE(plan$app_auth$enabled)
  cleanup_complete <- !auth_enabled
  on.exit(
    {
      if (!cleanup_complete && auth_enabled) {
        cleaned <- try(
          .builder_auth_remove_partial_material(stage),
          silent = TRUE
        )
        if (inherits(cleaned, "try-error") || !isTRUE(cleaned)) {
          stop(
            "The authentication files could not be cleaned up.",
            call. = FALSE
          )
        }
      }
    },
    add = TRUE
  )
  if (auth_enabled) {
    auth_material <- tryCatch(
      builder_auth_validate_material(auth_material, stage),
      error = function(error) error
    )
    if (inherits(auth_material, "condition")) {
      return(.builder_build_failure(conditionMessage(auth_material)))
    }
  } else if (!is.null(auth_material)) {
    return(.builder_build_failure(
      "A public build cannot use authentication material."
    ))
  }
  if (isTRUE(plan$make_app) && !identical(plan$app_contract_version, 1L)) {
    return(.builder_build_failure(
      "Generated-app execution requires frozen contract version 1."
    ))
  }
  if (!is.list(snapshots)) {
    stop("Build execution requires a snapshot registry.", call. = FALSE)
  }
  required_hooks <- c(
    "open_snapshot",
    "prepare",
    "run_analyses",
    "export",
    "attach_extras",
    "verify"
  )
  if (!all(vapply(hooks[required_hooks], is.function, logical(1)))) {
    stop("Build execution hooks are incomplete.", call. = FALSE)
  }
  report_progress <- function(phase, detail = NULL) {
    if (is.function(on_progress)) {
      progress_result <- try(
        if (is.null(detail)) {
          on_progress(phase)
        } else {
          on_progress(phase, detail)
        },
        silent = TRUE
      )
      if (
        inherits(attr(progress_result, "condition"), "builder_build_cancelled")
      ) {
        stop(attr(progress_result, "condition"))
      }
    }
    invisible(NULL)
  }
  # Dataset/step detail for the overlay; only for callbacks that take it, so
  # a phase-only callback still sees each phase once.
  detail_progress <- is.function(on_progress) &&
    .builder_build_hook_accepts(on_progress, "detail")
  item_count <- length(plan$items)
  item_index <- 0L
  item_name <- NULL
  ## The current dataset's steps: opening, preparing, each analysis, each part
  ## of the CRB export and verifying. `steps_done` counts those finished, so
  ## the Build progress can show how far one long dataset has got.
  steps_total <- 0L
  steps_done <- 0L
  export_parts <- get0(".exportProgressParts", inherits = TRUE) %||%
    get(".exportProgressParts", envir = asNamespace("CerebroNexus"))
  analysis_ids <- vapply(builder_analysis_steps(), `[[`, character(1L), "id")
  report_step <- function(label) {
    if (isTRUE(detail_progress)) {
      report_progress(
        "datasets",
        list(
          dataset_index = item_index,
          dataset_count = item_count,
          dataset_name = item_name,
          step_label = label,
          steps_done = min(steps_done, steps_total),
          steps_total = steps_total
        )
      )
    }
    invisible(NULL)
  }
  # Checked between datasets and between hooks so Stop does not wait for
  # every remaining dataset to finish loading, analysing and exporting.
  cancel_point <- function() {
    if (is.function(check_cancel)) {
      check_cancel()
    }
    invisible(NULL)
  }
  report_progress("datasets")

  result <- list(
    state = "success",
    publishable = FALSE,
    error = NULL,
    failures = character(),
    built = character(),
    labels = character(),
    verifications = list(),
    analysis_log = character(),
    failed_analyses = character(),
    retry_closure = character(),
    app_dir = NULL,
    app_verification = NULL,
    app_tree_identity = NULL,
    stage = stage
  )
  copied_file_identities <- stats::setNames(
    lapply(plan$items, function(item) list()),
    vapply(plan$items, `[[`, character(1L), "id")
  )
  for (item in plan$items) {
    cancel_point()
    item_index <- item_index + 1L
    item_name <- item$name %||% item$id
    reused <- item$reused_artifact %||% NULL
    steps_done <- 0L
    if (is.list(reused)) {
      steps_total <- 1L
      report_step("Reusing CRB")
      if (
        !.builder_build_safe_relative(item$filename) ||
          !is.character(reused$path) ||
          length(reused$path) != 1L ||
          is.na(reused$path) ||
          !file.exists(reused$path) ||
          dir.exists(reused$path)
      ) {
        return(.builder_build_failure(paste0(
          item$name,
          ": the reusable CRB is unavailable or has changed."
        )))
      }
      target <- file.path(stage, item$filename)
      target_within_stage <- .builder_build_path_within(
        target,
        stage,
        must_exist = FALSE
      )
      copied_identity <- NULL
      copied <- target_within_stage &&
        .builder_build_copy_verified(
          reused$path,
          target,
          reused$fingerprint %||% list(),
          .digest_file = if (isTRUE(plan$make_app)) {
            function(path) {
              copied_identity <<- .builder_app_capture_file_identity(
                path,
                item$name
              )
              copied_identity$md5
            }
          } else {
            tools::md5sum
          }
        )
      if (!copied) {
        return(.builder_build_failure(paste0(
          item$name,
          ": the reusable CRB could not be staged."
        )))
      }
      if (!is.null(copied_identity)) {
        copied_file_identities[[item$id]][[item$filename]] <- copied_identity
      }
      members <- reused$members %||% list()
      for (member in members) {
        member_source <- member$resolved_path %||% NULL
        member_target <- member$target %||% NULL
        if (
          !is.character(member_source) ||
            length(member_source) != 1L ||
            is.na(member_source) ||
            !file.exists(member_source) ||
            !.builder_build_safe_relative(member_target %||% "")
        ) {
          return(.builder_build_failure(paste0(
            item$name,
            ": a reusable CRB companion file is unavailable."
          )))
        }
        destination <- file.path(stage, member_target)
        dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
        member_identity <- NULL
        destination_within_stage <- .builder_build_path_within(
          destination,
          stage,
          must_exist = FALSE
        )
        member_copied <- destination_within_stage &&
          .builder_build_copy_verified(
            member_source,
            destination,
            member$fingerprint %||% list(),
            .digest_file = if (isTRUE(plan$make_app)) {
              function(path) {
                member_identity <<- .builder_app_capture_file_identity(
                  path,
                  member_target
                )
                member_identity$md5
              }
            } else {
              tools::md5sum
            }
          )
        if (!member_copied) {
          return(.builder_build_failure(paste0(
            item$name,
            ": a reusable CRB companion file could not be staged."
          )))
        }
        if (!is.null(member_identity)) {
          copied_file_identities[[item$id]][[member_target]] <-
            member_identity
        }
      }
      verified <- .builder_build_reused_verification(
        reused$verification %||% NULL,
        target,
        item
      )
      if (is.null(verified)) {
        verified <- .builder_build_raise_cancel(tryCatch(
          hooks$verify(target, item),
          error = function(error) error
        ))
      }
      if (inherits(verified, "condition") || !isTRUE(verified$valid)) {
        message <- if (inherits(verified, "condition")) {
          conditionMessage(verified)
        } else {
          "Artifact verification did not return a valid result."
        }
        return(.builder_build_failure(paste0(item$name, ": ", message)))
      }
      crop_dir <- tempfile("cerebro-builder-region-crops-")
      on.exit(unlink(crop_dir, recursive = TRUE, force = TRUE), add = TRUE)
      external <- tryCatch(
        {
          ## Embedded images are already in the reused CRB.
          if (!identical(item$spatial_image_storage, "embedded")) {
            region_images <- .builder_build_region_images(
              item,
              crop_dir,
              function() .builder_build_region_crb_pivots(target, item)
            )
            item$images <- region_images$images
            result$warnings <- c(result$warnings, region_images$warnings)
          }
          .builder_build_materialize_spatial_images(item, stage)
        },
        error = function(error) error
      )
      if (inherits(external, "condition")) {
        return(.builder_build_failure(paste0(
          item$name,
          ": ",
          conditionMessage(external)
        )))
      }
      if (length(external$images[[item$id]] %||% list())) {
        result$spatial_images[[item$id]] <- external$images[[item$id]]
        result$spatial_image_settings[[item$id]] <-
          external$settings[[item$id]]
      }
      result$built <- c(result$built, stats::setNames(target, item$id))
      result$labels <- c(result$labels, item$name)
      result$verifications[[item$id]] <- verified
      next
    }
    snapshot <- snapshots[[item$id]]
    object <- objects[[item$id]] %||% NULL
    if (is.null(snapshot) && is.null(object)) {
      return(.builder_build_failure(paste0(
        "The frozen snapshot is missing for ",
        item$name,
        "."
      )))
    }
    opening <- is.null(object)
    analysis_count <- sum(analysis_ids %in% item$analyses)
    steps_total <- opening + 2L + analysis_count + length(export_parts)
    if (opening) {
      report_step("Opening dataset")
    }
    object <- if (!is.null(object)) {
      object
    } else {
      .builder_build_raise_cancel(tryCatch(
        hooks$open_snapshot(snapshot),
        error = function(error) error
      ))
    }
    cancel_point()
    if (inherits(object, "condition")) {
      return(.builder_build_failure(paste0(
        item$name,
        ": ",
        conditionMessage(object)
      )))
    }
    steps_done <- as.integer(opening)
    report_step("Preparing dataset")
    object <- .builder_build_raise_cancel(tryCatch(
      hooks$prepare(object, item),
      error = function(error) error
    ))
    cancel_point()
    if (inherits(object, "condition")) {
      return(.builder_build_failure(paste0(
        item$name,
        ": ",
        conditionMessage(object)
      )))
    }
    steps_done <- steps_done + 1L
    analyses_from <- steps_done
    analyses_started <- 0L
    analyses <- .builder_build_raise_cancel(tryCatch(
      if (.builder_build_hook_accepts(hooks$run_analyses, "on_progress")) {
        hooks$run_analyses(
          object,
          item,
          on_progress = function(label = NULL, ...) {
            cancel_point()
            ## Each call starts the next analysis.
            steps_done <<- analyses_from + analyses_started
            analyses_started <<- analyses_started + 1L
            if (.builder_build_text(label)) {
              report_step(label)
            }
          }
        )
      } else {
        hooks$run_analyses(object, item)
      },
      error = function(error) error
    ))
    cancel_point()
    if (inherits(analyses, "condition")) {
      return(.builder_build_failure(paste0(
        item$name,
        ": ",
        conditionMessage(analyses)
      )))
    }
    if (length(analyses$log)) {
      result$analysis_log <- c(
        result$analysis_log,
        paste0(item$name, ": ", analyses$log)
      )
    }
    if (length(analyses$failed)) {
      failed <- analyses$failed[[1L]]
      graph <- item$analysis_dependency_graph
      if (is.null(graph) || !failed %in% names(graph)) {
        graph <- builder_analysis_graph(item$analyses)
      }
      result$state <- "needs_decision"
      result$failed_analyses <- failed
      result$failed_dataset_id <- item$id
      result$retry_closure <- builder_retry_closure(graph, failed)
      result$failures <- paste0(item$name, ": analysis `", failed, "` failed.")
      return(result)
    }
    object <- analyses$object
    steps_done <- analyses_from + analysis_count
    if (!.builder_build_safe_relative(item$filename)) {
      return(.builder_build_failure(
        "A build artifact target is outside the assigned stage."
      ))
    }
    target <- file.path(stage, item$filename)
    if (!.builder_build_path_within(target, stage, must_exist = FALSE)) {
      return(.builder_build_failure(
        "A build artifact target is outside the assigned stage."
      ))
    }
    report_step("Writing CRB")
    export_from <- steps_done
    ## Parts that do not apply (no spatial data, no Viewer Pack) are never
    ## reported, so count the parts that run instead of their position.
    parts_run <- 0L
    export_progress <- function(part) {
      steps_done <<- export_from + parts_run
      parts_run <<- parts_run + 1L
      report_step(paste0("Writing CRB: ", part))
    }
    crop_dir <- tempfile("cerebro-builder-region-crops-")
    on.exit(unlink(crop_dir, recursive = TRUE, force = TRUE), add = TRUE)
    region_images <- .builder_build_region_images(item, crop_dir, function() {
      .builder_build_region_pivots(object, item)
    })
    item$images <- region_images$images
    result$warnings <- c(result$warnings, region_images$warnings)
    export_diagnostics <- NULL
    exported <- tryCatch(
      withCallingHandlers(
        if (.builder_build_hook_accepts(hooks$export, "on_progress")) {
          hooks$export(object, item, target, on_progress = export_progress)
        } else {
          hooks$export(object, item, target)
        },
        error = function(error) {
          captured <- try(
            .builder_build_condition_diagnostics(error, sys.calls()),
            silent = TRUE
          )
          if (!inherits(captured, "try-error")) {
            export_diagnostics <<- captured
          }
          invisible(NULL)
        }
      ),
      error = function(error) error
    )
    .builder_build_raise_cancel(exported)
    cancel_point()
    if (inherits(exported, "condition")) {
      failure <- .builder_build_failure(paste0(
        item$name,
        ": ",
        conditionMessage(exported)
      ))
      if (is.null(export_diagnostics)) {
        export_diagnostics <- tryCatch(
          .builder_build_condition_diagnostics(exported, list()),
          error = function(error) NULL
        )
      }
      failure$diagnostics <- list(export = export_diagnostics)
      return(failure)
    }
    if (!.builder_build_path_within(exported, stage, must_exist = TRUE)) {
      return(.builder_build_failure(
        "A build artifact was written outside the assigned stage."
      ))
    }
    extras <- .builder_build_raise_cancel(tryCatch(
      hooks$attach_extras(exported, object, item),
      error = function(error) error
    ))
    if (inherits(extras, "condition")) {
      return(.builder_build_failure(paste0(
        item$name,
        ": ",
        conditionMessage(extras)
      )))
    }
    if (length(extras$external_images %||% list())) {
      result$spatial_images[[item$id]] <- extras$external_images[[item$id]]
      result$spatial_image_settings[[item$id]] <-
        extras$external_settings[[item$id]]
    }
    objects[[item$id]] <- NULL
    object <- NULL
    analyses <- NULL
    extras <- NULL
    invisible(gc(FALSE))
    if (parts_run > 0L) {
      steps_total <- steps_total - (length(export_parts) - parts_run)
    } else {
      parts_run <- length(export_parts)
    }
    steps_done <- export_from + parts_run
    report_step("Verifying CRB")
    verified <- .builder_build_raise_cancel(tryCatch(
      hooks$verify(exported, item),
      error = function(error) error
    ))
    if (inherits(verified, "condition") || !isTRUE(verified$valid)) {
      message <- if (inherits(verified, "condition")) {
        conditionMessage(verified)
      } else {
        "Artifact verification did not return a valid result."
      }
      return(.builder_build_failure(paste0(item$name, ": ", message)))
    }
    result$built <- c(result$built, stats::setNames(exported, item$id))
    result$labels <- c(result$labels, item$name)
    result$verifications[[item$id]] <- verified
  }
  if (isTRUE(plan$make_app)) {
    report_progress("viewer")
    if (!is.function(hooks$build_app)) {
      return(.builder_build_failure(
        "Generated-App build hooks are incomplete."
      ))
    }
    app_plan <- plan
    for (index in seq_along(app_plan$items)) {
      dataset <- app_plan$items[[index]]$id
      app_plan$items[[index]]$external_images <-
        result$spatial_images[[dataset]] %||% list()
      app_plan$items[[index]]$external_image_settings <-
        result$spatial_image_settings[[dataset]] %||% list()
    }
    verified_preflight <- lapply(app_plan$items, function(item) {
      result$verifications[[item$id]] %||% list()
    })
    verified_spatial_backends <- if (
      all(vapply(
        verified_preflight,
        function(verification) is.list(verification$bundle_preflight),
        logical(1)
      ))
    ) {
      stats::setNames(
        lapply(
          verified_preflight,
          function(verification) {
            verification$bundle_preflight$spatial_backend %||% NULL
          }
        ),
        plan$dataset_order
      )
    } else {
      NULL
    }
    request <- tryCatch(
      builder_app_bundle_request(
        app_plan,
        result$built,
        result$labels,
        verified_spatial_backends = verified_spatial_backends,
        previous_file_identities = copied_file_identities,
        viewer_packs = builder_planned_viewer_packs(app_plan$items),
        verified_immune_backends = stats::setNames(
          lapply(verified_preflight, function(verification) {
            verification$immune_sidecar %||% NULL
          }),
          plan$dataset_order
        )
      ),
      error = function(error) error
    )
    if (inherits(request, "condition")) {
      return(.builder_build_failure(conditionMessage(request)))
    }
    cacheable <- all(vapply(
      verified_preflight,
      function(verification) {
        is.list(verification$bundle_preflight) &&
          is.list(verification$file_fingerprint)
      },
      logical(1)
    ))
    clear_preflight <- .builder_build_runtime_function(
      ".clearBundlePreflightCache"
    )
    cache_preflight <- .builder_build_runtime_function(
      ".cacheBundlePreflightData"
    )
    clear_preflight()
    on.exit(clear_preflight(), add = TRUE)
    if (cacheable) {
      preflight_data <- list(
        backends = stats::setNames(
          lapply(verified_preflight, function(x) x$bundle_preflight$backend),
          plan$dataset_order
        ),
        spatial_backends = stats::setNames(
          lapply(
            verified_preflight,
            function(x) x$bundle_preflight$spatial_backend
          ),
          plan$dataset_order
        ),
        immune_backends = stats::setNames(
          lapply(
            verified_preflight,
            function(x) x$bundle_preflight$immune_backend
          ),
          plan$dataset_order
        ),
        viewer_pack_valid = vapply(
          verified_preflight,
          function(x) isTRUE(x$bundle_preflight$viewer_pack_valid),
          logical(1)
        ),
        spatial_catalogs = stats::setNames(
          lapply(
            verified_preflight,
            function(x) x$bundle_preflight$spatial_catalog
          ),
          plan$dataset_order
        ),
        dataset_catalog = stats::setNames(
          lapply(verified_preflight, function(x) {
            x$bundle_preflight$dataset_info
          }),
          plan$dataset_order
        )
      )
      fingerprints <- stats::setNames(
        lapply(verified_preflight, `[[`, "file_fingerprint"),
        plan$dataset_order
      )
      cache_preflight(
        request$cerebro_data,
        preflight_data,
        fingerprints
      )
    }
    app_dir <- tryCatch(
      hooks$build_app(request, stage, auth_material = auth_material),
      error = function(error) error
    )
    if (inherits(app_dir, "condition")) {
      return(.builder_build_failure(conditionMessage(app_dir)))
    }
    auth_env_file <- if (auth_enabled) {
      file.path(app_dir, "viewer-auth.env")
    } else {
      NULL
    }
    app_tree_identity <- tryCatch(
      .builder_app_tree_summary(.builder_app_tree_identity(
        app_dir,
        .previous = .builder_build_app_tree_seed(app_dir, request)
      )),
      error = identity
    )
    if (
      inherits(app_tree_identity, "condition") ||
        !is.list(app_tree_identity) ||
        .builder_app_has_reference(app_tree_identity)
    ) {
      return(.builder_build_failure(
        if (inherits(app_tree_identity, "condition")) {
          conditionMessage(app_tree_identity)
        } else {
          "The staged App identity is invalid."
        }
      ))
    }
    result$app_dir <- app_dir
    result$app_tree_identity <- app_tree_identity
    cleaned_assets <- tryCatch(
      .builder_build_cleanup_spatial_assets(stage),
      error = function(error) error
    )
    if (inherits(cleaned_assets, "condition")) {
      return(.builder_build_failure(conditionMessage(cleaned_assets)))
    }
  }
  if (auth_enabled) {
    cleaned <- try(
      builder_auth_cleanup_material(
        auth_material,
        stage,
        keep_env = FALSE
      ),
      silent = TRUE
    )
    if (inherits(cleaned, "try-error")) {
      return(.builder_build_failure(
        "The authentication files could not be cleaned up."
      ))
    }
    cleanup_complete <- TRUE
    result$auth_enabled <- TRUE
    result$auth_env_file <- auth_env_file
  } else {
    result$auth_enabled <- FALSE
    result$auth_env_file <- NULL
  }
  result$publishable <- length(result$built) == length(plan$items)
  result
}
