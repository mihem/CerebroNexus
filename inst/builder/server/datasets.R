## Builder server: datasets.

## -- the rail ------------------------------------------------------------
## Send `patch()` whenever it changes, and `sync_patch()` when the browser
## asks for a resync through `sync_input` (NULL: no resync); returns the last
## patch the change observer sent.
rail_patch_channel <- function(message, sync_input, patch, sync_patch = patch) {
  last_patch <- reactiveVal(NULL)
  observe({
    next_patch <- patch()
    if (identical(next_patch, isolate(last_patch()))) {
      return()
    }
    last_patch(next_patch)
    session$sendCustomMessage(message, next_patch)
  })
  if (!is.null(sync_input)) {
    observeEvent(
      input[[sync_input]],
      {
        session$sendCustomMessage(message, sync_patch())
      },
      ignoreInit = TRUE
    )
  }
  last_patch
}

dataset_rail_row_cache <- new.env(parent = emptyenv())
dataset_rail_patch <- function(force_html = FALSE) {
  builder_dataset_rail_patch(
    store(),
    current(),
    checked_dataset_ids(),
    dataset_checkpoint_states(),
    row_cache = dataset_rail_row_cache,
    force_html = force_html,
    state_cache = builder_dataset_state_cache
  )
}
last_dataset_rail_patch <- rail_patch_channel(
  "builder_dataset_rail_patch",
  "builder_dataset_rail_sync",
  dataset_rail_patch,
  function() dataset_rail_patch(force_html = TRUE)
)
last_import_rail_patch <- rail_patch_channel(
  "builder_import_rail_patch",
  NULL,
  function() {
    builder_import_rail_patch(
      imports()$entries,
      active_import_id(),
      length(store()$datasets %||% list())
    )
  }
)

observeEvent(input$duplicate_ds, {
  event <- input$duplicate_ds
  if (!is.list(event) || !builder_stage_has_text(event$id) ||
      dataset_mutations_locked()) {
    return()
  }
  entry <- isolate(entry_of(event$id))
  session_worker <- isolate(worker())
  current_protocol <- isolate(protocol())
  if (is.null(entry) || !is.list(entry$snapshot) ||
      !identical(entry$load_state %||% "loaded", "loaded") ||
      !inherits(session_worker, "builder_worker") || is.null(current_protocol) ||
      !builder_protocol_is_quiescent(current_protocol)) {
    builder_notify("info", "Wait for the dataset to finish loading before duplicating it.")
    return()
  }
  state <- isolate(store())
  entries <- state$datasets
  allocation <- builder_project_allocate_dataset_id(
    isolate(seq_id()),
    builder_project_allocation_ids(
      entries = entries,
      import_entries = isolate(imports())$entries,
      reserved_ids = c(state$last_removed$id, builder_project_dataset_reservations(
        isolate(builder_project())$manifest %||% list()
      )$ids)
    )
  )
  copy <- entry
  copy$id <- copy$source_id <- copy$output_id <- allocation$id
  copy$revision <- 1L
  copy$settings <- entry$source_settings %||% builder_default_settings(
    entry$profile, entry$settings$name, dataset_profile = entry$dataset_profile
  )
  copy$settings$name <- builder_unique_dataset_name(
    paste0(entry$settings$name, " — Copy"),
    vapply(entries, function(entry) entry$settings$name, character(1))
  )
  copy$example <- NULL
  copy$import_elapsed_ms <- NULL
  copy$project_artifact <- NULL
  updated <- tryCatch({
    next_state <- builder_reduce_state(state, list(type = "add", entry = copy), trusted = TRUE)
    next_worker <- builder_worker_register_snapshot(session_worker, copy$id, copy$snapshot)
    next_protocol <- builder_protocol_dataset(
      current_protocol, copy$id, copy$revision, .builder_worker_identity(copy$snapshot)
    )
    .builder_session_process(session_worker)$run(
      function(id, source_id) {
        snapshots <- get(".builder_snapshots", envir = globalenv())
        assign(id, get(source_id, envir = snapshots, inherits = FALSE), envir = snapshots)
        invisible(TRUE)
      },
      args = list(id = copy$id, source_id = entry$id)
    )
    list(state = next_state, worker = next_worker, protocol = next_protocol)
  }, error = identity)
  if (inherits(updated, "condition")) {
    builder_notify("error", paste("Could not duplicate the dataset:", conditionMessage(updated)))
    return()
  }
  seq_id(allocation$sequence)
  worker(updated$worker)
  protocol(updated$protocol)
  store(updated$state)
  builder_notify("info", "Dataset copied using the loaded source. The copy starts with default settings.", duration = 4)
})

## -- keep the current entry's settings in step with Core -----------------
core_setting_inputs <- c(
  name = "core-name",
  organism = "core-organism",
  assay = "core-assay",
  layer = "core-layer",
  nUMI = "core-nUMI",
  nGene = "core-nGene",
  expression_backend = "core-backend"
)
observeEvent(
  input[["core-assay"]],
  {
    id <- current()
    if (
      is.null(id) ||
        !identical(input[["core-rendered_for"]], id)
    ) {
      return()
    }
    e <- isolate(entry_of(id))
    req(e)
    assay <- builder_core_resolve_assay(
      e$profile,
      input[["core-assay"]],
      fallback = e$settings$assay
    )
    if (is.null(assay)) {
      return()
    }
    if (!identical(assay, input[["core-assay"]])) {
      freezeReactiveValue(input, "core-assay")
      updateSelectInput(
        session,
        "core-assay",
        choices = builder_core_available_assays(e$profile),
        selected = assay
      )
      return()
    }
    controls <- builder_core_assay_controls(
      e$profile,
      e$settings,
      assay
    )
    if (is.null(controls)) {
      return()
    }
    for (field in names(controls)) {
      freezeReactiveValue(input, paste0("core-", field))
      updateSelectInput(
        session,
        paste0("core-", field),
        choices = controls[[field]]$choices,
        selected = controls[[field]]$selected
      )
    }
  },
  ignoreInit = TRUE
)
observe({
  id <- current()
  rendered_for <- input[["core-rendered_for"]]
  if (is.null(id) || !identical(rendered_for, id)) {
    return()
  }
  values <- lapply(core_setting_inputs, function(input_id) input[[input_id]])
  if (any(vapply(values, is.null, logical(1)))) {
    return()
  }
  entry <- builder_upgrade_viewer_content_entry(isolate(entry_of(id)))
  req(entry)
  next_settings <- entry$settings
  profile <- entry$profile %||% list()
  stored_assay <- entry$settings$assay
  stored_layer <- entry$settings$layer
  stored_layers <- profile$assay_profiles[[stored_assay]]$layers %||%
    character()
  layer_missing <- builder_stage_has_text(stored_layer) &&
    !stored_layer %in% stored_layers
  for (setting in names(core_setting_inputs)) {
    next_settings[[setting]] <- values[[setting]]
  }
  resolved_assay <- builder_core_resolve_assay(
    entry$profile,
    next_settings$assay,
    fallback = stored_assay
  )
  if (is.null(resolved_assay)) {
    return()
  }
  if (!identical(resolved_assay, next_settings$assay)) {
    next_settings$assay <- resolved_assay
    freezeReactiveValue(input, "core-assay")
    updateSelectInput(
      session,
      "core-assay",
      choices = builder_core_available_assays(entry$profile),
      selected = resolved_assay
    )
  }
  assay_controls <- builder_core_assay_controls(
    entry$profile,
    next_settings,
    resolved_assay
  )
  if (is.null(assay_controls)) {
    return()
  }
  for (field in names(assay_controls)) {
    ## An empty choice (no QC column at all) is stored as NULL: the settings
    ## reducer rejects character(0) and would drop the whole edit.
    selected <- assay_controls[[field]]$selected
    next_settings[field] <- list(if (length(selected)) selected)
  }
  if (
    layer_missing &&
      identical(values$assay, stored_assay) &&
      identical(values$layer, stored_layer)
  ) {
    next_settings$layer <- stored_layer
  }
  if (!next_settings$organism %in% c("hg", "mm")) {
    next_settings$analyses <- setdiff(
      next_settings$analyses %||% character(),
      "percent_mt_ribo"
    )
  }
  entry$settings <- next_settings
  replace_entry(entry)
})

## The upgraded entry of the current dataset while the Configure pane is
## rendered for it; NULL while it shows another dataset (or none). Both inputs
## are read every time, so a renderUI caller depends on each of them.
rendered_core_entry <- function() {
  id <- current()
  rendered_for <- input[["core-rendered_for"]]
  if (is.null(id) || !identical(rendered_for, id)) {
    return(NULL)
  }
  entry <- builder_upgrade_viewer_content_entry(isolate(entry_of(id)))
  req(entry)
  entry
}

## A content action request from the rendered Configure dataset: the upgraded
## entry, or NULL when the request is malformed (`valid` adds the per-action
## checks), names another dataset or comes from a stale owner.
content_action_text <- function(value) {
  is.character(value) &&
    length(value) == 1L &&
    !is.na(value) &&
    nzchar(value)
}
content_action_entry <- function(request, valid) {
  if (
    !is.list(request) ||
      !content_action_text(request$dataset) ||
      !content_action_text(request$capability) ||
      !valid(request) ||
      !identical(request$dataset, isolate(current())) ||
      !identical(input[["core-rendered_for"]], request$dataset)
  ) {
    return(NULL)
  }
  entry <- isolate(entry_of(request$dataset))
  if (
    !builder_content_action_owner_is_current(
      request,
      entry,
      isolate(builder_project_open_generation())
    )
  ) {
    return(NULL)
  }
  builder_upgrade_viewer_content_entry(entry)
}

observeEvent(
  input[["core-acknowledge_content"]],
  {
    request <- input[["core-acknowledge_content"]]
    entry <- content_action_entry(
      request,
      function(request) content_action_text(request$token)
    )
    if (is.null(entry)) {
      return()
    }
    state <- try(builder_dataset_state(entry), silent = TRUE)
    if (inherits(state, "try-error")) {
      return()
    }
    record <- state$manifest[[request$capability]] %||% list()
    action <- record$required_action %||% list()
    if (
      !identical(record$status %||% "", "attention") ||
        !identical(action$type %||% "", "acknowledge") ||
        !identical(action$token %||% "", request$token)
    ) {
      return()
    }
    entry$settings$acknowledgements <- unique(c(
      entry$settings$acknowledgements %||% character(),
      request$token
    ))
    if (isTRUE(replace_entry(entry))) {
      configure_workbench_surface(NULL)
    }
  },
  ignoreInit = TRUE
)

observeEvent(
  input[["core-content_disposition"]],
  {
    request <- input[["core-content_disposition"]]
    allowed_capabilities <- c(
      .builder_profile_content_ids(),
      "hla_tcr_motifs"
    )
    entry <- content_action_entry(request, function(request) {
      request$capability %in%
        allowed_capabilities &&
        content_action_text(request$disposition) &&
        request$disposition %in% c("filtered", "auto")
    })
    if (is.null(entry)) {
      return()
    }
    dispositions <- entry$settings$content_dispositions %||% list()
    if (!is.list(dispositions) || is.object(dispositions)) {
      dispositions <- list()
    }
    state <- try(builder_dataset_state(entry), silent = TRUE)
    detected <- function(capability) {
      !inherits(state, "try-error") &&
        isTRUE(state$manifest[[capability]]$evidence$detected)
    }
    filtered <- identical(request$disposition, "filtered")
    if (filtered && !detected(request$capability)) {
      return()
    }
    ## These two share one payload and one card: they go in or out together.
    shared <- c("immune_repertoire", "hla_tcr_motifs")
    capabilities <- if (request$capability %in% shared) {
      shared
    } else {
      request$capability
    }
    for (capability in capabilities) {
      if (!filtered) {
        dispositions[[capability]] <- NULL
      } else if (detected(capability)) {
        dispositions[[capability]] <- request$disposition
      }
    }
    entry$settings$content_dispositions <- dispositions
    if (isTRUE(replace_entry(entry))) {
      configure_workbench_surface(NULL)
    }
  },
  ignoreInit = TRUE
)

## The catalog of the last model asked for. A Group edit asks for the stored
## entry's catalog (the handler) and then twice for the edited entry's (the
## detail and the preview); the next edit's handler asks for that one again.
group_catalog_memo <- new.env(parent = emptyenv())
group_catalog_for_entry <- function(entry) {
  model <- group_catalog_input(entry)
  if (!identical(model, group_catalog_memo$model)) {
    catalog <- builder_group_catalog_model(model)
    group_catalog_memo$catalog <- catalog
    group_catalog_memo$model <- model
  }
  group_catalog_memo$catalog
}

group_catalog_input <- function(entry) {
  list(
    metadata_catalog = entry$dataset_profile$viewer_content$metadata %||%
      entry$profile$viewer_content$metadata %||%
      list(),
    group_choices = unname(entry$profile$group_candidates %||% character()),
    included_groups = entry$settings$included_groups %||%
      entry$settings$groups %||%
      character(),
    default_group = entry$settings$default_group %||% NULL,
    suggested_groups = entry$profile$group_preselect %||%
      entry$settings$included_groups %||%
      character(),
    metadata_policy = entry$settings$metadata_policy %||%
      entry$settings$recommendations$metadata %||%
      list(),
    levels = entry$levels %||% list()
  )
}

## The revision a client state message carries: the stored dataset's when it
## is still in the store.
entry_generation <- function(entry) {
  current_entry <- isolate(entry_of(entry$id)) %||% entry
  as.integer(current_entry$revision %||% entry$revision %||% 0L)
}

send_group_state <- function(entry, message = NULL) {
  session$sendCustomMessage(
    "builder_group_state",
    list(
      dataset = entry$id,
      generation = entry_generation(entry),
      included = unname(entry$settings$included_groups %||% character()),
      default = entry$settings$default_group %||% NULL,
      message = message
    )
  )
}

group_focus_value <- function(value) {
  if (is.list(value)) value$group %||% NULL else value
}

projection_catalog_for_entry <- function(entry) {
  catalog <- entry$dataset_profile$viewer_content$projections %||%
    entry$profile$viewer_content$projections %||%
    list()
  if (is.list(catalog) && length(catalog)) {
    return(catalog)
  }
  ids <- unname(as.character(entry$profile$reductions %||% character()))
  fallback <- lapply(ids, function(id) {
    list(
      id = id,
      name = id,
      kind = if (grepl("pca", id, ignore.case = TRUE)) "pca" else "other",
      dimensions = 2L,
      cell_count = entry$profile$n_cells %||% 0L,
      available = TRUE
    )
  })
  names(fallback) <- ids
  fallback
}

trajectory_catalog_for_entry <- function(entry) {
  entry$dataset_profile$viewer_content$trajectories %||%
    entry$profile$viewer_content$trajectories %||%
    list()
}

selectable_trajectory_selection <- function(catalog) {
  selected <- list()
  for (record in catalog %||% list()) {
    if (
      !is.list(record) ||
        !isTRUE(record$selectable) ||
        !builder_stage_has_text(record$method %||% "") ||
        !builder_stage_has_text(record$name %||% "")
    ) {
      next
    }
    selected[[record$method]] <- unique(c(
      selected[[record$method]],
      record$name
    ))
  }
  selected
}

send_projection_state <- function(entry, message = NULL) {
  session$sendCustomMessage(
    "builder_projection_state",
    list(
      dataset = entry$id,
      generation = entry_generation(entry),
      included = unname(
        entry$settings$included_projections %||% character()
      ),
      default = entry$settings$default_projection %||% NULL,
      initial = unname(
        entry$settings$initial_projections %||%
          entry$settings$default_projection %||%
          character()
      ),
      point_size = entry$settings$overview_point_size %||% 4,
      point_opacity = entry$settings$overview_point_opacity %||% 1,
      percentage_cells_to_show = entry$settings[[
        "overview_percentage_cells_to_show"
      ]] %||%
        builder_default_percentage_cells_to_show(entry$profile$n_cells),
      message = message
    )
  )
}

send_trajectory_state <- function(entry, message = NULL) {
  included <- list()
  for (method in names(entry$settings$included_trajectories %||% list())) {
    for (name in entry$settings$included_trajectories[[method]]) {
      included[[length(included) + 1L]] <- list(
        method = method,
        name = name
      )
    }
  }
  session$sendCustomMessage(
    "builder_trajectory_state",
    list(
      dataset = entry$id,
      generation = entry_generation(entry),
      included = included,
      default = entry$settings$default_trajectory %||% NULL,
      message = message
    )
  )
}

lapply(
  c("immune_repertoire", "hla_tcr_motifs"),
  function(capability) {
    observeEvent(
      input[[paste0("core-immune_source_", capability)]],
      {
        entry <- rendered_core_entry()
        value <- input[[paste0("core-immune_source_", capability)]]
        if (is.null(entry) || !builder_stage_has_text(value %||% "")) {
          return()
        }
        fact <- entry$dataset_profile$content$immune_repertoire %||%
          entry$profile$content$immune_repertoire %||%
          list()
        state <- try(
          builder_cached_dataset_state(entry, builder_dataset_state_cache),
          silent = TRUE
        )
        if (inherits(state, "try-error")) {
          return()
        }
        selectors <- builder_immune_source_choices_model(
          list(
            immune_source_fact = fact,
            content_sources = entry$settings$content_sources %||% list()
          ),
          state$manifest %||% list()
        )
        matching <- Filter(
          function(selector) identical(selector$capability, capability),
          selectors
        )
        if (length(matching) != 1L) {
          return()
        }
        updated <- builder_apply_immune_source_choice(
          entry,
          matching[[1L]],
          value
        )
        if (!identical(updated$settings, entry$settings)) {
          replace_entry(updated)
        }
      },
      ignoreInit = TRUE
    )
  }
)

observeEvent(
  input[["core-immune_repertoire_tabs"]],
  {
    entry <- rendered_core_entry()
    if (
      is.null(entry) ||
        !builder_operation_allowed("edit_dataset", notify = FALSE)
    ) {
      return()
    }
    state <- try(
      builder_cached_dataset_state(entry, builder_dataset_state_cache),
      silent = TRUE
    )
    if (inherits(state, "try-error")) {
      return()
    }
    applied <- builder_apply_immune_repertoire_tabs(
      entry,
      input[["core-immune_repertoire_tabs"]],
      builder_immune_repertoire_sample_count(state$manifest %||% list())
    )
    if (!is.null(applied$error)) {
      ## Put the last tab back: an empty choice is never stored.
      updateCheckboxGroupInput(
        session,
        "core-immune_repertoire_tabs",
        selected = viewerImmuneRepertoireTabSelection(
          entry$settings$immune_repertoire_tabs
        )
      )
      builder_notify(
        "error",
        applied$error,
        target = list(selector = ".builder-immune-tabs")
      )
      return()
    }
    if (!identical(applied$entry$settings, entry$settings)) {
      replace_entry(applied$entry)
    }
  },
  ignoreInit = TRUE,
  ## Unticking every box sends NULL; it must be refused, not ignored.
  ignoreNULL = FALSE
)

observeEvent(
  input[["core-projection_action"]],
  {
    entry <- rendered_core_entry()
    action <- input[["core-projection_action"]]
    if (
      is.null(entry) ||
        !is.list(action) ||
        !identical(action$action, "set")
    ) {
      return()
    }
    catalog <- projection_catalog_for_entry(entry)
    available <- names(catalog)[vapply(
      catalog,
      function(item) is.list(item) && isTRUE(item$available),
      logical(1)
    )]
    included <- unique(as.character(unlist(
      action$included %||% character(),
      use.names = FALSE
    )))
    included <- available[available %in% included]
    if (!length(included)) {
      send_projection_state(
        entry,
        "Keep at least one projection selected."
      )
      return()
    }
    default <- action$default
    if (!builder_stage_has_text(default %||% "") || !default %in% included) {
      default <- included[[1L]]
    }
    initial <- unique(as.character(unlist(
      action$initial %||% character(),
      use.names = FALSE
    )))
    initial <- included[included %in% initial]
    if (!length(initial)) {
      initial <- default
    }
    if (!default %in% initial) {
      initial <- c(default, initial)
    }
    entry$settings$included_projections <- included
    entry$settings$reductions <- included
    entry$settings$default_projection <- default
    entry$settings$initial_projections <- initial
    if (isTRUE(replace_entry(entry))) {
      send_projection_state(entry)
    }
  },
  ignoreInit = TRUE
)

## Overview point controls: each input, the setting it writes and its
## inclusive bounds.
lapply(
  list(
    list(
      input = "core-point_size",
      setting = "overview_point_size",
      min = 1,
      max = 20
    ),
    list(
      input = "core-point_opacity",
      setting = "overview_point_opacity",
      min = 0.1,
      max = 1
    ),
    list(
      input = "core-percentage_cells_to_show",
      setting = "overview_percentage_cells_to_show",
      min = 10,
      max = 100
    )
  ),
  function(control) {
    observeEvent(
      input[[control$input]],
      {
        entry <- rendered_core_entry()
        value <- suppressWarnings(as.numeric(input[[control$input]]))
        if (
          is.null(entry) ||
            length(value) != 1L ||
            is.na(value) ||
            !is.finite(value) ||
            value < control$min ||
            value > control$max
        ) {
          return()
        }
        entry$settings[[control$setting]] <- value
        if (isTRUE(replace_entry(entry))) {
          send_projection_state(entry)
        }
      },
      ignoreInit = TRUE
    )
  }
)

parse_trajectory_action <- function(value, selectable) {
  records <- value %||% list()
  if (!is.list(records)) {
    return(list())
  }
  selected <- list()
  for (record in records) {
    if (
      !is.list(record) ||
        !builder_stage_has_text(record$method %||% "") ||
        !builder_stage_has_text(record$name %||% "") ||
        !record$method %in% names(selectable) ||
        !record$name %in% selectable[[record$method]]
    ) {
      next
    }
    selected[[record$method]] <- unique(c(
      selected[[record$method]],
      record$name
    ))
  }
  selected
}

observeEvent(
  input[["core-trajectory_action"]],
  {
    entry <- rendered_core_entry()
    action <- input[["core-trajectory_action"]]
    if (
      is.null(entry) ||
        !is.list(action) ||
        !identical(action$action, "set")
    ) {
      return()
    }
    selectable <- selectable_trajectory_selection(
      trajectory_catalog_for_entry(entry)
    )
    included <- parse_trajectory_action(action$included, selectable)
    default <- action$default
    if (
      !is.list(default) ||
        !builder_stage_has_text(default$method %||% "") ||
        !builder_stage_has_text(default$name %||% "") ||
        !default$method %in% names(included) ||
        !default$name %in% included[[default$method]]
    ) {
      default <- .builder_state_first_trajectory(included)
    } else {
      default <- list(method = default$method, name = default$name)
    }
    entry$settings$included_trajectories <- included
    entry$settings["default_trajectory"] <- list(default)
    if (isTRUE(replace_entry(entry))) {
      send_trajectory_state(entry)
    }
  },
  ignoreInit = TRUE
)

## The current dataset when the worker can preview it.
preview_entry <- function() {
  req(isTRUE(worker_available()))
  id <- current()
  req(id)
  entry <- builder_upgrade_viewer_content_entry(entry_of(id))
  req(entry)
  req(!identical(entry$load_state %||% "loaded", "artifact_ready"))
  entry
}

## Queue one gallery preview unless `previews` already holds this contract;
## an empty selection is stored as ready without asking the worker.
queue_previews <- function(previews, entry, contract, selection, request) {
  cache <- isolate(previews())
  if (builder_preview_cache_hit(cache, entry$id, contract)) {
    return()
  }
  if (!length(selection)) {
    previews(builder_preview_cache_store(
      builder_preview_cache_begin(cache, entry$id, contract),
      entry$id,
      list()
    ))
    return()
  }
  if (isTRUE(enqueue(request))) {
    previews(builder_preview_cache_begin(cache, entry$id, contract))
  }
}

observe({
  entry <- preview_entry()
  catalog <- projection_catalog_for_entry(entry)
  ids <- names(catalog)[vapply(
    catalog,
    function(item) is.list(item) && isTRUE(item$available),
    logical(1)
  )]
  queue_previews(
    projection_previews,
    entry,
    builder_projection_preview_contract(entry, ids),
    ids,
    list(
      kind = "projection_previews",
      id = entry$id,
      dataset_revision = entry$revision,
      projections = ids,
      group = entry$settings$default_group %||% NULL,
      max_cells = BUILDER_PREVIEW_MAX,
      replaces = "viewer-projection-gallery"
    )
  )
})

observe({
  entry <- preview_entry()
  trajectories <- selectable_trajectory_selection(
    trajectory_catalog_for_entry(entry)
  )
  queue_previews(
    trajectory_previews,
    entry,
    builder_trajectory_preview_contract(entry, trajectories),
    trajectories,
    list(
      kind = "trajectory_previews",
      id = entry$id,
      dataset_revision = entry$revision,
      trajectories = trajectories,
      max_cells = BUILDER_PREVIEW_MAX,
      replaces = "viewer-trajectory-gallery"
    )
  )
})

observeEvent(
  input[["core-metadata_action"]],
  {
    entry <- rendered_core_entry()
    action <- input[["core-metadata_action"]]
    if (
      is.null(entry) ||
        !is.list(action) ||
        !identical(action$action, "set-retention")
    ) {
      return()
    }
    policy <- entry$settings$metadata_policy %||%
      entry$settings$recommendations$metadata
    req(is.list(policy))
    retained <- unique(as.character(unlist(
      action$retained %||% character(),
      use.names = FALSE
    )))
    records <- policy$columns %||% list()
    source_columns <- entry$dataset_profile$metadata$columns %||% list()
    supported <- names(records)[vapply(
      names(records),
      function(column_id) {
        record <- records[[column_id]]
        source <- source_columns[[column_id]]
        identical(column_id, "cell_barcode") ||
          (is.list(source) && isTRUE(source$supported)) ||
          isTRUE(record$forced)
      },
      logical(1)
    )]
    retained <- intersect(retained, supported)
    entry$settings$metadata_policy <- builder_metadata_policy_set_retained(
      policy,
      retained
    )
    changed <- replace_entry(entry)
    if (isTRUE(changed)) {
      group_preview_ui_revision(
        isolate(group_preview_ui_revision()) + 1L
      )
      send_group_state(entry)
    }
  },
  ignoreInit = TRUE
)

observeEvent(
  input[["core-group_action"]],
  {
    entry <- rendered_core_entry()
    action <- input[["core-group_action"]]
    if (
      is.null(entry) ||
        !is.list(action) ||
        !action$action %in% c("set", "set-groups")
    ) {
      return()
    }
    catalog <- group_catalog_for_entry(entry)
    eligible <- vapply(
      Filter(function(item) isTRUE(item$eligible), catalog$items),
      `[[`,
      character(1),
      "id"
    )
    included <- unique(as.character(unlist(
      action$included %||% character(),
      use.names = FALSE
    )))
    included <- eligible[eligible %in% included]
    if (!length(included)) {
      send_group_state(
        entry,
        "Keep at least one Viewer Group selected."
      )
      return()
    }
    default <- action$default
    if (!builder_stage_has_text(default %||% "") || !default %in% included) {
      default <- included[[1L]]
    }
    current_included <- entry$settings$included_groups %||% character()
    removed <- setdiff(current_included, included)
    next_overrides <- builder_settings_color_overrides(entry$settings)
    for (group in removed) {
      next_overrides[[group]] <- NULL
    }
    entry$settings$included_groups <- included
    entry$settings$groups <- included
    entry$settings$default_group <- default
    entry$settings$group_color_overrides <- next_overrides
    policy <- entry$settings$metadata_policy %||%
      entry$settings$recommendations$metadata
    if (is.list(policy)) {
      entry$settings$metadata_policy <- builder_metadata_policy_set_groups(
        policy,
        included
      )
    }
    changed <- replace_entry(entry)
    if (isTRUE(changed)) {
      group_preview_ui_revision(
        isolate(group_preview_ui_revision()) + 1L
      )
      send_group_state(entry)
    }
  },
  ignoreInit = TRUE
)

observeEvent(
  input[["core-cell_cycle"]],
  {
    entry <- rendered_core_entry()
    if (is.null(entry)) {
      return()
    }
    metadata <- entry$dataset_profile$viewer_content$metadata %||%
      entry$profile$viewer_content$metadata %||%
      list()
    available <- builder_cell_cycle_candidate_ids(metadata)
    selected <- unname(as.character(
      input[["core-cell_cycle"]] %||% character()
    ))
    selected <- available[available %in% selected]
    if (
      identical(selected, entry$settings$cell_cycle_columns %||% character())
    ) {
      return()
    }
    entry$settings$cell_cycle_columns <- selected
    replace_entry(entry)
  },
  ignoreInit = TRUE,
  ignoreNULL = FALSE
)

group_color_ui_revision <- reactiveVal(0L)
group_preview_ui_revision <- reactiveVal(0L)

## What the browser shows of the Group detail and the metadata preview, which
## every Group edit renders again. An edit that leaves one as it was keeps its
## content instead of sending it and rebuilding it in the browser (for the
## detail, with the colour editor inside it). Each render takes the record
## first, so a render that stops (req) or fails leaves none.
group_ui_shown <- new.env(parent = emptyenv())
group_ui_take <- function(name) {
  shown <- group_ui_shown[[name]]
  group_ui_shown[[name]] <- NULL
  shown
}
## Stops the render and keeps the output when it would show `value` again.
group_ui_keep_unchanged <- function(name, shown, value) {
  if (is.list(shown) && identical(shown$value, value)) {
    group_ui_shown[[name]] <- shown
    req(FALSE, cancelOutput = TRUE)
  }
  invisible(FALSE)
}
group_ui_render <- function(name, value, ui) {
  group_ui_shown[[name]] <- list(value = value)
  ui
}

output[["core-group_detail"]] <- renderUI({
  group_preview_ui_revision()
  shown <- group_ui_take("detail")
  entry <- rendered_core_entry()
  if (is.null(entry)) {
    return(NULL)
  }
  catalog <- group_catalog_for_entry(entry)
  focus <- group_focus_value(input[["core-group_focus"]]) %||%
    entry$settings$default_group %||%
    catalog$focus
  model <- builder_group_detail_model(catalog, focus)
  ## builder_group_detail_ui() draws `model$item` only.
  group_ui_keep_unchanged("detail", shown, model$item)
  group_ui_render("detail", model$item, builder_group_detail_ui("core", model))
})

output[["core-metadata_preview"]] <- renderUI({
  group_preview_ui_revision()
  shown <- group_ui_take("preview")
  id <- current()
  req(!is.null(id), identical(input[["core-rendered_for"]], id))
  entry <- builder_upgrade_viewer_content_entry(isolate(entry_of(id)))
  req(entry)
  catalog <- group_catalog_for_entry(entry)
  preview <- catalog$metadata_preview
  group_ui_keep_unchanged("preview", shown, preview)
  group_ui_render("preview", preview, builder_metadata_preview_ui(preview))
})

output[["core-group_colors"]] <- renderUI({
  group_color_ui_revision()
  entry <- rendered_core_entry()
  if (is.null(entry)) {
    return(NULL)
  }
  catalog <- group_catalog_for_entry(entry)
  group <- group_focus_value(input[["core-group_focus"]]) %||%
    entry$settings$default_group %||%
    catalog$focus %||%
    ""
  if (!group %in% (entry$settings$included_groups %||% character())) {
    return(NULL)
  }
  levels <- entry$levels[[group]] %||% character()
  distribution <- builder_group_detail_model(
    catalog,
    group
  )$item$distribution %||%
    list()
  full <- builder_group_full_distribution(entry$profile, group)
  model <- builder_group_colors_model(
    group,
    levels,
    entry$settings$palette %||% "cerebro",
    builder_settings_color_overrides(entry$settings),
    if (length(full) > length(distribution)) full else distribution,
    dataset_colors = entry$dataset_colors %||% list()
  )
  builder_group_colors_ui("core", model)
})

output[["core-projection_gallery"]] <- renderUI({
  entry <- rendered_core_entry()
  if (is.null(entry)) {
    return(NULL)
  }
  frames <- builder_preview_cache_frames(projection_previews(), entry$id)
  group <- entry$settings$default_group %||% ""
  levels <- entry$levels[[group]] %||% character()
  colors <- if (length(levels)) {
    builder_level_colors(
      levels,
      entry$settings$palette %||% "cerebro",
      builder_settings_color_overrides(entry$settings)[[group]] %||%
        character(),
      entry$dataset_colors[[group]]
    )
  } else {
    character()
  }
  model <- builder_projection_catalog_model(list(
    projection_catalog = projection_catalog_for_entry(entry),
    included_projections = entry$settings$included_projections,
    default_projection = entry$settings$default_projection,
    initial_projections = entry$settings$initial_projections,
    overview_point_size = entry$settings$overview_point_size,
    overview_point_opacity = entry$settings$overview_point_opacity,
    overview_percentage_cells_to_show = entry$settings[[
      "overview_percentage_cells_to_show"
    ]],
    projection_previews = frames,
    preview_colors = colors,
    preview_group = group
  ))
  builder_projection_catalog_ui("core", model)
})

output[["core-viewer_display"]] <- renderUI({
  id <- current()
  req(id, identical(input[["core-rendered_for"]], id))
  entry <- isolate(entry_of(id))
  req(entry)
  builder_viewer_display_ui("core", entry, builder_project_open_generation())
})

observeEvent(
  input[["core-viewer_display_action"]],
  {
    action <- input[["core-viewer_display_action"]]
    if (
      !is.list(action) ||
        !identical(action$id, current()) ||
        !is.numeric(action$epoch) ||
        length(action$epoch) != 1L ||
        !is.finite(action$epoch) ||
        !identical(
          as.double(action$epoch),
          as.double(builder_project_open_generation())
        ) ||
        !builder_operation_allowed("edit_dataset", notify = FALSE)
    ) {
      return()
    }
    display <- tryCatch(
      builderViewerDisplayDefaults(action$values),
      error = identity
    )
    if (inherits(display, "condition")) {
      builder_notify(
        "error",
        conditionMessage(display),
        target = list(selector = ".builder-viewer-display")
      )
      return()
    }
    entry <- isolate(entry_of(action$id))
    req(entry)
    entry$settings$viewer_display <- display
    replace_entry(entry)
  },
  ignoreInit = TRUE,
  # A field blur and Save/Review click can arrive in the same Shiny flush.
  # Commit the author's edit before those actions lock or freeze the settings.
  priority = 1000
)

output[["core-trajectory_gallery"]] <- renderUI({
  entry <- rendered_core_entry()
  if (is.null(entry)) {
    return(NULL)
  }
  frames <- builder_preview_cache_frames(trajectory_previews(), entry$id)
  model <- builder_trajectory_catalog_model(list(
    trajectory_catalog = trajectory_catalog_for_entry(entry),
    included_trajectories = entry$settings$included_trajectories,
    default_trajectory = entry$settings$default_trajectory,
    trajectory_previews = frames
  ))
  builder_trajectory_catalog_ui("core", model)
})

observeEvent(
  input[["core-group_color"]],
  {
    entry <- rendered_core_entry()
    change <- input[["core-group_color"]]
    if (
      is.null(entry) ||
        !is.list(change) ||
        !builder_stage_has_text(change$group %||% "") ||
        !builder_stage_has_text(change$level %||% "")
    ) {
      return()
    }
    group <- as.character(change$group)
    level <- as.character(change$level)
    if (
      !group %in% (entry$settings$included_groups %||% character()) ||
        !level %in% (entry$levels[[group]] %||% character())
    ) {
      return()
    }
    current_overrides <- builder_settings_color_overrides(entry$settings)
    next_overrides <- builder_update_color_override(
      current_overrides,
      group,
      level,
      change$color
    )
    if (identical(next_overrides, current_overrides)) {
      return()
    }
    entry$settings$group_color_overrides <- next_overrides
    entry$settings$colors <- NULL
    replace_entry(entry)
  },
  ignoreInit = TRUE
)

observeEvent(
  input[["core-palette"]],
  {
    entry <- rendered_core_entry()
    palette <- input[["core-palette"]]
    known <- vapply(builder_palettes(), function(p) p$id, character(1))
    ## "From the data set" is on offer only for a data set that brought colours.
    if (!is.null(entry) && !length(entry$dataset_colors %||% list())) {
      known <- setdiff(known, "dataset")
    }
    if (
      is.null(entry) ||
        !is.character(palette) ||
        length(palette) != 1L ||
        !palette %in% known ||
        identical(entry$settings$palette %||% "cerebro", palette)
    ) {
      return()
    }
    entry$settings$palette <- palette
    if (isTRUE(replace_entry(entry))) {
      group_color_ui_revision(isolate(group_color_ui_revision()) + 1L)
    }
  },
  ignoreInit = TRUE
)

observeEvent(
  input[["core-reset_colors"]],
  {
    entry <- rendered_core_entry()
    if (is.null(entry)) {
      return()
    }
    group <- group_focus_value(input[["core-group_focus"]]) %||%
      entry$settings$default_group %||%
      ""
    if (!group %in% (entry$settings$included_groups %||% character())) {
      return()
    }
    current_overrides <- builder_settings_color_overrides(entry$settings)
    next_overrides <- builder_reset_color_overrides(current_overrides, group)
    if (identical(next_overrides, current_overrides)) {
      return()
    }
    entry$settings$group_color_overrides <- next_overrides
    entry$settings$colors <- NULL
    if (isTRUE(replace_entry(entry))) {
      group_color_ui_revision(isolate(group_color_ui_revision()) + 1L)
    }
  },
  ignoreInit = TRUE
)

## Assay-dependent controls above use the namespaced Core inputs.
analysis_checkbox_steps <- Filter(
  function(step) !identical(step$id, "marker_genes"),
  builder_analysis_steps()
)
invisible(lapply(analysis_checkbox_steps, function(step) {
  observeEvent(
    input[[paste0("enhance-analysis_", step$id)]],
    {
      id <- current()
      if (
        is.null(id) ||
          !identical(input[["enhance-rendered_for"]], id)
      ) {
        return()
      }
      entry <- isolate(entry_of(id))
      req(entry)
      selected <- entry$settings$analyses %||% character()
      requested <- isTRUE(input[[paste0("enhance-analysis_", step$id)]])
      analysis_profile <- builder_enhance_analysis_profile(
        entry$profile,
        entry$settings$organism,
        entry$settings$assay
      )
      blocked <- builder_step_blocked(step, analysis_profile, selected)
      if (requested && !is.null(blocked)) {
        return()
      }
      if (requested) {
        selected <- unique(c(selected, step$id))
      } else {
        selected <- setdiff(selected, step$id)
      }
      entry$settings$analyses <- builder_normalize_analyses(
        selected,
        builder_profile_has(entry$profile, "marker_genes")
      )
      replace_entry(entry)
    },
    ignoreInit = TRUE
  )
}))
