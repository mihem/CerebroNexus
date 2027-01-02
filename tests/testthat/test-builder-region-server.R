## Slow Builder integration tests (app sourcing, worker processes): CI only.
skip_on_cran()

for (file in c(
  "spatial_coordinate_contract.R",
  "spatial_coordinate_transform.R"
)) {
  sys.source(
    builder_test_inst_path("viewer", "core", file),
    envir = environment()
  )
}
for (file in c(
  "spatial.R",
  "preview.R",
  "state/core.R",
  "extras.R",
  "worker.R",
  "plan/defaults.R",
  "notify.R",
  "spatial_alignment_server.R"
)) {
  sys.source(builder_test_inst_path("builder", file), envir = environment())
}

region_server_entry <- function(region_subset = list()) {
  list(
    id = "dataset-a",
    snapshot = list(
      path = "/private/dataset-a",
      owner_token = "owner-a",
      object_md5 = strrep("A", 32L)
    ),
    profile = list(
      images = "slice1",
      spatial_scenes = list(list(id = "slice1", label = "slice1")),
      extras = list()
    ),
    levels = list(group = c("A", "B")),
    settings = list(
      name = "Dataset A",
      images = list(),
      spatial_point_appearance = list(),
      spatial_roi_settings = list(),
      spatial_region_subset = region_subset,
      default_group = "group",
      default_projection = "umap",
      palette = "cerebro"
    )
  )
}

region_server_preview <- function() {
  list(
    available = TRUE,
    bounds = list(xmin = 0, xmax = 10, ymin = 0, ymax = 10),
    section = list(id = "slice1", kind = "spatial", unit = "pixels"),
    projection_name = "umap",
    roi = list(field = NULL, values = character(), selected = ""),
    capped = FALSE,
    spatial = data.frame(
      cell_barcode = c("cell-a", "cell-b"),
      x = c(2, 8),
      y = c(3, 7),
      group = c("A", "B"),
      roi = c("", ""),
      stringsAsFactors = FALSE
    )
  )
}

region_server_event <- function(contract, action, polygons = list()) {
  list(
    action = action,
    polygons = polygons,
    viewKey = contract$viewKey,
    nonce = 1
  )
}

test_that("drawn regions go to the worker with the polygons of the section", {
  entry <- region_server_entry()
  current_entry <- shiny::reactiveVal(entry)
  alignment_preview <- shiny::reactiveVal(NULL)
  requests <- list()
  notices <- character()

  shiny::testServer(
    function(input, output, session) {
      alignment <- builder_spatial_alignment_server(
        input = input,
        output = output,
        session = session,
        current = shiny::reactiveVal(entry$id),
        entry_of = function(id) current_entry(),
        entries = shiny::reactive(list(current_entry())),
        worker = shiny::reactiveVal(list()),
        enqueue = function(request) {
          if (identical(request$kind, "region_resolve")) {
            requests[[length(requests) + 1L]] <<- request
          }
          TRUE
        },
        commit_images = function(updated, images) invisible(updated),
        alignment_preview = alignment_preview,
        spatial_coords = shiny::reactiveVal(NULL)
      )
    },
    {
      session$flushReact()
      alignment_preview(region_server_preview())
      session$flushReact()
      contract <- alignment$canvas_contract()
      expect_identical(contract$section, "slice1")

      square <- list(list(x = c(0, 5, 5, 0), y = c(0, 0, 5, 5)))
      ## A shape drawn on another view is not applied.
      stale <- region_server_event(contract, "apply", square)
      stale$viewKey <- "another-view"
      session$setInputs(builder_region_event = stale)
      session$flushReact()
      expect_length(requests, 0L)

      ## A shape that is not a polygon is refused.
      session$setInputs(
        builder_region_event = region_server_event(
          contract,
          "apply",
          list(list(x = c(0, 1), y = c(0, 1)))
        )
      )
      session$flushReact()
      expect_length(requests, 0L)

      ## A message without exactly one known action is ignored; it must not
      ## end the session.
      for (action in list(NULL, list(), list("apply", "clear"), 1, "draw")) {
        session$setInputs(
          builder_region_event = region_server_event(contract, action, square)
        )
        session$flushReact()
        expect_false(session$isClosed())
      }
      expect_length(requests, 0L)

      session$setInputs(
        builder_region_event = region_server_event(contract, "apply", square)
      )
      session$flushReact()
      expect_length(requests, 1L)
      request <- requests[[1L]]
      expect_identical(request$kind, "region_resolve")
      expect_identical(request$id, "dataset-a")
      expect_identical(request$source_md5, strrep("a", 32L))
      expect_identical(request$levels, entry$levels)
      expect_identical(request$change$action, "apply")
      expect_identical(request$change$section, "slice1")
      expect_identical(
        request$change$polygons[[1L]],
        list(x = c(0, 5, 5, 0), y = c(0, 0, 5, 5))
      )

      ## Nothing is stored yet, but the shape above is still being cut, so
      ## clearing it has to reach the worker as well.
      session$setInputs(
        builder_region_event = region_server_event(contract, "clear")
      )
      session$flushReact()
      expect_length(requests, 2L)
      expect_identical(requests[[2L]]$change$action, "clear")
    }
  )
})

test_that("each region action applies to the regions stored by then", {
  shape <- function(at) list(list(x = at + c(0, 5, 5), y = c(0, 0, 5)))
  apply_to <- function(section, at) {
    list(action = "apply", section = section, polygons = shape(at))
  }
  ## A second section drawn while the first is still being cut keeps both.
  sections <- builder_region_sections_update(NULL, apply_to("slice1", 0))
  sections <- builder_region_sections_update(sections, apply_to("slice2", 1))
  expect_identical(names(sections), c("slice1", "slice2"))
  expect_identical(sections$slice1$polygons, shape(0))
  ## New shapes replace those of their section only.
  sections <- builder_region_sections_update(sections, apply_to("slice1", 2))
  expect_identical(sections$slice1$polygons, shape(2))
  expect_identical(sections$slice2$polygons, shape(1))
  sections <- builder_region_sections_update(
    sections,
    list(action = "clear", section = "slice1")
  )
  expect_identical(names(sections), "slice2")
  expect_length(
    builder_region_sections_update(sections, list(action = "clear_all")),
    0L
  )
})

test_that("a cut is not thrown away because a setting changed meanwhile", {
  snapshot <- region_server_entry()$snapshot
  identity <- .builder_worker_identity(snapshot)
  accepted <- function(payload) {
    protocol <- builder_protocol_dataset(
      builder_request_protocol(epoch = "e"),
      "dataset-a",
      1L,
      identity
    )
    protocol <- builder_enqueue(
      protocol,
      builder_command(
        kind = "region_resolve",
        dataset = "dataset-a",
        payload = payload,
        revision = 1L,
        snapshot_identity = identity
      )
    )
    ## "Finish Checking" waits for it, queued or running, for this dataset only.
    waiting <- function(protocol, dataset = "dataset-a") {
      builder_protocol_waiting(protocol, "region_resolve", dataset)
    }
    expect_true(waiting(protocol))
    expect_false(waiting(protocol, "dataset-b"))
    dispatched <- builder_protocol_dispatch(protocol)
    expect_true(waiting(dispatched$protocol))
    protocol <- builder_protocol_dataset(
      dispatched$protocol,
      "dataset-a",
      2L,
      identity
    )
    completed <- builder_protocol_complete(
      protocol,
      builder_worker_response(dispatched$request, value = list(kept = 1L))
    )
    expect_false(waiting(completed$protocol))
    completed$accepted
  }
  expect_false(accepted(list(kind = "region_resolve")))
  expect_true(accepted(list(
    kind = "region_resolve",
    revision_independent = TRUE
  )))
})

test_that("clearing asks the worker to resolve the sections that remain", {
  stored <- list(
    sections = list(
      slice1 = list(polygons = list(list(x = c(0, 5, 5), y = c(0, 0, 5)))),
      slice2 = list(polygons = list(list(x = c(1, 6, 6), y = c(1, 1, 6))))
    ),
    resolved = list(
      source_md5 = strrep("a", 32L),
      cells = list(schema_version = 2L, count = 2, md5 = strrep("a", 32L)),
      kept = 2L,
      total = 4L,
      group_levels = list(),
      sections = list()
    )
  )
  entry <- region_server_entry(stored)
  alignment_preview <- shiny::reactiveVal(NULL)
  requests <- list()

  shiny::testServer(
    function(input, output, session) {
      alignment <- builder_spatial_alignment_server(
        input = input,
        output = output,
        session = session,
        current = shiny::reactiveVal(entry$id),
        entry_of = function(id) entry,
        entries = shiny::reactive(list(entry)),
        worker = shiny::reactiveVal(list()),
        enqueue = function(request) {
          if (identical(request$kind, "region_resolve")) {
            requests[[length(requests) + 1L]] <<- request
          }
          TRUE
        },
        commit_images = function(updated, images) invisible(updated),
        alignment_preview = alignment_preview,
        spatial_coords = shiny::reactiveVal(NULL)
      )
    },
    {
      session$flushReact()
      alignment_preview(region_server_preview())
      session$flushReact()
      contract <- alignment$canvas_contract()

      session$setInputs(
        builder_region_event = region_server_event(contract, "clear")
      )
      session$flushReact()
      expect_length(requests, 1L)
      expect_identical(
        requests[[1L]]$change[c("action", "section")],
        list(action = "clear", section = "slice1")
      )
      expect_true(requests[[1L]]$revision_independent)

      session$setInputs(
        builder_region_event = region_server_event(contract, "clear_all")
      )
      session$flushReact()
      expect_length(requests, 2L)
      expect_identical(requests[[2L]]$change$action, "clear_all")

      ## In a non-raw ROI view, apply is ignored (coordinates are not raw full
      ## section), while clear and clear_all still work.
      session$setInputs(builder_spatial_roi_view = "__separate__")
      session$flushReact()
      alignment_preview(NULL)
      session$flushReact()
      alignment_preview(region_server_preview())
      session$flushReact()
      roi_contract <- alignment$canvas_contract()
      expect_true(is.list(roi_contract))
      session$setInputs(
        builder_region_event = region_server_event(
          roi_contract,
          "apply",
          list(list(x = c(0, 5, 5), y = c(0, 0, 5)))
        )
      )
      session$flushReact()
      expect_length(requests, 2L)

      session$setInputs(
        builder_region_event = region_server_event(roi_contract, "clear")
      )
      session$flushReact()
      expect_length(requests, 3L)
      expect_identical(requests[[3L]]$change$action, "clear")

      ## The section on screen shows the cells of another one's region: "Clear"
      ## removes that region.
      entry$settings$spatial_region_subset$resolved$locked <<- list(
        slice1 = "slice2"
      )
      session$setInputs(
        builder_region_event = region_server_event(roi_contract, "clear")
      )
      session$flushReact()
      expect_length(requests, 4L)
      expect_identical(requests[[4L]]$change$section, c("slice1", "slice2"))
      expect_identical(
        builder_region_sections_update(
          list(slice2 = list(), slice3 = list()),
          requests[[4L]]$change
        ),
        list(slice3 = list())
      )
    }
  )
})

test_that("the canvas scene carries the stored regions and what they keep", {
  stored <- list(
    sections = list(
      slice1 = list(polygons = list(list(x = c(0, 5, 5), y = c(0, 0, 5))))
    ),
    resolved = list(
      source_md5 = strrep("a", 32L),
      cells = list(schema_version = 2L, count = 2, md5 = strrep("a", 32L)),
      kept = 2L,
      total = 4L,
      group_levels = list(),
      sections = list(slice1 = list(kept = 2L, total = 4L)),
      locked = list(slice2 = "slice1")
    )
  )
  scene <- builder_spatial_canvas_scene(
    preview = region_server_preview(),
    colors = c(A = "#111111", B = "#222222"),
    identity = "view",
    generation = 1L,
    section = "slice1",
    region_subset = stored
  )
  expect_identical(
    unclass(scene$regions[[1L]]$x),
    c(0, 5, 5)
  )
  expect_identical(scene$regionSummary$kept, 2L)
  expect_identical(scene$regionSummary$sectionTotal, 4L)

  other <- builder_spatial_canvas_scene(
    preview = region_server_preview(),
    colors = c(A = "#111111", B = "#222222"),
    identity = "view",
    generation = 1L,
    section = "slice2",
    region_subset = stored
  )
  expect_length(other$regions, 0L)
  expect_null(other$regionSummary$sectionKept)
  ## Every section's menu offers the stored region, also without a preview. One
  ## section must arrive as an array, not as a bare string.
  sent <- function(scene, field = "regionSections") {
    as.character(jsonlite::toJSON(scene[[field]], auto_unbox = TRUE))
  }
  expect_identical(sent(other), '["slice1"]')
  ## The same for the sections whose region already cuts these cells.
  expect_identical(sent(other, "regionLockedBy"), '["slice1"]')
  expect_identical(sent(scene, "regionLockedBy"), "[]")
  failed <- builder_spatial_canvas_scene(
    preview = list(available = FALSE),
    colors = character(),
    identity = "view",
    generation = 1L,
    section = "slice2",
    region_subset = stored
  )
  expect_identical(sent(failed), '["slice1"]')

  plain <- builder_spatial_canvas_scene(
    preview = region_server_preview(),
    colors = c(A = "#111111", B = "#222222"),
    identity = "view",
    generation = 1L,
    section = "slice1"
  )
  expect_length(plain$regions, 0L)
  expect_null(plain$regionSummary)
  expect_identical(sent(plain), "[]")
})

test_that("the region panel is part of the spatial alignment card", {
  local({
    builder_stage_contract_source_runtime(environment())
    html <- builder_stage_html(builder_region_panel_ui())
    for (action in c("draw", "undo", "apply", "clear", "clear_all")) {
      expect_match(
        html,
        paste0('data-region-action="', action, '"'),
        fixed = TRUE
      )
    }
    expect_match(html, 'id="builder-region-panel"', fixed = TRUE)
    expect_match(html, 'id="builder-region-status"', fixed = TRUE)

    card <- builder_stage_html(builder_spatial_alignment_ui(
      "enhance",
      list(
        sections = "slice1",
        choices = c(slice1 = "slice1"),
        scenes = list(list(id = "slice1", label = "slice1"))
      )
    ))
    expect_match(card, "has_region_frame", fixed = TRUE)
    expect_match(card, 'id="builder-region-panel"', fixed = TRUE)
  })
})

test_that("choosing a section is not sent back, and a region opens all ROIs", {
  entry <- region_server_entry()
  scene <- function(id) {
    list(
      id = id,
      label = id,
      annotations = list(
        sample = list(values = "S1"),
        roi = list(values = c("A", "B"))
      )
    )
  }
  entry$profile$images <- c("slice1", "slice2")
  entry$profile$spatial_scenes <- list(scene("slice1"), scene("slice2"))
  messages <- list()
  shiny::testServer(
    function(input, output, session) {
      session$sendInputMessage <- function(input_id, message) {
        messages[[input_id]] <<- c(messages[[input_id]], list(message))
        invisible()
      }
      alignment <- builder_spatial_alignment_server(
        input = input,
        output = output,
        session = session,
        current = shiny::reactiveVal(entry$id),
        entry_of = function(id) entry,
        entries = shiny::reactive(list(entry)),
        worker = shiny::reactiveVal(list()),
        enqueue = function(request) TRUE,
        commit_images = function(updated, images) invisible(updated),
        alignment_preview = shiny::reactiveVal(NULL),
        spatial_coords = shiny::reactiveVal(NULL)
      )
    },
    {
      session$flushReact()
      choose <- function(section, region) {
        messages <<- list()
        session$setInputs(
          builder_region_open = region,
          `enhance-active_section` = section
        )
        session$flushReact()
        expect_identical(alignment$active_section(), section)
        ## Two quick choices would otherwise undo each other without end.
        expect_null(messages[["enhance-active_section"]])
        expect_null(messages[["enhance-active_sample"]])
        tail(messages[["enhance-active_roi"]], 1L)[[1L]]$value
      }
      expect_identical(choose("slice2", ""), "__separate__")
      expect_identical(choose("slice1", "slice1"), "")
      ## Only for the section just chosen, and nothing else counts as one.
      expect_identical(choose("slice2", "slice1"), "__separate__")
      for (bad in list(NULL, NA, -1, 1e300, c("slice1", "slice1"), list(1))) {
        expect_identical(choose("slice1", bad), "__separate__")
        expect_identical(choose("slice2", bad), "__separate__")
      }
      ## The menu repeats each update as an input; only the page tells which
      ## values the user has chosen.
      session$setInputs(`enhance-active_roi` = "")
      expect_identical(alignment$roi_view(), "__separate__")
      for (view in c("", "B", "__separate__")) {
        messages <<- list()
        session$setInputs(builder_spatial_roi_view = view)
        expect_identical(alignment$roi_view(), view)
        expect_identical(alignment$roi_view_of(entry$id), view)
        expect_identical(messages[["enhance-active_roi"]][[1L]]$value, view)
      }
      expect_null(alignment$roi_view_of("another data set"))
      for (bad in list(NULL, NA, -1, 1e300, "R9", c("", "B"), list(list(1)))) {
        session$setInputs(builder_spatial_roi_view = bad)
        expect_identical(alignment$roi_view(), "__separate__")
      }
    }
  )
})
