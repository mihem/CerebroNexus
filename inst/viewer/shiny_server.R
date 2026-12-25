##----------------------------------------------------------------------------##
## Server function for Cerebro.
##----------------------------------------------------------------------------##

## A path below the viewer's root directory. Server modules use it too: they
## run inside server(), within this file's scope.
cerebro_root_path <- function(...) {
  file.path(Cerebro.options[["cerebro_root"]], ...)
}

## plotting_functions.R holds only pure plot-builder functions (no reactive /
## input / output / session references), so source it ONCE at process startup
## instead of re-evaluating every definition on every new browser session. It
## lands in this file's environment (which encloses server()), so the server
## reactives still reach the functions by lexical scope. color_setup.R and
## utility_functions.R stay inside server(): the former defines a top-level
## reactive (reactive_colors); the latter's helpers close over session-scope
## reactives (data_set(), preferences, ...).
## viewerSource() evaluates a file with the installed byte code of its helpers.
source(cerebro_root_path("viewer/source_cache.R"), local = TRUE)
viewerSource(cerebro_root_path("viewer/plotting_functions.R"), environment())
viewerSource(cerebro_root_path("viewer/color_config.R"), environment())
viewerSource(cerebro_root_path("viewer/core/runtime_shared.R"), environment())
viewerSource(cerebro_root_path("viewer/core/viewer_pack.R"), environment())
viewerSource(cerebro_root_path("viewer/core/crb_contract.R"), environment())
## Without CerebroNexus installed, deserialized Cerebro R6 methods fall back to
## .GlobalEnv for their enclosing namespace; expose the shared sidecar readers
## there when shiny_server.R is sourced into a local app environment. Only on a
## host without the package: where it is installed, reading a CRB loads its
## namespace, which has the readers, and the user's .GlobalEnv stays untouched.
if (
  !identical(environment(), globalenv()) &&
    !isNamespaceLoaded("CerebroNexus") &&
    !nzchar(system.file(package = "CerebroNexus"))
) {
  assign(".readSidecarFile", .readSidecarFile, envir = globalenv())
  assign(".readRepertoireSidecar", .readRepertoireSidecar, envir = globalenv())
}
## launchCerebro() has loaded this file already, before the App started, and
## the URL prefixes it gave out then are in its state: not a second time.
if (!exists("viewerFirstViewPublishKept", mode = "function")) {
  viewerSource(
    cerebro_root_path("viewer/core/shared_resources.R"),
    environment()
  )
}
## Where a page finds the first view of its Projection before its session
## exists.
viewerFirstViewPublishKept(Cerebro.options)

## Generated Extra material tables are immutable. Share their lazy cache across
## sessions instead of reading the same sheet again for every browser tab.
.extra_material_process_cache <- new.env(parent = emptyenv())

## The gene ID tables of the Gene ID conversion page (inst/extdata), read once
## per process: decompressing one takes 0.1 s, and the page read it again at
## every render.
.gene_id_tables <- new.env(parent = emptyenv())
## What the sessions of this R process share (viewerProcessMemo() in
## utility_functions.R): sorted gene lists and their JSON, section ROI scopes,
## and the trajectory and clonal points of a file. Each slot holds a few
## entries; all are dropped when the last session ends, so a Viewer nobody is
## using keeps none of them.
.viewer_process_memo_store <- new.env(parent = emptyenv())
.viewer_open_sessions <- new.env(parent = emptyenv())
.viewer_open_sessions$n <- 0L
viewerGeneIdTable <- function(organism) {
  file <- c(
    mouse = "mm10_gene_ID_name.tsv.xz",
    human = "hg38_gene_ID_name.tsv.xz"
  )[
    organism
  ]
  if (length(file) != 1L || is.na(file)) {
    return(NULL)
  }
  if (is.null(.gene_id_tables[[organism]])) {
    .gene_id_tables[[organism]] <- utils::read.table(
      file.path(Cerebro.options$cerebro_root, "extdata", file),
      sep = "\t",
      header = TRUE,
      stringsAsFactors = FALSE
    )
  }
  .gene_id_tables[[organism]]
}

## Process-owned query/cache functions do not capture a browser session.
viewerSource(cerebro_root_path("viewer/msigdb.R"), environment())
viewerSource(cerebro_root_path("viewer/crb_cache.R"), environment())
## launchCerebro() reads the configured CRBs itself once this file is loaded
## (viewerLaunchPrototypes() below takes them), and has raised the heap for
## them already.
.viewer_launch_reads_datasets <- isTRUE(
  Cerebro.options[[".launch_reads_datasets"]]
)
if (!.viewer_launch_reads_datasets) {
  .reserveCrbHeap(Cerebro.options[["crb_file_to_load"]])
}
.viewer_pack_process_cache <- new.env(parent = emptyenv())
## Canonical cell-name files by cell-order fingerprint, shared by all sessions
## of the process (see viewerCellNamesResource() in server()). A background
## process decodes a Pack's cell names and writes the file, started when the
## Pack is opened: decoding a million names took 0.7-2 s of the R thread right
## after the first view of a page.
##
## The file is also kept in the user's cache directory, by cell order: the
## background process needs 3.8 s for 1.3 million cells, during which a view
## waits for its names, and the next process of the same data set copies the
## kept file instead (viewerCellNamesKept()). A kept file that was not used
## for 60 days is removed.
.viewer_cell_names_files <- new.env(parent = emptyenv())
viewerCellNamesCache <- function() {
  file.path(tools::R_user_dir("CerebroNexus", "cache"), "cell-names")
}
## Copies the kept file of a cell order to `target` and returns what the
## background process would (the cell count and the decompressed size), or
## NULL: nothing kept, or not for these cells.
viewerCellNamesKept <- function(fingerprint, n, target) {
  kept <- file.path(viewerCellNamesCache(), basename(target))
  description <- sub("[.]bin[.]gz$", ".rds", kept)
  if (!file.exists(kept) || !file.exists(description)) {
    return(NULL)
  }
  meta <- tryCatch(readRDS(description), error = function(error) NULL)
  valid <- is.list(meta) &&
    identical(meta$fingerprint, fingerprint) &&
    is.numeric(meta$cells) &&
    length(meta$cells) == 1L &&
    isTRUE(meta$cells == n) &&
    is.numeric(meta$bytes) &&
    length(meta$bytes) == 1L &&
    !is.na(meta$bytes) &&
    isTRUE(as.numeric(file.size(kept)) == as.numeric(meta$size))
  if (!valid) {
    return(NULL)
  }
  if (!file.exists(target) && !isTRUE(file.copy(kept, target))) {
    return(NULL)
  }
  ## Renewed by use.
  try(Sys.setFileTime(c(kept, description), Sys.time()), silent = TRUE)
  list(cells = meta$cells, bytes = meta$bytes)
}
## Immune repertoire results that depend only on a data set's files (control
## choices scanned from the whole repertoire), shared by every session of the
## process that opens the same files (see ir_process_memo()).
.ir_process_cache <- new.env(parent = emptyenv())
## The jobs encoding a repertoire in another R process (ir_encoded_background()),
## one per data set for every session of the process.
.ir_encode_jobs <- new.env(parent = emptyenv())
## Evaluated in a mirai daemon with `cells` (or NULL and the Pack's
## `asset_file`), the cell count `n`, the target `file` and, to keep the file
## for later processes, the directory `keep` and the `fingerprint` of the cell
## order.
.viewer_cell_names_job <- quote({
  if (is.null(cells)) {
    cells <- qs2::qs_read(asset_file)
  }
  if (
    !is.character(cells) ||
      length(cells) != n ||
      anyNA(cells) ||
      any(!nzchar(cells))
  ) {
    NULL
  } else {
    cells <- enc2utf8(cells)
    if (!file.exists(file)) {
      partial <- tempfile("cell-names-", dirname(file))
      connection <- gzfile(partial, "wb", compression = 1L)
      writeBin(cells, connection)
      close(connection)
      file.rename(partial, file)
    }
    result <- list(
      cells = length(cells),
      ## Decompressed size: every name and its terminating NUL.
      bytes = sum(nchar(cells, type = "bytes")) + length(cells)
    )
    if (is.character(keep) && file.exists(file)) {
      try(
        {
          dir.create(keep, showWarnings = FALSE, recursive = TRUE)
          kept <- file.path(keep, basename(file))
          partial <- tempfile("cell-names-", keep)
          if (file.copy(file, partial)) {
            file.rename(partial, kept)
            description <- tempfile("cell-names-", keep)
            saveRDS(
              c(
                list(fingerprint = fingerprint, size = file.size(kept)),
                result
              ),
              description
            )
            file.rename(description, sub("[.]bin[.]gz$", ".rds", kept))
          }
          unlink(partial)
          old <- list.files(keep, full.names = TRUE)
          unlink(old[
            difftime(Sys.time(), file.mtime(old), units = "days") > 60
          ])
        },
        silent = TRUE
      )
    }
    result
  }
})
viewerCellNamesFile <- function(pack) {
  fingerprint <- as.character(pack$manifest$cell_order_fingerprint %||% "")
  if (
    !viewerPackCanonical(pack) ||
      length(fingerprint) != 1L ||
      !nzchar(fingerprint)
  ) {
    return(NULL)
  }
  entry <- .viewer_cell_names_files[[fingerprint]]
  if (!is.null(entry)) {
    return(entry)
  }
  cells <- pack$cells
  asset <- if (is.null(cells)) {
    viewerPackVerifiedAsset(pack, "common/cell_order.qs2")
  }
  if (is.null(cells) && is.null(asset)) {
    return(NULL)
  }
  directory <- file.path(tempdir(), "cerebro-cell-names")
  dir.create(directory, showWarnings = FALSE, recursive = TRUE)
  entry <- new.env(parent = emptyenv())
  entry$directory <- directory
  entry$file <- file.path(
    directory,
    paste0(gsub("[^A-Za-z0-9_-]", "_", fingerprint), ".bin.gz")
  )
  ## A file kept by an earlier process of these cells: nothing to decode.
  kept <- tryCatch(
    viewerCellNamesKept(fingerprint, pack$cell_count, entry$file),
    error = function(error) NULL
  )
  if (is.list(kept)) {
    entry$result <- kept
    assign(fingerprint, entry, envir = .viewer_cell_names_files)
    return(entry)
  }
  entry$arguments <- list(
    cells = cells,
    asset_file = asset$file,
    n = pack$cell_count,
    file = entry$file,
    keep = viewerCellNamesCache(),
    fingerprint = fingerprint
  )
  ## A daemon that cannot start (a blocked socket) times out; the file is then
  ## written in the session. .viewerMirai() gives it the Viewer's library paths.
  entry$task <- tryCatch(
    do.call(
      .viewerMirai,
      c(
        list(.expr = .viewer_cell_names_job, .timeout = 10000),
        entry$arguments
      )
    ),
    error = function(error) NULL
  )
  assign(fingerprint, entry, envir = .viewer_cell_names_files)
  entry
}
## The names of the canonical rows `index` of `pack`, cut out of its cell
## names file: only these strings are created. Naming the 100,000 cells of one
## spatial section took 0.9 s when the 800,000 names of the Pack were read for
## it. NULL while the file is not there; a caller then reads the Pack's cell
## order (viewerPackCellBarcodesAt() in core/viewer_pack.R).
viewerCellNamesRead <- function(pack, index) {
  entry <- viewerCellNamesEntry(pack)
  if (
    is.null(entry) ||
      !is.integer(index) ||
      anyNA(index) ||
      any(index < 1L | index > entry$result$cells)
  ) {
    return(NULL)
  }
  ## Every name, once read (viewerCellNamesWarm(), or below).
  all <- get0("cell names", envir = pack$cache, inherits = FALSE)
  if (!is.null(all)) {
    return(all[index])
  }
  layout <- viewerCellNamesLayout(pack, entry)
  if (is.null(layout)) {
    return(NULL)
  }
  ## Names asked for after a quarter of the cells were: every name, read at
  ## once. The sections of a grid or of Linked views ask for every cell a
  ## section at a time, and cutting them out one by one cost twice as much.
  layout$asked <- layout$asked + length(index)
  assign("cell names file", layout, envir = pack$cache)
  if (layout$asked * 4 >= entry$result$cells) {
    all <- viewerCellNamesSpan(layout, 1L, entry$result$cells)
    if (length(all) == entry$result$cells) {
      assign("cell names", all, envir = pack$cache)
      return(all[index])
    }
  }
  starts <- layout$starts[index]
  ## Each name with its terminating NUL, one after the other.
  positions <- sequence(layout$ends[index] - starts + 1L, from = starts)
  cells <- readBin(layout$bytes[positions], "character", n = length(index))
  if (length(cells) != length(index)) {
    return(NULL)
  }
  if (!isTRUE(layout$ascii)) {
    Encoding(cells) <- "UTF-8"
  }
  cells
}
## The written cell names file of `pack` (its entry), or NULL.
viewerCellNamesEntry <- function(pack) {
  fingerprint <- as.character(pack$manifest$cell_order_fingerprint %||% "")
  if (
    !viewerPackCanonical(pack) ||
      !is.environment(pack$cache) ||
      length(fingerprint) != 1L ||
      !nzchar(fingerprint)
  ) {
    return(NULL)
  }
  entry <- .viewer_cell_names_files[[fingerprint]]
  if (is.null(entry) || !is.list(entry$result) || !file.exists(entry$file)) {
    return(NULL)
  }
  entry
}
## The bytes of the cell names file, where each name starts and ends, and how
## many names were asked for: read once per process (the Pack's cache).
viewerCellNamesLayout <- function(pack, entry) {
  layout <- get0("cell names file", envir = pack$cache, inherits = FALSE)
  if (!is.null(layout)) {
    return(layout)
  }
  connection <- gzfile(entry$file, "rb")
  on.exit(close(connection), add = TRUE)
  bytes <- readBin(connection, "raw", n = entry$result$bytes)
  ## grepRaw() finds the NULs in 0.1 s where which(bytes == 0) took 2.5 s for
  ## the 81 MB of names of 3.9 million cells.
  ends <- grepRaw(as.raw(0L), bytes, all = TRUE, fixed = TRUE)
  if (
    length(bytes) != entry$result$bytes ||
      length(ends) != entry$result$cells
  ) {
    return(NULL)
  }
  layout <- list(
    bytes = bytes,
    ends = ends,
    starts = c(1L, ends[-length(ends)] + 1L),
    asked = 0,
    ## Marking ASCII names as UTF-8 changes nothing and took seconds.
    ascii = !any(bytes > as.raw(127L))
  )
  assign("cell names file", layout, envir = pack$cache)
  layout
}
## The names `first` to `last`, which lie one after the other in the file.
viewerCellNamesSpan <- function(layout, first, last) {
  bytes <- layout$bytes[layout$starts[[first]]:layout$ends[[last]]]
  names <- readBin(bytes, "character", n = last - first + 1L)
  if (!isTRUE(layout$ascii)) {
    Encoding(names) <- "UTF-8"
  }
  names
}
## Reads every cell name of `pack` while the session is idle, `step` names at
## a time, so that Linked views and the Spatial grid find them read. Making
## the 3.9 million names of the Allen atlas takes R about 10 s however they
## are read; in steps, no request waits for more than one step. Waits for the
## names file while it is being written.
viewerCellNamesWarm <- function(
  pack,
  step = 100000L,
  delay = 0.05,
  tries = 60L
) {
  if (!is.list(pack) || !is.environment(pack$cache)) {
    return(invisible(FALSE))
  }
  if (
    exists("cell names", envir = pack$cache, inherits = FALSE) ||
      isTRUE(get0("cell names warming", envir = pack$cache, inherits = FALSE))
  ) {
    return(invisible(FALSE))
  }
  entry <- viewerCellNamesEntry(pack)
  if (is.null(entry)) {
    if (tries > 0L && isTRUE(viewerCellNamesPending(pack))) {
      later::later(
        function() viewerCellNamesWarm(pack, step, delay, tries - 1L),
        2
      )
    }
    return(invisible(FALSE))
  }
  assign("cell names warming", TRUE, envir = pack$cache)
  cells <- entry$result$cells
  parts <- vector("list", ceiling(cells / step))
  part <- 0L
  finish <- function(all = NULL) {
    if (!is.null(all) && length(all) == cells) {
      assign("cell names", all, envir = pack$cache)
    }
    assign("cell names warming", FALSE, envir = pack$cache)
  }
  next_part <- function() {
    ## Read meanwhile by a request.
    if (exists("cell names", envir = pack$cache, inherits = FALSE)) {
      return(finish())
    }
    layout <- tryCatch(
      viewerCellNamesLayout(pack, entry),
      error = function(error) NULL
    )
    if (is.null(layout)) {
      return(finish())
    }
    part <<- part + 1L
    first <- (part - 1L) * step + 1L
    last <- min(part * step, cells)
    parts[[part]] <<- viewerCellNamesSpan(layout, first, last)
    if (last < cells) {
      later::later(next_part, delay)
    } else {
      finish(unlist(parts, use.names = FALSE))
    }
  }
  later::later(next_part, delay)
  invisible(TRUE)
}
## TRUE while the background process still writes the cell names of `pack`.
## Only looks: viewerCellNamesFile() starts the process.
viewerCellNamesPending <- function(pack) {
  fingerprint <- as.character(pack$manifest$cell_order_fingerprint %||% "")
  if (
    !viewerPackCanonical(pack) ||
      length(fingerprint) != 1L ||
      !nzchar(fingerprint)
  ) {
    return(FALSE)
  }
  entry <- .viewer_cell_names_files[[fingerprint]]
  !is.null(entry) &&
    is.null(entry$result) &&
    inherits(entry$task, "mirai") &&
    mirai::unresolved(entry$task)
}
## CRBs without a stored cell fingerprint would otherwise hash every barcode on
## each session's load. The value depends only on the file's cells.
.viewer_cell_fingerprint_cache <- new.env(parent = emptyenv())
.viewerCellFingerprintCached <- function(path, compute) {
  info <- if (is.character(path) && length(path) == 1L && !is.na(path)) {
    suppressWarnings(file.info(path, extra_cols = FALSE))
  } else {
    NULL
  }
  if (is.null(info) || is.na(info$size) || isTRUE(info$isdir)) {
    return(compute())
  }
  key <- .viewerFileVersionKey(path, info)
  cached <- .viewer_cell_fingerprint_cache[[key]]
  if (!is.null(cached)) {
    return(cached)
  }
  value <- compute()
  assign(key, value, envir = .viewer_cell_fingerprint_cache)
  value
}
viewerSource(cerebro_root_path("viewer/core/dataset_overview.R"), environment())
.crb_launch_state <- new.env(parent = emptyenv())
.crb_launch_state$prototypes <- list()
## The CRBs launchCerebro() has read, by path. The first session hands them to
## the Viewer's caches, so that no page reads the same file a second time.
viewerLaunchPrototypes <- function(prototypes) {
  .crb_launch_state$prototypes <- if (is.list(prototypes)) {
    prototypes
  } else {
    list()
  }
  invisible(NULL)
}
## The cell names of the configured Viewer Packs are written while
## launchCerebro() reads the CRBs. Started after them, the file of a 1.3
## million cell data set was not there yet when a browser that was already
## waiting got its first view, and the names went into the message instead
## (29 MB, 3 s).
if (.viewer_launch_reads_datasets) {
  for (prototype_path in Cerebro.options[["crb_file_to_load"]]) {
    viewerCellNamesFile(viewerPackOpenCached(
      prototype_path,
      .viewer_pack_process_cache
    ))
  }
}

server <- function(input, output, session) {
  source <- function(file, local = FALSE, ...) {
    dots <- list(...)
    if (identical(local, TRUE) && !length(dots)) {
      return(viewerSource(file, parent.frame()))
    }
    base::source(file, local = local, ...)
  }

  ##--------------------------------------------------------------------------##
  ## Load color setup and utility functions.
  ##--------------------------------------------------------------------------##
  source(cerebro_root_path("viewer/color_setup.R"), local = TRUE)
  source(cerebro_root_path("viewer/utility_functions.R"), local = TRUE)
  ## Catalog summary of a dataset target, or NULL.
  viewer_catalog_info <- function(target) {
    viewerDatasetInfo(Cerebro.options[[".dataset_catalog"]], target)
  }
  ## Configured bundle CRBs use the backend plan createShinyApp() validated.
  viewer_backend_plan <- function(path) {
    .configuredRuntimeBackendPlan(
      path,
      Cerebro.options[[".bundle_backend_plan"]],
      unname(Cerebro.options[["crb_file_to_load"]] %||% character())
    )
  }
  if (length(.crb_launch_state$prototypes)) {
    for (prototype_path in names(.crb_launch_state$prototypes)) {
      prototype <- .crb_launch_state$prototypes[[prototype_path]]
      .cacheCrbPrototype(
        prototype_path,
        prototype,
        .runtimeBackendCacheIdentity(viewer_backend_plan(prototype_path))
      )
      ## Check a thin CRB's H5 cell names while the user is on Data info.
      check <- .thinCrbH5CellCheck(
        prototype,
        prototype_path,
        viewer_backend_plan(prototype_path)
      )
      if (!is.null(check)) {
        crb_h5_cell_check_start(check$path, check$expected)
      }
    }
    .crb_launch_state$prototypes <- NULL
  }
  source(cerebro_root_path("viewer/coordinated_views/config.R"), local = TRUE)
  ## A view asks for the names and hover columns of its cells once it is
  ## drawn. While the cell names file of the data set is still being written
  ## the answer would carry every name itself: 29 MB for 1.3 million cells,
  ## which kept R busy for 3 to 5 s right after the first view of a browser
  ## that was waiting for the App. Such a request waits for the file instead;
  ## the view is drawn already, and the background process ends within its
  ## timeout whatever happens to it.
  viewer_aux_waiting <- new.env(parent = emptyenv())
  viewer_aux_waiting$requests <- list()
  viewer_aux_waiting_tick <- reactiveVal(0L)
  ## Answers `request`, or keeps it (FALSE) while the file is written or
  ## earlier requests wait.
  viewerAuxRequestReceive <- function(request) {
    if (
      length(viewer_aux_waiting$requests) ||
        viewerCellNamesPending(viewerPackCurrent())
    ) {
      viewer_aux_waiting$requests <- c(
        viewer_aux_waiting$requests,
        list(request)
      )
      return(invisible(FALSE))
    }
    cerebroCellViewAuxRequest(request)
    invisible(TRUE)
  }
  ## Answers the requests that waited, in the order they came; FALSE while the
  ## file is still being written.
  viewerAuxRequestRelease <- function() {
    if (!length(viewer_aux_waiting$requests)) {
      return(invisible(TRUE))
    }
    if (viewerCellNamesPending(viewerPackCurrent())) {
      return(invisible(FALSE))
    }
    requests <- viewer_aux_waiting$requests
    viewer_aux_waiting$requests <- list()
    for (request in requests) {
      cerebroCellViewAuxRequest(request)
    }
    invisible(TRUE)
  }
  observeEvent(
    input[["cell_view_aux_request"]],
    {
      if (!viewerAuxRequestReceive(input[["cell_view_aux_request"]])) {
        viewer_aux_waiting_tick(viewer_aux_waiting_tick() + 1L)
      }
    },
    ignoreInit = TRUE
  )
  observe({
    viewer_aux_waiting_tick()
    if (!isolate(viewerAuxRequestRelease())) {
      invalidateLater(50, session)
    }
  })
  source(cerebro_root_path("viewer/clone_contract.R"), local = TRUE)
  receptor_choices <- reactive({
    params <- data_set()$getParameters()
    if (!is.null(params[["receptor_group_plan"]])) {
      params[["receptor_group_options"]] %||%
        list(params[["receptor_group_plan"]])
    } else if (!is.null(params[["linked_trb_aa"]])) {
      list(NULL)
    } else {
      cerebro_native_definitions(data_set())
    }
  })
  # Linked views registers its callback only when loaded.
  receptor_bridge <- new.env(parent = emptyenv())
  receptor_choice <- reactiveVal(1L)
  observeEvent(
    viewer_loaded_dataset_context(),
    {
      receptor_choice(1L)
    },
    priority = 100
  )
  active_receptor_plan <- reactive({
    plans <- receptor_choices()
    i <- receptor_choice()
    if (i > length(plans)) {
      i <- 1L
    }
    plans[[i]]
  })

  ##--------------------------------------------------------------------------##
  ## Central parameters.
  ##--------------------------------------------------------------------------##
  preferences <- reactiveValues(
    cell_point_size = list(
      min = 1,
      max = 20,
      step = 1
    ),
    cell_point_opacity = list(
      min = 0.1,
      max = 1.0,
      step = 0.1
    ),
    cell_percentage_cells_to_show = list(
      min = 10,
      max = 100,
      step = 10
    ),
    use_webgl = TRUE,
    # Cell summaries use the already loaded colour/coordinate data. Complete
    # metadata is requested for one cell through Details, never for all points.
    # The shared scatter producers read this as their hover payload flag.
    show_hover_info_in_projections = FALSE
  )

  ## Outputs inside collapsed boxes may stay active while their owning sidebar
  ## page is current. Re-suspend them on every page switch so inactive modules
  ## cannot initialise expensive data or expression backends in the background.
  viewer_hidden_output_options <- list()
  outputOptions <- function(output, x, ...) {
    options <- list(...)
    owner <- viewerOutputTab(x)
    if (identical(options$suspendWhenHidden, FALSE) && !is.na(owner)) {
      viewer_hidden_output_options[[x]] <<- options
      options$suspendWhenHidden <- !identical(
        isolate(input[["sidebar"]]),
        owner
      )
    }
    do.call(shiny::outputOptions, c(list(x = output, name = x), options))
  }
  observeEvent(
    input[["sidebar"]],
    {
      tab <- input[["sidebar"]]
      ids <- names(viewer_hidden_output_options)
      for (id in ids) {
        options <- viewer_hidden_output_options[[id]]
        options$suspendWhenHidden <- !identical(viewerOutputTab(id), tab)
        do.call(
          shiny::outputOptions,
          c(list(x = output, name = id), options)
        )
      }
    },
    priority = 1000
  )

  ## page ID -> sidebar tab (viewerPageTabs() in viewer/core/shared_resources.R)
  viewer_initial_page_tabs <- viewerPageTabs()
  ## The author's start page, Data info without one (viewerStartPage() in
  ## viewer/core/shared_resources.R).
  initial_page <- viewerStartPage(Cerebro.options)
  ## A `?page=<id>` link overrides the start page for this visit.
  url_page <- viewerPageFromQuery(
    isolate(session$clientData$url_search),
    names(viewer_initial_page_tabs)
  )
  if (!is.null(url_page)) {
    initial_page <- url_page
  }
  initial_tab <- if (
    is.character(initial_page) &&
      length(initial_page) == 1L &&
      initial_page %in% names(viewer_initial_page_tabs)
  ) {
    unname(viewer_initial_page_tabs[[initial_page]])
  } else {
    NULL
  }
  conditional_tabs <- unname(viewer_initial_page_tabs[setdiff(
    names(viewer_initial_page_tabs),
    viewerPagesAlways()
  )])
  initial_page_applied <- reactiveVal(FALSE)
  ## Keep the address bar on the page being read, so the copied URL reopens it.
  ## A tab without a page id (none today) leaves the address bar alone.
  viewer_send_page_url <- function(tab) {
    page <- names(viewer_initial_page_tabs)[
      match(tab, viewer_initial_page_tabs)
    ]
    if (length(page) == 1L && !is.na(page)) {
      session$sendCustomMessage("cerebro_page_url", list(page = page))
    }
  }
  observeEvent(
    input[["sidebar"]],
    viewer_send_page_url(input[["sidebar"]]),
    ignoreInit = TRUE
  )
  if (!is.null(initial_tab) && !initial_tab %in% conditional_tabs) {
    session$onFlushed(
      function() {
        session$sendCustomMessage(
          "cerebro_initial_page",
          list(selected = initial_tab)
        )
        initial_page_applied(TRUE)
      },
      once = TRUE
    )
  }

  ##--------------------------------------------------------------------------##
  ## Load data set.
  ##--------------------------------------------------------------------------##

  ## reactive values holding available .crb files and the current selection.
  ## In single-file mode only 'selected' is used. For configured datasets,
  ## `files` is keyed by stable dataset id, `labels` is display-only, and
  ## `selected` stores the id rather than a label or path.
  available_crb_files <- reactiveValues(
    files = NULL,
    selected = NULL,
    names = NULL,
    labels = NULL
  )
  dataset_load_requested <- reactiveVal(FALSE)

  ## One immutable context identifies every load attempt. `epoch` changes with
  ## the Shiny session; `generation` advances before the public selection is
  ## changed. Browser messages never receive the path/object stored in target.
  viewer_dataset_epoch <- paste0(
    sample(c(letters, LETTERS, 0:9), 24L, replace = TRUE),
    collapse = ""
  )
  viewer_dataset_generation <- 0
  viewer_upload_serial <- 0L
  viewer_dataset_request <- reactiveVal(NULL)
  ## The data set this session's address opens: the one its first request
  ## selects, or NA when the address names a data set the app does not have.
  ## The first view is published for that address, and only from a frame of
  ## that data set (viewer_first_view_capture()).
  viewer_first_view_dataset <- NULL

  viewer_send_dataset_phase <- function(
    phase,
    dataset_context,
    request = isolate(viewer_dataset_request())
  ) {
    session$sendCustomMessage(
      "cerebro_dataset_context",
      list(
        phase = as.character(phase),
        dataset_context = dataset_context,
        selection = as.character(request$selection %||% ""),
        selection_nonce = request$selection_nonce %||% 0
      )
    )
  }

  viewer_clear_cell_view_aux <- function() {
    pending <- ls(envir = .cerebro_cell_view_aux_pending, all.names = TRUE)
    if (length(pending)) {
      rm(list = pending, envir = .cerebro_cell_view_aux_pending)
    }
  }

  ## Whether a request must materialize the full CRB: always outside Data info,
  ## and on Data info only without a usable catalog summary.
  viewer_dataset_load_required <- function(target) {
    info <- viewer_catalog_info(target)
    viewerDatasetLoadRequired(
      isolate(input[["sidebar"]]),
      info,
      initial_tab,
      isolate(initial_page_applied())
    )
  }

  viewer_request_dataset <- function(
    selection,
    target,
    dataset_key,
    source,
    force = FALSE,
    selection_nonce = 0
  ) {
    current <- isolate(viewer_dataset_request())
    same_request <- is.list(current) &&
      identical(current$selection, selection) &&
      identical(current$target, target) &&
      identical(current$source, source) &&
      identical(current$selection_nonce, selection_nonce) &&
      identical(current$dataset_context$dataset_key, dataset_key)
    if (same_request && !isTRUE(force)) {
      if (!identical(isolate(available_crb_files$selected), selection)) {
        available_crb_files$selected <- selection
      }
      return(invisible(current))
    }

    viewer_dataset_generation <<- viewer_dataset_generation + 1
    dataset_context <- viewerDatasetContext(
      viewer_dataset_epoch,
      dataset_key,
      viewer_dataset_generation
    )
    request <- list(
      selection = selection,
      target = target,
      source = source,
      selection_nonce = selection_nonce,
      dataset_context = dataset_context
    )

    ## Publish the invalidation before changing the selector-backed state. This
    ## makes the browser reject every previous generation while the new object
    ## is loading, and prevents old progressive aux data crossing the boundary.
    viewer_clear_cell_view_aux()
    removeNotification("dataset-load-error")
    viewer_send_dataset_phase("pending", dataset_context, request)
    ## Decide loading together with the request. A separate observer would run
    ## after the snapshot observer (priority 1000), which then loaded the CRB
    ## synchronously with the previous request's decision. Within one request
    ## the flag only moves from FALSE to TRUE, so the snapshot is built once.
    dataset_load_requested(viewer_dataset_load_required(target))
    viewer_dataset_request(request)
    if (!identical(isolate(available_crb_files$selected), selection)) {
      available_crb_files$selected <- selection
    }
    invisible(request)
  }

  viewer_requested_dataset_context <- reactive({
    request <- viewer_dataset_request()
    req(is.list(request), is.list(request$dataset_context))
    request$dataset_context
  })

  # Author defaults plus session edits, isolated by stable dataset key. Only
  # context-tagged user edits may enter this store (never stale slider binding).
  scatter_session <- reactiveValues()
  current_scatter_defaults <- reactive({
    key <- viewer_requested_dataset_context()$dataset_key
    scatter_session[[key]] %||%
      viewerScatterDefaults(Cerebro.options, key)
  })
  current_scatter_percentage <- reactiveVal(100)
  observe(
    {
      percentage <- current_scatter_defaults()$percentage_cells_to_show
      viewerPublishChanged(current_scatter_percentage, percentage)
    },
    priority = 1000
  )
  current_spatial_scatter_defaults <- reactive({
    key <- viewer_requested_dataset_context()$dataset_key
    viewerScatterDefaults(Cerebro.options, key, page = "spatial")
  })
  observeEvent(
    input$viewer_scatter_edit,
    {
      event <- input$viewer_scatter_edit
      context <- viewer_requested_dataset_context()
      if (!viewerDatasetContextEqual(event$dataset_context, context)) {
        return()
      }
      limits <- list(
        point_size = c(1, 20),
        point_opacity = c(0.1, 1),
        percentage_cells_to_show = c(10, 100)
      )
      values <- event$values
      if (
        is.null(values) &&
          is.character(event$field) &&
          length(event$field) == 1L
      ) {
        values <- stats::setNames(list(event$value), event$field)
      }
      if (
        !is.list(values) ||
          !length(values) ||
          is.null(names(values)) ||
          anyDuplicated(names(values)) ||
          !all(names(values) %in% names(limits))
      ) {
        return()
      }
      appearance <- current_scatter_defaults()
      for (field in names(values)) {
        value <- suppressWarnings(as.numeric(values[[field]]))
        if (
          length(value) != 1L ||
            !is.finite(value) ||
            value < limits[[field]][1] ||
            value > limits[[field]][2]
        ) {
          return()
        }
        appearance[[field]] <- value
      }
      scatter_session[[context$dataset_key]] <- appearance
    },
    priority = 100
  )
  observe({
    context <- viewer_requested_dataset_context()
    appearance <- current_scatter_defaults()
    session$sendCustomMessage(
      "cerebro_scatter_defaults",
      list(dataset_context = context, values = appearance)
    )
  })

  current_page_display_defaults <- function(page) {
    viewerPageDisplayDefaults(
      Cerebro.options,
      viewer_requested_dataset_context()$dataset_key,
      page
    )
  }

  ## listen to selected 'input_file', initialize before UI element is loaded
  observeEvent(input[['input_file']], ignoreNULL = FALSE, {
    selection <- viewerUploadPath(input[["input_file"]], Cerebro.options)
    dataset_key <- NULL
    dataset_source <- NULL
    dataset_target <- NULL
    if (nzchar(selection)) {
      viewer_upload_serial <<- viewer_upload_serial + 1L
      dataset_key <- paste0("__upload_", viewer_upload_serial, "__")
      dataset_source <- "upload"
      dataset_target <- selection
      ## an uploaded file replaces the pre-configured data sets, so clear the
      ## switcher state — otherwise the dropdown keeps offering the old data
      ## sets, which no longer match what is loaded.
      available_crb_files$files <- NULL
      available_crb_files$names <- NULL
      available_crb_files$labels <- NULL
      ## take path or object from 'Cerebro.options' if it is set and points to an
      ## existing file or object
    } else if (!is.null(Cerebro.options[["crb_file_to_load"]])) {
      file_to_load <- Cerebro.options[["crb_file_to_load"]]
      ## launchCerebro() and createShinyApp() always name several files; a
      ## hand-written configuration must do the same.
      file_names <- names(file_to_load)
      if (length(file_to_load) > 1L && !viewerDatasetIdsValid(file_names)) {
        stop(
          "Cerebro.options[['crb_file_to_load']] needs unique, non-empty names ",
          "when more than one file is given, e.g. c(sampleA = \"a.crb\", ",
          "sampleB = \"b.crb\").",
          call. = FALSE
        )
      }
      ## multiple files (or a single named file) -> enable dataset switcher
      if (length(file_to_load) > 1 || !is.null(names(file_to_load))) {
        available_crb_files$files <- file_to_load
        available_crb_files$names <- file_names
        configured_labels <- Cerebro.options[["dataset_labels"]]
        if (
          !is.character(configured_labels) ||
            is.null(names(configured_labels)) ||
            !identical(names(configured_labels), file_names) ||
            anyNA(configured_labels) ||
            any(!nzchar(configured_labels))
        ) {
          configured_labels <- stats::setNames(file_names, file_names)
        }
        available_crb_files$labels <- unname(configured_labels[file_names])

        ##--------------------------------------------------------------------##
        ## Check for a dataset specified in the URL (query string or path),
        ## e.g. '?dataset=sampleA' or '/sampleA'.
        ##--------------------------------------------------------------------##
        url_dataset <- NULL

        ## 1. query string (?dataset=...)
        query <- parseQueryString(session$clientData$url_search)
        if (!is.null(query$dataset)) {
          url_dataset <- query$dataset
        }

        ## 2. pathname (e.g. /dataset_name or /app/dataset_name). Use only the
        ## LAST path segment as the token, so the app still resolves it when
        ## mounted under a sub-path (e.g. shiny-server at /app/TCR -> "TCR").
        if (
          is.null(url_dataset) &&
            !is.null(session$clientData$url_pathname)
        ) {
          path_val <- session$clientData$url_pathname
          path_val <- gsub("/$", "", path_val) # drop trailing slash
          segments <- strsplit(path_val, "/", fixed = TRUE)[[1]]
          segments <- segments[nzchar(segments)]
          if (length(segments) > 0) {
            ## URL-decode so links with encoded names (e.g. %20) still match
            url_dataset <- utils::URLdecode(segments[length(segments)])
          }
        }

        ## URL/state identity is always the stable dataset id.
        if (!is.null(url_dataset)) {
          selection <- match_dataset_id_by_url(
            url_dataset,
            available_crb_files$files
          )
          if (selection != '') {
            message(glue::glue(
              "[{Sys.time()}] Dataset selected via URL: {url_dataset} -> {selection}"
            ))
          } else if (!is.null(query$dataset)) {
            ## Links match the dataset id only; an older link that named the
            ## file would otherwise open another dataset without a word. The
            ## path segment is not reported: it is often the app's mount path.
            showNotification(
              paste0(
                "The link names the dataset \"",
                url_dataset,
                "\", which this app does not have, so another dataset is ",
                "shown. Links use the dataset id, not the file name."
              ),
              type = "warning",
              duration = NULL,
              id = "dataset-link-unmatched"
            )
          }
        }

        ## if not chosen via URL: keep current selection, else pick default.
        ## crb_pick_smallest_file TRUE/NULL -> smallest file; FALSE -> first.
        if (selection != '') {
          ## already set by URL logic
        } else if (
          !is.null(available_crb_files$selected) &&
            available_crb_files$selected %in% names(file_to_load)
        ) {
          selection <- available_crb_files$selected
        } else if (
          !is.null(Cerebro.options[["initial_dataset"]]) &&
            Cerebro.options[["initial_dataset"]] %in% names(file_to_load)
        ) {
          selection <- Cerebro.options[["initial_dataset"]]
        } else {
          pick_smallest <- TRUE
          if (!is.null(Cerebro.options[["crb_pick_smallest_file"]])) {
            pick_smallest <- as.logical(
              Cerebro.options[["crb_pick_smallest_file"]]
            )
          }
          if (isTRUE(pick_smallest)) {
            file_sizes <- sapply(file_to_load, function(f) {
              if (file.exists(f)) {
                file.size(f)
              } else {
                Inf ## variable/object -> infinite size, skipped
              }
            })
            selection <- names(file_to_load)[[which.min(file_sizes)]]
          } else {
            selection <- names(file_to_load)[[1L]]
          }
        }
      } else {
        ## single unnamed file
        available_crb_files$files <- NULL
        available_crb_files$names <- NULL
        available_crb_files$labels <- NULL
        if (file.exists(file_to_load) || exists(file_to_load)) {
          selection <- file_to_load
          dataset_key <- "__single__"
          dataset_source <- "single"
          dataset_target <- selection
        }
      }
    }
    ## assign path to example file if none of the above apply
    if (length(selection) == 0 || all(selection == '')) {
      ## Resolve relative to cerebro_root, never via the package: the exported
      ## bundle, inst/app.R and the installed launcher all point cerebro_root at
      ## a directory that carries extdata/, so this fallback stays self-contained
      ## even when the app runs without CerebroNexus installed (a package
      ## lookup would then resolve to "" and silently break the fallback).
      selection <- file.path(
        Cerebro.options[["cerebro_root"]],
        "extdata/examples/example.crb"
      )
      dataset_key <- "__example__"
      dataset_source <- "example"
      dataset_target <- selection
    }
    if (is.null(dataset_key)) {
      dataset_key <- viewerDatasetName(
        available_crb_files$files,
        selection
      )
      dataset_source <- "configured"
      dataset_target <- viewerDatasetPath(
        available_crb_files$files,
        selection
      )
    }
    if (is.null(viewer_first_view_dataset)) {
      link <- parseQueryString(session$clientData$url_search)[["dataset"]]
      viewer_first_view_dataset <<- if (
        is.character(link) &&
          length(link) == 1L &&
          nzchar(link) &&
          !link %in% names(available_crb_files$files)
      ) {
        NA_character_
      } else {
        as.character(selection)
      }
    }
    viewer_request_dataset(
      selection = selection,
      target = dataset_target,
      dataset_key = dataset_key,
      source = dataset_source
    )
  })

  ## renderUI for the dataset switcher; shown only when >1 .crb files are
  ## available, inert (returns NULL) in single-file mode.
  output[["crb_file_selector_UI"]] <- renderUI({
    if (
      !is.null(available_crb_files$files) &&
        length(available_crb_files$files) > 1
    ) {
      labels <- available_crb_files$labels
      if (is.null(labels) && !is.null(available_crb_files$names)) {
        labels <- available_crb_files$names
      }
      choices <- viewerDatasetChoices(available_crb_files$files, labels)
      selected <- isolate(available_crb_files$selected)
      if (is.null(selected)) {
        selected <- unname(choices[[1L]])
      }
      selectInput(
        inputId = "crb_file_selector",
        label = "Dataset",
        choices = choices,
        selected = selected,
        width = "100%"
      )
    }
  })

  ## listen to the dataset switcher and update the current selection
  outputOptions(output, "crb_file_selector_UI", suspendWhenHidden = FALSE)
  observeEvent(
    list(input[['crb_file_selector']], input[['viewer_dataset_selection']]),
    {
      if (
        !is.null(input[['crb_file_selector']]) &&
          !is.null(available_crb_files$files) &&
          input[['crb_file_selector']] %in%
            unname(viewerDatasetChoices(
              available_crb_files$files,
              available_crb_files$labels
            ))
      ) {
        pending <- input[['viewer_dataset_selection']]
        nonce <- if (
          is.list(pending) &&
            identical(pending$value, input[['crb_file_selector']])
        ) {
          as.numeric(pending$nonce)
        } else {
          0
        }
        viewer_request_dataset(
          selection = input[['crb_file_selector']],
          target = viewerDatasetPath(
            available_crb_files$files,
            input[['crb_file_selector']]
          ),
          dataset_key = as.character(input[['crb_file_selector']]),
          source = "configured",
          selection_nonce = nonce
        )
      }
    }
  )

  ## Keep the address bar on the data set being read, like the page above. Only
  ## the configured data sets have ids a link can name; an upload has none.
  viewer_send_dataset_url <- function(selected, ids) {
    if (length(selected) == 1L && !is.na(selected) && selected %in% ids) {
      session$sendCustomMessage(
        "cerebro_dataset_url",
        list(dataset = as.character(selected))
      )
    }
  }
  observeEvent(
    available_crb_files$selected,
    viewer_send_dataset_url(
      available_crb_files$selected,
      available_crb_files$names
    ),
    ignoreNULL = TRUE
  )

  ## Keep the lightweight Data Info page independent of the full CRB: while the
  ## catalog describes the selection, read it in the background. Opening another
  ## page enables the ordinary data_set() chain (viewer_request_dataset()).
  observeEvent(
    available_crb_files$selected,
    {
      info <- viewer_catalog_info(viewerDatasetPath(
        available_crb_files$files,
        available_crb_files$selected
      ))
      selected <- available_crb_files$selected
      if (!is.null(info) && length(selected) == 1L) {
        session$onFlushed(
          function() {
            if (session$isClosed()) {
              return()
            }
            withReactiveDomain(session, {
              current <- isolate(available_crb_files$selected)
              if (
                length(current) == 1L &&
                  identical(as.character(current), as.character(selected))
              ) {
                path <- isolate(viewerDatasetPath(
                  available_crb_files$files,
                  selected
                ))
                start_crb_prefetch(
                  path,
                  .runtimeBackendCacheIdentity(viewer_backend_plan(path))
                )
              }
            })
          },
          once = TRUE
        )
      }
    },
    ignoreNULL = FALSE,
    priority = 100
  )

  observeEvent(
    input[["sidebar"]],
    {
      dataset_load_requested(viewerDatasetLoadOnTab(
        isolate(dataset_load_requested()),
        input[["sidebar"]]
      ))
    },
    ignoreNULL = FALSE
  )

  current_dataset_info <- reactive({
    req(!is.null(available_crb_files$selected))
    selected <- available_crb_files$selected
    info <- viewer_catalog_info(viewerDatasetPath(
      available_crb_files$files,
      selected
    ))
    if (!is.null(info)) {
      info$label <- viewerDatasetLabel(
        available_crb_files$files,
        selected,
        available_crb_files$labels
      )
      return(info)
    }

    req(isTRUE(dataset_load_requested()))
    data <- data_set()
    experiment <- data$getExperiment()
    scalar <- function(value) {
      if (is.null(value) || length(value) != 1L || is.na(value)) {
        return(NA_character_)
      }
      as.character(value)
    }
    list(
      label = viewerDatasetLabel(
        available_crb_files$files,
        selected,
        available_crb_files$labels
      ),
      path = selected,
      cells = .runtimeCerebroCellCount(data),
      overview = viewerDatasetOverview(
        data,
        gene_count = tryCatch(length(getGeneNames()), error = function(e) NULL),
        projections = tryCatch(availableProjections(), error = function(e) NULL)
      ),
      organism = scalar(experiment$organism),
      date = scalar(experiment$date_of_export)
    )
  })

  datasetLoadProgress <- function(label, percent, detail, done = FALSE) {
    request <- isolate(viewer_dataset_request())
    ## Nobody waits for a load started while Data info is shown.
    if (
      identical(session$userData$viewer_quiet_load, request$dataset_context)
    ) {
      return(invisible())
    }
    session$sendCustomMessage(
      "cerebro_dataset_load",
      list(
        label = as.character(label %||% "Dataset"),
        percent = max(0, min(100, as.numeric(percent))),
        detail = as.character(detail %||% ""),
        done = isTRUE(done),
        dataset_context = request$dataset_context,
        selection = as.character(request$selection %||% ""),
        selection_nonce = request$selection_nonce %||% 0
      )
    )
  }

  ## Catalog-backed Data info does not need to materialize the full dataset.
  ## Finish its switch feedback without falsely marking analysis data ready.
  observe({
    request <- viewer_dataset_request()
    req(is.list(request), !isTRUE(dataset_load_requested()))
    req(current_dataset_info())
    datasetLoadProgress(
      viewerDatasetLabel(
        available_crb_files$files,
        request$selection,
        available_crb_files$labels
      ),
      100,
      "Dataset information ready",
      done = TRUE
    )
  })

  viewer_dataset_snapshot <- reactive({
    request <- viewer_dataset_request()
    req(
      is.list(request),
      is.list(request$dataset_context),
      !is.null(request$target)
    )
    req(isTRUE(dataset_load_requested()))
    dataset_to_load <- request$target
    dataset_label <- isolate(viewerDatasetLabel(
      available_crb_files$files,
      request$dataset_context$dataset_key,
      available_crb_files$labels
    ))
    datasetLoadProgress(dataset_label, 8, "Preparing dataset")
    tryCatch(
      {
        if (exists(dataset_to_load)) {
          message(glue::glue(
            "[{Sys.time()}] Load data set from variable: {dataset_to_load}"
          ))
          data <- get(dataset_to_load)
        } else {
          ## Clone the process-cached prototype and attach session-local backends.
          ## Configured bundle CRBs consume the exact backend plan validated during
          ## createShinyApp(). Uploads and plain launches use the ordinary
          ## expression_backend field; serialized getters are not called.
          cache_key <- normalizePath(
            dataset_to_load,
            winslash = "/",
            mustWork = FALSE
          )
          if (is.null(.crb_process_cache[[cache_key]])) {
            prefetch_task <- crb_prefetch_tasks[[cache_key]]
            if (!is.null(prefetch_task)) {
              status <- prefetch_task$status()
              if (status %in% c("initial", "running")) {
                crb_prefetch_begin_wait(cache_key)
              }
              if (
                status %in%
                  c("initial", "running") &&
                  crb_prefetch_waited(cache_key) >= crb_prefetch_timeout_seconds
              ) {
                warning(
                  "CRB background prefetch did not finish within ",
                  crb_prefetch_timeout_seconds,
                  " s; loading synchronously.",
                  call. = FALSE
                )
                crb_prefetch_abandon(cache_key)
              } else if (status %in% c("initial", "running")) {
                datasetLoadProgress(
                  dataset_label,
                  24,
                  "Reading dataset in the background"
                )
                ## Re-check the time limit even if the task never reports back.
                invalidateLater(1000)
                prefetch_task$result()
              } else if (identical(status, "success")) {
                prefetched <- prefetch_task$result()
                req(identical(prefetched$path, as.character(dataset_to_load)))
                .cacheCrbPrototype(
                  dataset_to_load,
                  prefetched$prototype,
                  .runtimeBackendCacheIdentity(
                    viewer_backend_plan(dataset_to_load)
                  )
                )
                message(glue::glue(
                  "[{Sys.time()}] CRB background prefetch ready: ",
                  "{basename(dataset_to_load)}"
                ))
              } else {
                tryCatch(
                  prefetch_task$result(),
                  error = function(error) {
                    warning(
                      "CRB background prefetch failed; loading synchronously: ",
                      conditionMessage(error),
                      call. = FALSE
                    )
                  }
                )
              }
            }
          }
          datasetLoadProgress(dataset_label, 42, "Opening cells and metadata")
          data <- get_or_load_crb(
            dataset_to_load,
            Cerebro.options[[".bundle_backend_plan"]],
            unname(Cerebro.options[["crb_file_to_load"]] %||% character())
          )
        }
        datasetLoadProgress(dataset_label, 78, "Preparing viewer data")
        expression_is_deferred <- is.environment(data) &&
          exists("expression", envir = data, inherits = FALSE) &&
          isTRUE(rlang::env_binding_are_lazy(data, "expression"))
        if (expression_is_deferred) {
          message(glue::glue(
            "[{Sys.time()}] Data loaded; expression backend will attach on first use."
          ))
        } else {
          data$print()
          if (!is.null(data$expression)) {
            message(glue::glue(
              "[{Sys.time()}] Format of expression data: {class(data$expression)}"
            ))
          }
        }
        viewer_pack <- if (
          is.character(dataset_to_load) &&
            length(dataset_to_load) == 1L &&
            file.exists(dataset_to_load)
        ) {
          viewerPackOpenCached(dataset_to_load, .viewer_pack_process_cache)
        } else {
          NULL
        }
        if (!is.null(viewer_pack)) {
          ## In the process prototype too: it would keep them for every session.
          prototype <- .crb_process_cache[[normalizePath(
            dataset_to_load,
            winslash = "/",
            mustWork = FALSE
          )]]$object
          for (object in list(prototype, data)) {
            if (is.environment(object)) {
              viewerPackDropTrajectoryNames(viewer_pack, object)
            }
          }
        }
        datasetLoadProgress(dataset_label, 94, "Finalizing the workspace")
        attr(data, "cerebro_viewer_pack") <- viewer_pack
        attr(data, "cerebro_dataset_path") <- if (
          is.character(dataset_to_load) &&
            length(dataset_to_load) == 1L &&
            file.exists(dataset_to_load)
        ) {
          dataset_to_load
        }
        datasetLoadProgress(dataset_label, 100, "Ready", done = TRUE)
        list(ok = TRUE, data = data, dataset_context = request$dataset_context)
      },
      error = function(error) {
        if (inherits(error, "shiny.silent.error")) {
          stop(error)
        }
        list(
          ok = FALSE,
          error = error,
          dataset_context = request$dataset_context
        )
      }
    )
  })

  data_set <- reactive({
    snapshot <- viewer_dataset_snapshot()
    ## A failed dataset is recoverable through the global selector. A regular
    ## error escaping a downstream observer would close the whole Shiny session.
    validate(need(
      isTRUE(snapshot$ok),
      "The dataset could not be loaded. Choose another dataset."
    ))
    snapshot$data
  })

  viewer_loaded_dataset_context <- reactive({
    snapshot <- viewer_dataset_snapshot()
    req(isTRUE(snapshot$ok), is.list(snapshot$dataset_context))
    snapshot$dataset_context
  })

  viewer_current_dataset_key <- reactive({
    viewer_loaded_dataset_context()$dataset_key
  })

  ## Whether a data set is loaded, for work that must not load one itself
  ## (the pages prepared while the session is quiet, below).
  viewer_dataset_ready <- FALSE
  observe(
    {
      snapshot <- viewer_dataset_snapshot()
      viewer_dataset_ready <<- isTRUE(snapshot$ok)
      if (isTRUE(snapshot$ok)) {
        viewer_send_dataset_phase("ready", snapshot$dataset_context)
        ## Behind Data info, the Projection's code (which sends its first
        ## frame, overview/event_projection_update_plot.R) is loaded as soon
        ## as Data info has been sent, not after the session has been quiet
        ## for the other pages' work: a click a second later finds the frame.
        if (identical(isolate(input[["sidebar"]]), "loadData")) {
          session$onFlushed(
            function() {
              later::later(function() {
                if (
                  !session$isClosed() &&
                    identical(isolate(input[["sidebar"]]), "loadData")
                ) {
                  shiny::withReactiveDomain(
                    session,
                    load_deferred_viewer_server("overview/server.R")
                  )
                }
              })
            },
            once = TRUE
          )
        }
      } else {
        warning(
          "Viewer data set failed to load: ",
          conditionMessage(snapshot$error),
          call. = FALSE
        )
        viewer_send_dataset_phase("error", snapshot$dataset_context)
        showNotification(
          "The dataset could not be loaded. Choose another dataset or reload the app.",
          type = "error",
          duration = NULL,
          id = "dataset-load-error"
        )
      }
    },
    priority = 1000
  )

  ## Data info leaves the CRB unloaded, so the first analysis page paid for
  ## the session's copy of it. Make that copy a second after Data info shows a
  ## request, once the background read has published the CRB.
  viewer_quiet_load_armed <- NULL
  observe({
    request <- viewer_dataset_request()
    target <- request$target
    req(
      identical(input[["sidebar"]], "loadData"),
      !isTRUE(dataset_load_requested()),
      is.character(target),
      length(target) == 1L,
      file.exists(target)
    )
    key <- normalizePath(target, winslash = "/", mustWork = FALSE)
    if (!identical(viewer_quiet_load_armed, request$dataset_context)) {
      viewer_quiet_load_armed <<- request$dataset_context
      invalidateLater(1000)
    } else if (!is.null(.crb_process_cache[[key]])) {
      session$userData$viewer_quiet_load <- request$dataset_context
      dataset_load_requested(TRUE)
    } else if (!is.null(crb_prefetch_tasks[[key]])) {
      invalidateLater(1000)
    }
  })

  ## A websocket reconnect may resume the same Shiny session, in which case the
  ## snapshot reactive does not invalidate by itself. The browser enters a
  ## fail-closed pending phase on every connection and asks the session to replay
  ## the exact loaded snapshot before any cached view becomes usable again.
  observeEvent(
    input[["viewer_dataset_context_sync"]],
    {
      request <- isolate(viewer_dataset_request())
      if (!is.list(request) || !is.list(request$dataset_context)) {
        return()
      }
      snapshot <- isolate(viewer_dataset_snapshot())
      if (!is.list(snapshot) || !is.list(snapshot$dataset_context)) {
        return()
      }
      viewer_send_dataset_phase(
        if (isTRUE(snapshot$ok)) "ready" else "error",
        snapshot$dataset_context
      )
    },
    ignoreInit = TRUE,
    priority = 1001
  )

  ## The page benchmark must separate full dataset materialization from page
  ## readiness. Data Info intentionally uses the lightweight catalog and does
  ## not force data_set(), so a benchmark-only input provides an explicit,
  ## request-bound load boundary without opening (and warming) any analysis
  ## page. There is no UI control that sends this input in the product.
  observeEvent(
    input[["cerebro_benchmark_dataset_load_request"]],
    {
      request <- as.character(
        input[["cerebro_benchmark_dataset_load_request"]] %||% ""
      )
      dataset_load_requested(TRUE)
      loaded <- data_set()
      identity <- viewerDatasetIdentity()
      session$sendCustomMessage(
        "cerebro_benchmark_dataset_ready",
        list(
          request = request,
          cell_count = as.integer(identity$cell_count),
          dataset_fingerprint = as.character(identity$fingerprint),
          order_fingerprint = as.character(identity$order_fingerprint %||% "")
        )
      )
      invisible(loaded)
    },
    ignoreInit = TRUE,
    priority = 10000
  )

  ## Large projection coordinates already exist as interleaved Float32 assets
  ## in the validated Viewer Pack. Expose only that projection directory under
  ## a session-specific resource prefix so specialist views can fetch the file
  ## directly instead of copying the same 8 MB through R and Shiny's websocket.
  viewer_resource_prefixes <- character()
  viewer_resource_counts <- new.env(parent = emptyenv())
  viewer_resource_by_directory <- new.env(parent = emptyenv())
  ## Makes `directory` reachable under `prefix`.
  viewerRegisterStaticResource <- function(
    prefix,
    directory,
    immutable = FALSE
  ) {
    shiny::addResourcePath(prefix, directory)
    ## These files are binary arrays or already gzip files, which httpuv would
    ## otherwise gzip again for every request (10 MB of coordinates by 7 %,
    ## in half a second).
    server <- shiny::getShinyOption("server", default = NULL)
    if (!is.null(server)) {
      path <- if (immutable) {
        ## A shared prefix: later sessions take the file from the browser cache.
        viewerSharedResourceStaticPath(directory)
      } else {
        httpuv::staticPath(
          normalizePath(directory, mustWork = TRUE),
          headers = list("Content-Encoding" = "identity")
        )
      }
      server$setStaticPath(.list = stats::setNames(list(path), prefix))
    }
  }
  viewer_shared_resource_roots <- viewerSharedResourceRoots(Cerebro.options)
  viewerSharedResourceHeaders()
  ## The CRB file of the data set on screen when it is a configured one, whose
  ## first view may be published; NULL for an upload.
  viewer_shared_resource_sources <- viewerSharedResourceSources(Cerebro.options)
  viewer_first_view_source <- function() {
    path <- tryCatch(
      isolate(viewerDatasetPath(
        available_crb_files$files,
        available_crb_files$selected
      )),
      error = function(error) NULL
    )
    if (
      !is.character(path) ||
        length(path) != 1L ||
        is.na(path) ||
        !file.exists(path)
    ) {
      return(NULL)
    }
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    if (path %in% viewer_shared_resource_sources) path else NULL
  }
  ## Publishes the first view of this session's page from its first frame
  ## (viewer/core/shared_resources.R). Never fails a render.
  viewer_first_view_capture <- function(message) {
    if (!length(viewer_shared_resource_sources)) {
      return(invisible(NULL))
    }
    ## Not the frame of another data set than the address opens (one the user
    ## switched to), and not for a link that names a data set the app does not
    ## have: either would file cells under an address they do not belong to,
    ## and a link can vary without end.
    if (
      is.null(viewer_first_view_dataset) ||
        is.na(viewer_first_view_dataset) ||
        !identical(
          as.character(isolate(available_crb_files$selected)),
          viewer_first_view_dataset
        )
    ) {
      return(invisible(NULL))
    }
    try(
      viewerFirstViewCapture(
        message,
        isolate(session$clientData$url_pathname),
        isolate(session$clientData$url_search),
        viewer_shared_resource_roots,
        viewerFirstViewBasis(Cerebro.options),
        viewer_first_view_source(),
        viewerStartPage(Cerebro.options)
      ),
      silent = TRUE
    )
    invisible(NULL)
  }
  viewerStaticResourcePrefix <- function(kind, directory) {
    ## The Pack of a configured data set has one prefix for the whole process
    ## (viewer/core/shared_resources.R).
    shared <- viewerSharedResourcePrefix(
      kind,
      directory,
      viewer_shared_resource_roots,
      function(prefix, directory) {
        viewerRegisterStaticResource(prefix, directory, immutable = TRUE)
      }
    )
    if (!is.null(shared)) {
      return(shared)
    }
    ## Otherwise one prefix per directory and session: a new prefix for the same
    ## files gives them a new URL, so the browser downloads and keeps them again
    ## (the cell names, 1.46 million strings on Ren, on every frame).
    directory_key <- paste(kind, normalizePath(directory, mustWork = FALSE))
    if (
      exists(
        directory_key,
        envir = viewer_resource_by_directory,
        inherits = FALSE
      )
    ) {
      return(get(
        directory_key,
        envir = viewer_resource_by_directory,
        inherits = FALSE
      ))
    }
    count <- if (
      exists(kind, envir = viewer_resource_counts, inherits = FALSE)
    ) {
      get(kind, envir = viewer_resource_counts, inherits = FALSE) + 1L
    } else {
      1L
    }
    prefix <- paste0(
      "cerebro-",
      kind,
      "-",
      gsub("[^A-Za-z0-9_-]", "", session$token),
      "-",
      count
    )
    viewerRegisterStaticResource(prefix, directory)
    assign(kind, count, envir = viewer_resource_counts)
    assign(directory_key, prefix, envir = viewer_resource_by_directory)
    viewer_resource_prefixes <<- c(viewer_resource_prefixes, prefix)
    prefix
  }
  viewerCanonicalResourceIdentity <- function(pack) {
    identity <- tryCatch(
      viewerDatasetIdentity(),
      error = function(error) NULL
    )
    list(
      dataset_fingerprint = as.character(identity$fingerprint %||% ""),
      cell_order_fingerprint = as.character(
        pack$manifest$cell_order_fingerprint %||% ""
      ),
      pack_dataset_fingerprint = as.character(
        pack$manifest$dataset_fingerprint %||% ""
      )
    )
  }
  viewer_projection_resources <- new.env(parent = emptyenv())
  viewerProjectionAsset <- function(name, cell_indices = NULL) {
    pack <- viewerPackCurrent()
    if (
      !viewerPackCanonical(pack) ||
        (!is.null(cell_indices) &&
          !identical(as.integer(cell_indices), seq_len(pack$cell_count)))
    ) {
      return(NULL)
    }
    projection_names <- as.character(pack$manifest$projection_names)
    projection_index <- match(as.character(name), projection_names)
    if (is.na(projection_index)) {
      return(NULL)
    }
    asset_path <- file.path(
      "projections",
      sprintf("%03d.bin", projection_index)
    )
    key <- paste(pack$path, asset_path, sep = "::")
    if (exists(key, envir = viewer_projection_resources, inherits = FALSE)) {
      return(get(key, envir = viewer_projection_resources, inherits = FALSE))
    }
    asset <- viewerPackVerifiedAsset(
      pack,
      asset_path,
      accept = function(asset) {
        identical(asset$dtype, "float32") &&
          length(asset$dimensions) == 2L &&
          identical(asset$dimensions[[1L]], as.integer(pack$cell_count)) &&
          asset$dimensions[[2L]] %in% c(2L, 3L)
      }
    )
    if (is.null(asset)) {
      return(NULL)
    }
    prefix <- viewerStaticResourcePrefix("projection", dirname(asset$file))
    descriptor <- c(
      list(
        protocol = "canonical-projection-v1",
        projection_name = as.character(name),
        url = paste0(prefix, "/", basename(asset$file)),
        cells = asset$dimensions[[1L]],
        dimensions = asset$dimensions[[2L]],
        dtype = "float32",
        bytes = asset$bytes,
        checksum = asset$checksum
      ),
      viewerCanonicalResourceIdentity(pack)
    )
    assign(key, descriptor, envir = viewer_projection_resources)
    descriptor
  }
  viewerProjectionCatalog <- function() {
    pack <- viewerPackCurrent()
    names <- if (is.list(pack)) {
      as.character(pack$manifest$projection_names)
    } else {
      character()
    }
    Filter(
      Negate(is.null),
      lapply(names, viewerProjectionAsset)
    )
  }
  ## The canonical cell names as one static file of NUL-terminated UTF-8
  ## strings, gzip-compressed (26 MB -> 6.5 MB for 1.3 M cells). A view then
  ## sends the canonical index of its points and the browser downloads the
  ## names once, instead of R encoding a million names into the message of
  ## every view (about a second, and 29 MB). See viewerCellNamesFile().
  viewerCellNamesResource <- function() {
    pack <- viewerPackCurrent()
    entry <- viewerCellNamesFile(pack)
    if (is.null(entry)) {
      return(NULL)
    }
    if (is.null(entry$result)) {
      ## Never waits for the background process: until it finishes (or its
      ## timeout resolves it to an error), names go in the message and a
      ## later view uses the file.
      if (inherits(entry$task, "mirai") && mirai::unresolved(entry$task)) {
        return(NULL)
      }
      value <- if (inherits(entry$task, "mirai")) {
        mirai::call_mirai(entry$task)$data
      }
      if (mirai::is_error_value(value) || is.null(entry$task)) {
        value <- tryCatch(
          eval(.viewer_cell_names_job, entry$arguments, baseenv()),
          error = function(error) NULL
        )
      }
      ## Invalid names (NULL) are sent in messages instead.
      entry$result <- if (is.list(value) && file.exists(entry$file)) {
        value
      } else {
        FALSE
      }
      entry$task <- entry$arguments <- NULL
    }
    if (!is.list(entry$result)) {
      return(NULL)
    }
    descriptor <- c(
      list(
        protocol = "canonical-cell-names-v1",
        url = paste0(
          viewerStaticResourcePrefix("cell-names", entry$directory),
          "/",
          basename(entry$file)
        ),
        encoding = "gzip",
        cells = entry$result$cells,
        bytes = entry$result$bytes
      ),
      viewerCanonicalResourceIdentity(pack)
    )
    ## A browser that could not read the file gets the names in messages.
    failed <- isolate(input[["cell_view_names_resource_failed"]])
    if (identical(failed, descriptor$url)) NULL else descriptor
  }
  ## Trajectory frames may bind an exact row subset to a canonical projection.
  ## The binding is published only by the Viewer Pack builder after exact
  ## coordinate comparison. Non-matching frames retain their dedicated geometry
  ## asset.
  ## A verified Float32 x/y coordinate asset for `cells` cells.
  viewerXYGeometryAsset <- function(pack, path, cells) {
    viewerPackVerifiedAsset(pack, path, accept = function(asset) {
      identical(asset$dtype, "float32") &&
        identical(asset$dimensions, c(cells, 2L)) &&
        identical(asset$bytes, as.numeric(cells) * 2 * 4)
    })
  }
  viewer_trajectory_resources <- new.env(parent = emptyenv())
  viewerTrajectoryFrameAsset <- function(method, name) {
    pack <- viewerPackCurrent()
    if (!viewerPackCanonical(pack)) {
      return(NULL)
    }
    frame <- viewerPackTrajectoryFrame(pack, method, name)
    if (is.null(frame)) {
      return(NULL)
    }
    key <- paste(pack$path, method, name, sep = "::")
    if (exists(key, envir = viewer_trajectory_resources, inherits = FALSE)) {
      return(get(key, envir = viewer_trajectory_resources, inherits = FALSE))
    }
    codes <- viewerPackVerifiedAsset(
      pack,
      frame$state_codes_path,
      accept = function(asset) {
        bytes_per_code <- switch(
          asset$dtype,
          uint8 = 1L,
          uint16 = 2L,
          uint32 = 4L,
          NA_integer_
        )
        identical(asset$dimensions, frame$cells) &&
          !is.na(bytes_per_code) &&
          identical(asset$bytes, as.numeric(frame$cells) * bytes_per_code)
      }
    )
    dictionary <- if (!is.null(codes)) {
      viewerPackVerifiedAsset(pack, frame$state_dictionary_path)
    }
    if (is.null(dictionary)) {
      return(NULL)
    }
    levels <- tryCatch(
      as.character(jsonlite::read_json(
        dictionary$file,
        simplifyVector = TRUE
      )),
      error = function(error) NULL
    )
    if (is.null(levels) || !identical(length(levels), dictionary$dimensions)) {
      return(NULL)
    }
    geometry_kind <- as.character(frame$geometry_kind)
    projection <- NULL
    subset <- NULL
    if (identical(geometry_kind, "canonical_projection")) {
      projection <- viewerProjectionAsset(frame$projection_name)
      canonical_cells <- as.integer(pack$cell_count)
      if (is.null(projection) || frame$cells > canonical_cells) {
        return(NULL)
      }
      subset_kind <- as.character(frame$subset_kind)
      subset_count <- switch(
        subset_kind,
        identity = 0L,
        include_uint32 = frame$cells,
        exclude_uint32 = canonical_cells - frame$cells,
        NA_integer_
      )
      if (is.na(subset_count)) {
        return(NULL)
      }
      subset <- list(
        protocol = "canonical-subset-v1",
        kind = subset_kind,
        canonical_cells = canonical_cells,
        cells = frame$cells,
        index_base = 0L,
        dtype = "uint32",
        bytes = 0,
        checksum = ""
      )
      if (!identical(subset_kind, "identity")) {
        subset_asset <- viewerPackVerifiedAsset(
          pack,
          frame$subset_path,
          accept = function(asset) {
            identical(asset$dtype, "uint32") &&
              identical(asset$dimensions, subset_count) &&
              identical(asset$bytes, as.numeric(subset_count) * 4)
          }
        )
        if (is.null(subset_asset)) {
          return(NULL)
        }
        subset$bytes <- subset_asset$bytes
        subset$checksum <- subset_asset$checksum
      }
    } else {
      geometry <- viewerXYGeometryAsset(pack, frame$geometry_path, frame$cells)
      if (is.null(geometry)) {
        return(NULL)
      }
    }
    prefix <- viewerStaticResourcePrefix("trajectory", dirname(codes$file))
    resource_url <- function(file) paste0(prefix, "/", basename(file))
    if (!is.null(subset) && !identical(subset$kind, "identity")) {
      subset$url <- resource_url(subset_asset$file)
      assign(subset$url, subset_asset$file, envir = viewer_trajectory_subsets)
    }
    descriptor <- c(
      list(
        protocol = "trajectory-frame-v1",
        cells = frame$cells,
        canonical_cells = as.integer(pack$cell_count),
        geometry_kind = geometry_kind,
        projection = if (identical(geometry_kind, "canonical_projection")) {
          projection
        } else {
          list(
            url = resource_url(geometry$file),
            cells = frame$cells,
            dimensions = 2L,
            dtype = "float32",
            bytes = geometry$bytes,
            checksum = geometry$checksum
          )
        },
        subset = subset,
        state = list(
          url = resource_url(codes$file),
          cells = frame$cells,
          dtype = codes$dtype,
          bytes = codes$bytes,
          checksum = codes$checksum,
          levels = I(levels)
        )
      ),
      viewerCanonicalResourceIdentity(pack)
    )
    assign(key, descriptor, envir = viewer_trajectory_resources)
    descriptor
  }
  ## The subset file of each trajectory frame resource, by its URL.
  viewer_trajectory_subsets <- new.env(parent = emptyenv())
  ## The canonical rows (0-based, in frame order) of a trajectory frame drawn
  ## from a Viewer Pack subset, read from that file; NULL for an identity
  ## frame (whose rows travel as a range) or a frame of its own geometry.
  viewerTrajectoryFrameRows <- function(resource) {
    subset <- resource$subset
    if (
      !is.list(subset) ||
        !isTRUE(subset$kind %in% c("include_uint32", "exclude_uint32"))
    ) {
      return(NULL)
    }
    url <- as.character(subset$url %||% "")
    if (!exists(url, envir = viewer_trajectory_subsets, inherits = FALSE)) {
      return(NULL)
    }
    canonical <- as.integer(subset$canonical_cells)
    count <- if (identical(subset$kind, "include_uint32")) {
      as.integer(subset$cells)
    } else {
      canonical - as.integer(subset$cells)
    }
    stored <- tryCatch(
      readBin(
        get(url, envir = viewer_trajectory_subsets, inherits = FALSE),
        "integer",
        n = count,
        size = 4L,
        endian = "little"
      ),
      error = function(error) NULL
    )
    if (
      length(stored) != count ||
        anyNA(stored) ||
        any(stored < 0L | stored >= canonical)
    ) {
      return(NULL)
    }
    if (identical(subset$kind, "include_uint32")) {
      return(stored)
    }
    keep <- rep(TRUE, canonical)
    keep[stored + 1L] <- FALSE
    which(keep) - 1L
  }
  ## Spatial coordinates have their own physical coordinate system and row
  ## order. Publish only a Viewer Pack asset whose canonical cell mapping is an
  ## exact match for the current unrotated frame; every other case retains the
  ## established websocket path.
  viewer_spatial_resources <- new.env(parent = emptyenv())
  viewerSpatialGeometryAsset <- function(name, cell_indices, rotation = 0) {
    pack <- viewerPackCurrent()
    if (!viewerPackCanonical(pack)) {
      return(NULL)
    }
    frame <- viewerPackSpatialFrame(pack, name)
    stored_index <- viewerPackSpatialIndex(pack, name)
    rotation <- suppressWarnings(as.numeric(rotation))
    if (
      is.null(frame) ||
        length(rotation) != 1L ||
        is.na(rotation) ||
        !identical(rotation, 0) ||
        !identical(as.integer(cell_indices), stored_index) ||
        !identical(length(stored_index), frame$cells)
    ) {
      return(NULL)
    }
    key <- paste(pack$path, frame$geometry_path, sep = "::")
    if (exists(key, envir = viewer_spatial_resources, inherits = FALSE)) {
      return(get(key, envir = viewer_spatial_resources, inherits = FALSE))
    }
    asset <- viewerXYGeometryAsset(pack, frame$geometry_path, frame$cells)
    if (is.null(asset)) {
      return(NULL)
    }
    prefix <- viewerStaticResourcePrefix("spatial", dirname(asset$file))
    descriptor <- c(
      list(
        protocol = "spatial-geometry-v1",
        spatial_name = as.character(name),
        url = paste0(prefix, "/", basename(asset$file)),
        cells = frame$cells,
        dimensions = 2L,
        dtype = "float32",
        bytes = asset$bytes,
        checksum = asset$checksum
      ),
      viewerCanonicalResourceIdentity(pack)
    )
    assign(key, descriptor, envir = viewer_spatial_resources)
    descriptor
  }
  viewerSpatialGeometryCatalog <- function() {
    pack <- viewerPackCurrent()
    frames <- if (is.list(pack)) pack$manifest$spatial_frames else NULL
    if (!is.data.frame(frames) || !nrow(frames)) {
      return(list())
    }
    dataset <- spatial_dataset_name(
      available_crb_files$files,
      available_crb_files$selected
    )
    resources <- lapply(unique(as.character(frames$name)), function(name) {
      viewerSpatialGeometryAsset(
        name,
        viewerPackSpatialIndex(pack, name),
        spatialPlotRotation(Cerebro.options, dataset, name)
      )
    })
    Filter(Negate(is.null), resources)
  }
  ## Categorical metadata codes are also stored in canonical cell order. The
  ## first Linked views frame needs one such column, which can otherwise be the
  ## largest remaining websocket vector. Keep the small level/color contract in
  ## the bundle and let the browser fetch the validated packed codes directly.
  viewer_metadata_resources <- new.env(parent = emptyenv())
  viewerMetadataCodesAsset <- function(name, levels = NULL) {
    pack <- viewerPackCurrent()
    if (
      !viewerPackCanonical(pack) ||
        !.runtimeIsString(name)
    ) {
      return(NULL)
    }
    metadata_names <- as.character(pack$manifest$metadata_names)
    metadata_index <- match(name, metadata_names)
    if (is.na(metadata_index)) {
      return(NULL)
    }
    prefix_path <- file.path("metadata", sprintf("%03d", metadata_index))
    codes_path <- paste0(prefix_path, ".codes.bin")
    dictionary_path <- paste0(prefix_path, ".dictionary.json")
    requested_levels <- if (is.null(levels)) NULL else as.character(levels)
    ## The levels by their hash: a group of a thousand levels or more (the
    ## Allen atlas's supertypes) would pass the 10,000 bytes an R name may have.
    key <- paste(
      pack$path,
      codes_path,
      rlang::hash(requested_levels),
      sep = "::"
    )
    if (exists(key, envir = viewer_metadata_resources, inherits = FALSE)) {
      return(get(key, envir = viewer_metadata_resources, inherits = FALSE))
    }
    codes <- viewerPackVerifiedAsset(
      pack,
      codes_path,
      accept = function(asset) {
        bytes_per_code <- c(uint8 = 1L, uint16 = 2L)[asset$dtype]
        length(bytes_per_code) == 1L &&
          !is.na(bytes_per_code) &&
          identical(asset$dimensions, as.integer(pack$cell_count)) &&
          identical(
            asset$bytes,
            as.numeric(pack$cell_count) * unname(bytes_per_code)
          )
      }
    )
    dictionary_asset <- if (!is.null(codes)) {
      viewerPackVerifiedAsset(pack, dictionary_path)
    }
    if (is.null(dictionary_asset)) {
      return(NULL)
    }
    dictionary <- tryCatch(
      as.character(jsonlite::read_json(
        dictionary_asset$file,
        simplifyVector = TRUE
      )),
      error = function(error) NULL
    )
    target_levels <- if (is.null(requested_levels)) {
      sort(unique(dictionary))
    } else {
      requested_levels
    }
    remap <- match(dictionary, target_levels) - 1L
    if (
      is.null(dictionary) ||
        !identical(length(dictionary), dictionary_asset$dimensions) ||
        anyNA(remap)
    ) {
      return(NULL)
    }
    resource_prefix <- viewerStaticResourcePrefix(
      "metadata",
      dirname(codes$file)
    )
    descriptor <- c(
      list(
        protocol = "canonical-metadata-codes-v1",
        url = paste0(resource_prefix, "/", basename(codes$file)),
        cells = as.integer(pack$cell_count),
        dtype = codes$dtype,
        bytes = codes$bytes,
        checksum = codes$checksum
      ),
      viewerCanonicalResourceIdentity(pack),
      list(
        metadata_name = as.character(name),
        levels = I(target_levels),
        ## Viewer Pack uses 0 for missing and 1..K for dictionary entries.
        ## Linked views uses -1 for missing and 0..K-1 for its displayed levels.
        code_map = I(c(-1L, as.integer(remap)))
      )
    )
    assign(key, descriptor, envir = viewer_metadata_resources)
    descriptor
  }
  ## A numeric metadata column as the Viewer Pack stores it: float32 values in
  ## canonical cell order.
  viewerMetadataValuesAsset <- function(name) {
    pack <- viewerPackCurrent()
    if (
      !viewerPackCanonical(pack) ||
        !is.character(name) ||
        length(name) != 1L ||
        is.na(name)
    ) {
      return(NULL)
    }
    metadata_index <- match(name, as.character(pack$manifest$metadata_names))
    if (is.na(metadata_index)) {
      return(NULL)
    }
    values_path <- file.path(
      "metadata",
      sprintf("%03d.bin", metadata_index)
    )
    key <- paste(pack$path, values_path, sep = "::")
    if (exists(key, envir = viewer_metadata_resources, inherits = FALSE)) {
      return(get(key, envir = viewer_metadata_resources, inherits = FALSE))
    }
    values <- viewerPackVerifiedAsset(
      pack,
      values_path,
      accept = function(asset) {
        identical(asset$dtype, "float32") &&
          identical(asset$bytes, as.numeric(pack$cell_count) * 4)
      }
    )
    if (is.null(values)) {
      return(NULL)
    }
    resource_prefix <- viewerStaticResourcePrefix(
      "metadata",
      dirname(values$file)
    )
    descriptor <- c(
      list(
        protocol = "canonical-metadata-values-v1",
        url = paste0(resource_prefix, "/", basename(values$file)),
        cells = as.integer(pack$cell_count),
        dtype = "float32",
        bytes = values$bytes,
        checksum = values$checksum
      ),
      viewerCanonicalResourceIdentity(pack),
      list(metadata_name = as.character(name))
    )
    assign(key, descriptor, envir = viewer_metadata_resources)
    descriptor
  }
  ## What the browser needs to summarise a selection of single-view cells by
  ## itself (count, profile, composition): the groups' canonical codes and
  ## colours. NULL without a Viewer Pack in canonical order.
  viewerSelectionSpec <- function() {
    metadata <- viewerProjectionFirstFrameMetadata()
    groups <- intersect(getGroups(), colnames(metadata))
    descriptors <- lapply(groups, viewerSelectionColumn)
    names(descriptors) <- groups
    descriptors <- Filter(Negate(is.null), descriptors)
    if (!length(descriptors)) {
      return(NULL)
    }
    parameters <- tryCatch(getParameters(), error = function(e) NULL)
    list(
      total = nrow(metadata),
      unit = tryCatch(getObservationUnit()$plural, error = function(e) "cells"),
      main_group = if (is.list(parameters)) parameters[["main_group"]],
      groups = I(groups),
      metadata_columns = I(setdiff(colnames(metadata), "cell_barcode")),
      columns = descriptors,
      cell_names = viewerCellNamesResource(),
      ## The table highlight colours of prettifyTable().
      table_colors = tryCatch(
        cerebro_plotly_theme()[c("accent", "signal", "up", "down")],
        error = function(e) NULL
      )
    )
  }
  ## One metadata column for the browser: canonical codes, levels and colours
  ## of a categorical column, or the float32 values of a numeric one.
  viewerSelectionColumn <- function(name) {
    metadata <- viewerProjectionFirstFrameMetadata()
    values <- metadata[[name]]
    if (is.null(values)) {
      return(NULL)
    }
    if (is.numeric(values)) {
      resource <- viewerMetadataValuesAsset(name)
      if (is.null(resource)) {
        return(NULL)
      }
      return(list(name = name, kind = "numeric", resource = resource))
    }
    levels <- if (name %in% getGroups()) {
      as.character(getGroupLevels(name))
    } else if (is.factor(values)) {
      levels(values)
    }
    resource <- viewerMetadataCodesAsset(name, levels)
    if (is.null(resource)) {
      return(NULL)
    }
    levels <- as.character(resource$levels)
    colors <- assignColorsToGroups(
      stats::setNames(
        data.frame(factor(levels, levels = levels)),
        name
      ),
      name
    )
    list(
      name = name,
      kind = "categorical",
      levels = I(levels),
      colors = I(unname(as.character(colors[levels]))),
      ## Tables colour the cells of grouping and cell cycle columns, as
      ## prettifyTable() does.
      palette = name %in%
        c(getGroups(), tryCatch(getCellCycle(), error = function(e) NULL)) &&
        name %in% names(reactive_colors()),
      resource = resource
    )
  }
  observeEvent(input[["cell_view_selection_spec_request"]], {
    request <- input[["cell_view_selection_spec_request"]]
    context <- viewer_loaded_dataset_context()
    req(viewerDatasetContextEqual(request$dataset_context, context))
    spec <- tryCatch(viewerSelectionSpec(), error = function(e) NULL)
    session$sendCustomMessage(
      "cell_view_selection_spec",
      c(list(dataset_context = context), spec %||% list(unavailable = TRUE))
    )
  })
  ## Columns the browser asks for at once (a table needs all of them).
  observeEvent(input[["cell_view_column_request"]], {
    request <- input[["cell_view_column_request"]]
    context <- viewer_loaded_dataset_context()
    names <- as.character(unlist(request$names))
    req(
      viewerDatasetContextEqual(request$dataset_context, context),
      length(names)
    )
    columns <- lapply(names, function(name) {
      tryCatch(viewerSelectionColumn(name), error = function(e) NULL) %||%
        list(unavailable = TRUE)
    })
    names(columns) <- names
    session$sendCustomMessage(
      "cell_view_column",
      list(dataset_context = context, columns = columns)
    )
  })
  session$onSessionEnded(function() {
    for (prefix in viewer_resource_prefixes) {
      try(shiny::removeResourcePath(prefix), silent = TRUE)
    }
  })

  cv_saved_view_cells <- reactive({
    metadata <- getMetaData()
    if ("cell_barcode" %in% colnames(metadata)) {
      as.character(metadata$cell_barcode)
    } else {
      rownames(metadata)
    }
  })

  viewerDatasetIdentity <- reactive({
    dataset <- data_set()
    pack <- attr(dataset, "cerebro_viewer_pack", exact = TRUE)
    pack_fingerprint <- if (is.list(pack)) {
      as.character(pack$manifest$dataset_fingerprint %||% "")
    } else {
      ""
    }
    order_fingerprint <- if (is.list(pack)) {
      as.character(pack$manifest$cell_order_fingerprint %||% "")
    } else {
      ""
    }
    stored_fingerprint <- dataset$cell_fingerprint
    cell_identity <- if (
      is.character(stored_fingerprint) &&
        length(stored_fingerprint) == 1L &&
        !is.na(stored_fingerprint) &&
        grepl("^md5-cell-set-v1:[[:xdigit:]]{32}$", stored_fingerprint)
    ) {
      list(cell_count = getNumberOfCells(), fingerprint = stored_fingerprint)
    } else {
      .viewerCellFingerprintCached(
        attr(dataset, "cerebro_dataset_path", exact = TRUE),
        function() {
          cells <- cv_saved_view_cells()
          list(
            cell_count = length(cells),
            fingerprint = cv_config_dataset_fingerprint(
              cells,
              stored_fingerprint
            )
          )
        }
      )
    }
    list(
      cell_count = cell_identity$cell_count,
      fingerprint = cell_identity$fingerprint,
      order_fingerprint = order_fingerprint,
      pack_fingerprint = pack_fingerprint
    )
  })

  cv_saved_view_dataset <- function(config = NULL) {
    identity <- viewerDatasetIdentity()
    context <- viewer_loaded_dataset_context()
    # Only an outbound indexed selection can use a subset for membership.
    # Incoming portable files always validate against the complete population.
    selected <- NULL
    if (
      is.list(config) &&
        identical(config$schema, CV_CONFIG_SCHEMA) &&
        is.list(config$selection) &&
        !is.null(config$selection$indices)
    ) {
      selected <- cv_indexed_export_cells(
        data_set(),
        config$selection$indices,
        identity$cell_count
      )
    }
    list(
      cells = if (is.null(selected)) cv_saved_view_cells() else selected,
      population = if (!is.null(selected)) identity$cell_count,
      fingerprint = identity$fingerprint,
      dataset_context = context
    )
  }

  ## Group levels scan every cell; resolve them once per dataset rather than on
  ## every page switch that republishes the catalogs below.
  viewer_overview_category_resources <- reactive({
    Filter(
      Negate(is.null),
      lapply(getGroups(), function(group) {
        viewerMetadataCodesAsset(group, getGroupLevels(group))
      })
    )
  })

  observe({
    tab <- input[["sidebar"]]
    identity <- viewerDatasetIdentity()
    ## A dataset opened in this session (an upload, another CRB) starts its
    ## cell-name file here; launch datasets started theirs at start-up.
    viewerCellNamesFile(viewerPackCurrent())
    ## The names are no longer read ahead while the session is idle: Linked
    ## views and the Spatial grid work with canonical rows, and a table, a
    ## hover or a click names its own cells from the names file. Reading all
    ## 3.9 million of them took the R process about 4 s that every page
    ## opened in the first seconds had to wait for.
    loaded_context <- viewer_loaded_dataset_context()
    dataset_identity <- list(
      dataset_context = loaded_context,
      dataset_id = viewer_current_dataset_key(),
      cell_count = as.integer(identity$cell_count),
      cell_fingerprint = as.character(identity$fingerprint),
      cell_order_fingerprint = as.character(identity$order_fingerprint %||% ""),
      pack_dataset_fingerprint = as.character(identity$pack_fingerprint %||% "")
    )
    session$sendCustomMessage(
      "cerebro_saved_view_dataset",
      dataset_identity
    )
    ## The resource catalogs let the browser prefetch immutable Pack files.
    ## Only the current page's catalog is published at once; the others, and
    ## the Projection category assets (each scans every cell for its group
    ## levels), after this flush has sent the page, unless the user has moved
    ## on (which re-runs this observer).
    after_flush <- function(publish) {
      session$onFlushed(
        function() {
          if (session$isClosed()) {
            return()
          }
          withReactiveDomain(
            session,
            isolate({
              if (
                identical(input[["sidebar"]], tab) &&
                  identical(viewer_loaded_dataset_context(), loaded_context)
              ) {
                publish()
              }
            })
          )
        },
        once = TRUE
      )
    }
    publish_spatial_catalog <- function() {
      resources <- viewerSpatialGeometryCatalog()
      if (!length(resources)) {
        return()
      }
      spatial_names <- availableSpatial()
      spatial_defaults <- current_spatial_scatter_defaults()
      default_resource_name <- if (
        length(spatial_names) > 0L &&
          isTRUE(all.equal(
            as.numeric(spatial_defaults$percentage_cells_to_show),
            100
          )) &&
          spatial_names[[1L]] %in%
            vapply(
              resources,
              `[[`,
              character(1),
              "spatial_name"
            )
      ) {
        spatial_names[[1L]]
      } else {
        NULL
      }
      session$sendCustomMessage(
        "cell_view_resource_catalog",
        list(
          id = "spatial_projection",
          resources = unname(resources),
          default_resource_name = default_resource_name,
          dataset_context = loaded_context,
          dataset_identity = dataset_identity
        )
      )
    }
    publish_projection_catalog <- function(category_resources) {
      projection_resources <- viewerProjectionCatalog()
      if (!length(projection_resources)) {
        return()
      }
      session$sendCustomMessage(
        "cell_view_resource_catalog",
        list(
          id = "overview_projection",
          resources = unname(projection_resources),
          category_resources = unname(category_resources),
          dataset_context = loaded_context,
          dataset_identity = dataset_identity
        )
      )
    }
    if (identical(tab, "spatial")) {
      publish_spatial_catalog()
    } else {
      after_flush(publish_spatial_catalog)
    }
    if (identical(tab, "overview")) {
      publish_projection_catalog(list())
    }
    after_flush(function() {
      publish_projection_catalog(viewer_overview_category_resources())
    })
  })

  # list of available trajectories
  available_trajectories <- reactive({
    req(!is.null(data_set()))
    ## "method // name" for every trajectory of every method
    unlist(
      lapply(getMethodsForTrajectories(), function(method) {
        trajectories <- getNamesOfTrajectories(method)
        if (length(trajectories)) paste(method, "//", trajectories)
      }),
      use.names = FALSE
    )
  })

  # available genes
  list_of_genes <- reactive({
    req(data_set())
    getGeneNames()
  })

  ##--------------------------------------------------------------------------##
  ## Print message when session is closed due to inactivity.
  ##--------------------------------------------------------------------------##
  observeEvent(input$timeOut, {
    message(paste0("Session (", session$token, ") timed out at: ", Sys.time()))
    showModal(modalDialog(
      title = "Timeout",
      paste(
        "Session timeout due to",
        input$timeOut,
        "inactivity -",
        Sys.time()
      ),
      footer = NULL
    ))
    session$close()
  })

  ##--------------------------------------------------------------------------##
  ## Tabs.
  ##--------------------------------------------------------------------------##
  source(
    cerebro_root_path("viewer/module/group_filters/group_filters_widget.R"),
    local = TRUE
  )
  source(cerebro_root_path("viewer/load_data/server.R"), local = TRUE)
  ##--------------------------------------------------------------------------##
  ## Dynamic sidebar: show/hide conditional tabs based on dataset content.
  ##--------------------------------------------------------------------------##
  ## The pages the loaded data set has: those every data set has, and the
  ## conditional ones as toggleConditionalTab() finds them.
  viewer_page_available <- list2env(
    list(
      groups = TRUE,
      geneExpression = TRUE,
      color_management = TRUE,
      geneIdConversion = TRUE,
      about = TRUE
    ),
    parent = emptyenv()
  )
  toggleConditionalTab <- function(
    tab_name,
    check_fn,
    catalog_field = NULL,
    catalog_check = NULL,
    fallback_tab = "loadData"
  ) {
    item_id <- paste0("sidebar_item_", tab_name)
    show_reactive <- reactive({
      if (!is.null(catalog_check)) {
        result <- catalog_check(current_dataset_info())
        if (!is.null(result)) {
          return(isTRUE(result))
        }
        ## Uploads and the bundled example have no catalog entry. Keep
        ## navigation reachable until the full selected object is available,
        ## without loading it just to paint the lightweight Data info page.
        if (!isTRUE(dataset_load_requested())) return(TRUE)
      }
      if (!is.null(catalog_field)) {
        info <- current_dataset_info()
        catalog_value <- info[[catalog_field]]
        if (is.null(catalog_value) && is.list(info$capabilities)) {
          catalog_value <- info$capabilities[[catalog_field]]
        }
        if (is.logical(catalog_value) && length(catalog_value) == 1L) {
          return(isTRUE(catalog_value))
        }
      }
      req(data_set())
      result <- tryCatch(check_fn(), error = function(e) FALSE)
      if (is.logical(result)) {
        return(result)
      }
      length(result) > 0
    })
    observe({
      should_show <- show_reactive()
      viewer_page_available[[tab_name]] <- isTRUE(should_show)
      shinyjs::toggle(id = item_id, condition = should_show)
      if (
        !isTRUE(should_show) && identical(isolate(input[["sidebar"]]), tab_name)
      ) {
        updateTabItems(session, "sidebar", selected = fallback_tab)
        showNotification(
          if (identical(fallback_tab, "overview")) {
            "This dataset has a single view. Showing Projection."
          } else {
            "This page is unavailable for the selected dataset. Showing Data info."
          },
          id = "dataset-page-unavailable",
          duration = 6
        )
      }
      decision <- viewerInitialPageDecision(
        initial_tab,
        tab_name,
        should_show,
        isolate(initial_page_applied())
      )
      if (!is.null(decision)) {
        if (!isTRUE(should_show) && !identical(fallback_tab, "loadData")) {
          decision$selected <- fallback_tab
        }
        initial_page_applied(decision$applied)
        if (!is.null(decision$selected)) {
          session$sendCustomMessage(
            "cerebro_initial_page",
            list(selected = decision$selected)
          )
        }
      }
    })
  }

  toggleConditionalTab(
    "overview",
    function() length(availableProjections()) > 0L,
    catalog_check = viewerProjectionsAvailable
  )
  toggleConditionalTab(
    "coordinated_views",
    function() viewerLinkedViewsAvailable(object = data_set()),
    catalog_check = viewerLinkedViewsAvailable,
    fallback_tab = "overview"
  )
  toggleConditionalTab(
    "markerGenes",
    function() getMethodsForMarkerGenes(),
    catalog_field = "marker_genes"
  )
  toggleConditionalTab(
    "mostExpressedGenes",
    function() getGroupsWithMostExpressedGenes(),
    catalog_field = "most_expressed_genes"
  )
  toggleConditionalTab(
    "enrichedPathways",
    function() getMethodsForEnrichedPathways(),
    catalog_field = "enriched_pathways"
  )
  toggleConditionalTab(
    "extra_material",
    function() {
      length(getExtraMaterialCategories()) > 0L
    },
    catalog_field = "extra_material"
  )
  toggleConditionalTab(
    "immune_repertoire",
    function() {
      getImmuneRepertoireSummary()$available
    },
    catalog_field = "immune_repertoire"
  )
  toggleConditionalTab(
    "trajectory",
    ## Only supported methods should surface the tab; an unsupported
    ## method would otherwise render a blank tab instead of the empty state.
    function() {
      viewerSupportedTrajectoryMethods(
        getMethodsForTrajectories()
      )
    },
    catalog_field = "trajectory"
  )
  toggleConditionalTab(
    "spatial",
    function() availableSpatial(),
    catalog_field = "spatial"
  )
  ## Trekker single-cell spatial mapping: its own bespoke page (not the generic
  ## Spatial tab). Shown only when the loaded .crb carries a `trekker` slot.
  toggleConditionalTab(
    "trekker",
    function() {
      !is.null(data_set()$getTrekker())
    },
    catalog_field = "trekker"
  )
  toggleConditionalTab(
    "hla_tcr_motifs",
    ## Show only when the data set actually carries a TCR (TRA/TRB). HLA typing
    ## is NOT required — the motif network works without it, and the Data & QC
    ## tab is where a user would add HLA, so the page must be reachable first.
    ##
    ## The lightweight gate scans every sample; the older IR page helper stops
    ## after three and could hide a valid cohort whose TCR starts at sample four.
    function() {
      summary <- getImmuneRepertoireSummary()
      chains <- summary$chains
      if (length(chains)) {
        return(any(chains %in% c("TRA", "TRB")))
      }
      if (!summary$available || isTRUE(summary$exact_only)) {
        return(FALSE)
      }
      tryCatch(
        viewerHasTcrRepertoire(getImmuneRepertoire()),
        error = function(e) FALSE
      )
    },
    catalog_field = "tcr_repertoire"
  )

  source(
    cerebro_root_path("viewer/core/viewer_content_contract.R"),
    local = TRUE
  )
  ## Shared geometry/image helpers are needed by Linked views and asset routes;
  ## Spatial's controls and observers can wait until its page is requested.
  source(
    cerebro_root_path("viewer/spatial/func_spatial_helpers.R"),
    local = TRUE
  )
  ## Spatial and Gene expression share these colour scales, so they cannot
  ## depend on one page having been opened.
  source(cerebro_root_path("viewer/core/func_color_scale.R"), local = TRUE)
  ## The gene preview card of Gene expression and Linked views.
  source(cerebro_root_path("viewer/core/func_gene_preview.R"), local = TRUE)

  source(cerebro_root_path("viewer/core/cell_inspection.R"), local = TRUE)
  source(cerebro_root_path("viewer/core/split_by.R"), local = TRUE)

  deferred_viewer_server_files <- c(
    spatial = "spatial/server.R",
    overview = "overview/server.R",
    groups = "groups/server.R",
    geneExpression = "gene_expression/server.R",
    markerGenes = "marker_genes/server.R",
    geneIdConversion = "gene_id_conversion/server.R",
    color_management = "color_management/server.R",
    about = "about/server.R",
    mostExpressedGenes = "most_expressed_genes/server.R",
    enrichedPathways = "enriched_pathways/server.R",
    extra_material = "extra_material/server.R",
    immune_repertoire = "immune_repertoire/server.R",
    trajectory = "trajectory/server.R",
    trekker = "trekker/server.R",
    coordinated_views = "coordinated_views/server.R",
    hla_tcr_motifs = "hla_tcr_motifs/server.R"
  )
  server_scope <- environment()
  deferred_viewer_server_loaded <- new.env(parent = emptyenv())
  load_deferred_viewer_server <- function(server_file) {
    if (
      exists(
        server_file,
        envir = deferred_viewer_server_loaded,
        inherits = FALSE
      )
    ) {
      return(invisible(FALSE))
    }
    ## Marked before sourcing: a file that fails halfway has already registered
    ## some observers, and sourcing it again would register them a second time.
    assign(server_file, TRUE, envir = deferred_viewer_server_loaded)
    viewerSource(
      file.path(
        Cerebro.options[["cerebro_root"]],
        "viewer",
        server_file
      ),
      envir = server_scope
    )
    invisible(TRUE)
  }
  load_coordinated_views_server <- function() {
    load_deferred_viewer_server(
      deferred_viewer_server_files[["coordinated_views"]]
    )
  }
  observeEvent(
    input[["coordviews_visible"]],
    {
      if (isTRUE(input[["coordviews_visible"]])) {
        load_coordinated_views_server()
      }
    },
    ignoreInit = TRUE
  )
  ## Share requests from any page are answered by the Linked views server. The
  ## input ids are the ones coordviews-config.js sends and that server observes.
  observeEvent(
    list(
      input[["coordviews_config_request"]],
      input[["coordviews_config_upload_request"]]
    ),
    load_coordinated_views_server(),
    ignoreInit = TRUE
  )
  observeEvent(
    input[["sidebar"]],
    {
      server_file <- unname(deferred_viewer_server_files[input[["sidebar"]]])
      if (length(server_file) && !is.na(server_file)) {
        load_deferred_viewer_server(server_file)
      }
    },
    ignoreInit = FALSE
  )
  ## What keeps something for the next start waits for the sessions to be quiet
  ## (R/quiet_queue.R).
  if (exists(".viewerSessionActivity", mode = "function")) {
    session$onFlushed(function() .viewerSessionActivity(), once = FALSE)
  }

  ## Work a page would otherwise do when it is first opened, done while the
  ## visitor reads the first one: once this session has sent nothing for three
  ## seconds, one task per turn of the event loop, stopping as soon as the
  ## session is busy again (a click waits for one task at most), and going on
  ## at the next quiet moment.
  ## - the packages only some pages use (`.idle_packages`: plotly, Matrix, ...),
  ##   which launchCerebro() starts without; an App that attaches its packages
  ##   has none to load;
  ## - the checksums of the data set's Viewer Pack files, which a new process
  ##   computes for each file a page reads (they were hashed while Data info was
  ##   shown, the start page before the Projection);
  ## - the sorted gene list the gene selectors share (a locale sort of the
  ##   transcriptome, .viewer_sorted_gene_choices()), and the gene ID table
  ##   Gene ID conversion opens with;
  ## - the server code of the pages the data set has: sourced, its observers
  ##   made and run once, and compiled (the first session is not compiled while
  ##   it starts, see R/launchCerebro.R). The HLA & TCR motifs page only with a
  ##   Viewer Pack that has its first frame, which is then read too: without
  ##   one, its first view computes from the repertoire. The Immune repertoire
  ##   page reads the Pack's encoding of the repertoire, or, first of all, has
  ##   another R process encode it.
  ## The packages to load and, before each, the packages it imports that are
  ## not loaded yet, in the order loadNamespace() would load them: one task
  ## each. Loading plotly in one call held the session 0.35 to 1.2 s and a
  ## click made meanwhile waited for all of it; one package at a time, a click
  ## waits for one. Matrix only for a data set that keeps a sparse matrix in
  ## memory (an H5 file's rows are read as plain vectors).
  viewer_idle_packages <- function() {
    packages <- Cerebro.options[[".idle_packages"]]
    h5 <- tryCatch(
      identical(isolate(data_set())$expression_backend$type, "h5"),
      error = function(error) FALSE
    )
    if (isTRUE(h5)) {
      packages <- setdiff(packages, "Matrix")
    }
    viewer_package_load_order(packages)
  }
  ## The packages `package`'s NAMESPACE imports: those loadNamespace() loads
  ## with it. Not the DESCRIPTION's Depends and Imports, which also name
  ## packages only used through `pkg::` (DT, plotly, Matrix, colourpicker and
  ## shinycssloaders: 57 packages instead of 26, rmarkdown, knitr and stringi
  ## among them, which a Viewer session never loads).
  viewer_package_imports <- function(package) {
    cache <- get0(
      ".viewer_package_imports_cache",
      mode = "environment",
      inherits = TRUE
    )
    if (!is.null(cache) && exists(package, envir = cache, inherits = FALSE)) {
      return(get(package, envir = cache, inherits = FALSE))
    }
    imports <- viewer_package_imports_read(package)
    if (!is.null(cache)) {
      assign(package, imports, envir = cache)
    }
    imports
  }
  viewer_package_imports_read <- function(package) {
    path <- system.file(package = package)
    namespace <- tryCatch(
      parseNamespaceFile(basename(path), dirname(path), mustExist = FALSE),
      error = function(error) NULL,
      warning = function(warning) NULL
    )
    if (is.null(namespace)) {
      return(character())
    }
    unique(vapply(
      c(namespace$imports, namespace$importClasses, namespace$importMethods),
      function(import) as.character(import[[1L]]),
      ""
    ))
  }
  viewer_package_load_order <- function(packages) {
    base <- c(
      "R",
      "base",
      "compiler",
      "datasets",
      "grDevices",
      "graphics",
      "grid",
      "methods",
      "parallel",
      "splines",
      "stats",
      "stats4",
      "tcltk",
      "tools",
      "utils"
    )
    order <- character()
    visit <- function(package, path) {
      if (
        package %in%
          c(base, order, path) ||
          package %in% loadedNamespaces() ||
          !nzchar(system.file(package = package))
      ) {
        return(invisible(NULL))
      }
      for (import in viewer_package_imports(package)) {
        visit(import, c(path, package))
      }
      order <<- c(order, package)
      invisible(NULL)
    }
    for (package in packages) {
      visit(package, character())
    }
    order
  }
  viewer_idle_pack <- function() {
    signature <- tryCatch(
      viewerPackSourceSignature(isolate(viewer_dataset_request())$target),
      error = function(error) NULL
    )
    pack <- if (!is.null(signature)) {
      .viewer_pack_process_cache[[signature$key]]$descriptor
    }
    if (is.list(pack)) pack
  }
  viewer_idle_pack_assets <- function() {
    pack <- viewer_idle_pack()
    if (is.list(pack)) file.path(pack$path, pack$manifest$assets$path)
  }
  ## The Immune repertoire page reads the repertoire as soon as it is loaded:
  ## from the Viewer Pack's integer encoding (0.1 s for 1.46 million cells), or,
  ## without a Pack or with one built before that encoding, by encoding it
  ## (immune_repertoire/data.R).
  viewer_idle_immune_fast <- function() {
    pack <- viewer_idle_pack()
    is.list(pack) &&
      length(pack$manifest$immune_receptors) > 0L &&
      exists(".viewerPackImmuneOutdated", mode = "function") &&
      isFALSE(tryCatch(
        .viewerPackImmuneOutdated(pack$manifest),
        error = function(error) NA
      ))
  }
  ## The HLA & TCR motifs page's code only makes observers that wait for the
  ## page to be shown. Its first view is drawn from the Viewer Pack's first
  ## frame of the chain it opens on (hla_tcr/TRB.first.v3.qs2, 1 MB for 1.46
  ## million cells), or, without a valid one, built from the repertoire (motif
  ## graph, segments): prepared only in the first case.
  viewer_idle_hla_fast <- function() {
    pack <- viewer_idle_pack()
    chains <- intersect(
      as.character(pack$manifest$hla_chains),
      c("TRA", "TRB")
    )
    if (!length(chains)) {
      return(FALSE)
    }
    chain <- if ("TRB" %in% chains) "TRB" else chains[[1L]]
    path <- viewerPackHlaFirstFramePath(pack, chain)
    !is.null(path) &&
      !is.null(tryCatch(
        viewerPackVerifiedAsset(pack, path),
        error = function(error) NULL
      ))
  }
  viewer_prewarm_pages <- c(
    "groups",
    "geneExpression",
    "coordinated_views",
    "trajectory",
    "color_management",
    "geneIdConversion",
    "about",
    "markerGenes",
    "mostExpressedGenes",
    "enrichedPathways",
    "extra_material",
    "spatial",
    "trekker"
  )
  viewer_idle_tasks <- function() {
    tasks <- list()
    for (path in viewer_idle_pack_assets()) {
      tasks[[path]] <- local({
        path <- path
        function() .viewerFileMd5(path)
      })
    }
    ## Only once the data set is loaded: before, a page cannot know what it
    ## shows, and its sidebar item may still be hidden.
    if (isTRUE(viewer_dataset_ready)) {
      tasks[["gene ID table"]] <- function() viewerGeneIdTable("mouse")
      tasks[[paste("sort genes", session$token)]] <- function() {
        genes <- isolate(getGeneNames())
        if (length(genes)) {
          sorted <- .viewer_sorted_gene_choices(list(genes), function() {
            sort(genes)
          })
          .viewer_gene_choices_json(list(sorted), function() {
            enc2utf8(as.character(jsonlite::toJSON(as.character(sorted))))
          })
        }
      }
      ## A repertoire without the Pack's encoding is encoded by another R
      ## process (immune_repertoire/data.R) in 10 s and more: started first,
      ## so that it is done by the time it is looked at.
      immune_first <- !viewer_idle_immune_fast()
      pages <- if (immune_first) {
        c("immune_repertoire", viewer_prewarm_pages)
      } else {
        c(viewer_prewarm_pages, "immune_repertoire")
      }
      hla_fast <- viewer_idle_hla_fast()
      if (hla_fast) {
        pages <- c(pages, "hla_tcr_motifs")
      }
      ## The Projection first of all, behind Data info (the start page): its
      ## code sends the page's first frame, which the browser keeps until the
      ## page is first shown (overview/event_projection_update_plot.R).
      pages <- c("overview", pages)
      encoding_task <- paste("immune encoding", session$token)
      encoding <- function() {
        encoded <- server_scope$ir_encoded
        if (is.function(encoded)) {
          isolate(encoded())
        }
      }
      for (page in pages) {
        server_file <- deferred_viewer_server_files[[page]]
        if (
          !isTRUE(viewer_page_available[[page]]) ||
            exists(server_file, envir = deferred_viewer_server_loaded)
        ) {
          next
        }
        tasks[[paste("page", session$token, page)]] <- local({
          server_file <- server_file
          function() load_deferred_viewer_server(server_file)
        })
        if (identical(page, "immune_repertoire")) {
          tasks[[encoding_task]] <- encoding
        }
      }
      ## The repertoire's encoding: read from the Pack (0.08 s for 1.46 million
      ## cells) by the first plot of the Immune repertoire page, or started.
      if (
        isTRUE(viewer_page_available[["immune_repertoire"]]) &&
          is.null(tasks[[encoding_task]])
      ) {
        tasks[[encoding_task]] <- encoding
      }
      ## The motifs page's first frame, read from the Pack and kept in the
      ## session's cache (hla_first_frame(), hla_tcr_motifs/data.R), which its
      ## first view reads. After the page's own task, which defines it.
      if (hla_fast && isTRUE(viewer_page_available[["hla_tcr_motifs"]])) {
        tasks[[paste("hla first frame", session$token)]] <- function() {
          first <- server_scope$hla_first_frame
          if (is.function(first)) {
            isolate(first())
          }
        }
      }
    }
    ## The packages last, after the pages' own work: a page opened early finds
    ## its code loaded, and a package is loaded when its first output renders
    ## (viewerLazyRender()) if the visitor gets there first.
    for (package in viewer_idle_packages()) {
      tasks[[paste("load package", package)]] <- local({
        package <- package
        function() loadNamespace(package)
      })
    }
    ## The first loading spinner of a process costs 0.05 s to build (its CSS),
    ## every later one 2 ms: the Immune repertoire page draws several.
    tasks[["first spinner"]] <- function() {
      if ("shinycssloaders" %in% loadedNamespaces()) {
        shinycssloaders::withSpinner(shiny::div())
      }
    }
    tasks
  }
  ## Quiet means no input from the browser: a click, or a page asking for its
  ## next frame. A task's own output (a page's code renders what it shows
  ## anyway) does not end it.
  viewer_idle_quiet <- FALSE
  viewer_idle_cancel <- function() NULL
  viewer_idle_run <- function() {
    if (session$isClosed()) {
      return()
    }
    tasks <- viewer_idle_tasks()
    ## done once per process (viewerIdleRun())
    tasks <- tasks[!names(tasks) %in% ls(.viewer_idle_done, all.names = TRUE)]
    if (!length(tasks)) {
      return()
    }
    ## In the session's domain, as when a page is opened: the observers and
    ## outputs a page's code makes belong to the session (they end with it, and
    ## a cache bound to the session finds it), not to the later() callback.
    tasks <- lapply(tasks, function(task) {
      function() shiny::withReactiveDomain(session, task())
    })
    viewer_idle_quiet <<- TRUE
    viewerIdleRun(
      tasks,
      function() {
        !session$isClosed() && viewer_idle_quiet
      },
      ## a page that became available meanwhile is in the next list
      done = function() {
        if (viewer_idle_quiet) {
          viewer_idle_cancel <<- later::later(viewer_idle_run, 0.05)
        }
      }
    )
  }
  viewer_idle_delay <- function(initial = FALSE) {
    default <- if (isTRUE(initial)) 1.2 else 2.0
    val <- suppressWarnings(as.numeric(getOption(
      if (isTRUE(initial)) {
        "cerebro.idle_initial_delay"
      } else {
        "cerebro.idle_delay"
      },
      default
    )))
    if (length(val) != 1L || !is.finite(val) || val < 0.05) default else val
  }
  viewer_idle_activity <- function(initial = FALSE) {
    viewer_idle_quiet <<- FALSE
    viewer_idle_cancel()
    viewer_idle_cancel <<- later::later(
      viewer_idle_run,
      viewer_idle_delay(initial)
    )
    invisible(NULL)
  }
  session$onFlushed(
    function() viewer_idle_activity(initial = TRUE),
    once = TRUE
  )
  session$onInputReceived(function(...) viewer_idle_activity(initial = FALSE))
  session$onSessionEnded(function() viewer_idle_cancel())
  ## Count the open sessions; the last one to end empties the process memos.
  .viewer_open_sessions$n <- .viewer_open_sessions$n + 1L
  session$onSessionEnded(function() {
    .viewer_open_sessions$n <- max(0L, .viewer_open_sessions$n - 1L)
    if (.viewer_open_sessions$n == 0L) {
      viewerProcessMemoClear()
    }
  })

  ##--------------------------------------------------------------------------##
  ## Export reactive values for testing (shinytest2).
  ##--------------------------------------------------------------------------##
  exportTestValues(
    ## the pages whose server code is loaded (opened, or prepared while quiet)
    loaded_pages = sort(ls(deferred_viewer_server_loaded)),
    overview_cells_to_show = {
      load_deferred_viewer_server("overview/server.R")
      if (is.null(data_set())) {
        NULL
      } else {
        overview_projection_cells_to_show()
      }
    },
    expression_levels = {
      load_deferred_viewer_server("gene_expression/server.R")
      if (is.null(data_set())) {
        NULL
      } else {
        expression_projection_expression_levels()
      }
    },
    ## Lazy-load regression guard: app startup must NOT load scRepertoire. Its
    ## ~90-package tree is exactly what deferred loading avoids, so if this is
    ## TRUE at startup the settings/tab gates have regressed into eager loading.
    ## Only a real repertoire plot render should pull scRepertoire in.
    scRepertoire_loaded = "scRepertoire" %in% loadedNamespaces(),
    ## Representative heavy deps unique to the scRepertoire tree (immApex / iNEXT
    ## are pulled in by nothing else). A prewarm-like implementation would load
    ## these too, so asserting they stay absent — with a delayed re-check in the
    ## test, past the former 1s prewarm timer — catches a deferred loader that
    ## was merely sampled before its callback ran.
    ir_heavy_deps_loaded = any(
      c("scRepertoire", "immApex", "iNEXT") %in% loadedNamespaces()
    )
  )
}

## server() runs compiled from its first session. The installed package holds
## its byte code (R/viewer_bytecode.R): compiling it here took 0.4-0.6 s of
## every process start. A bundled App or a source checkout has none and pays
## the compilation at process startup, before accepting a login. Either way
## this handles code only; it creates no session and reads no dataset.
.viewer_server_bytecode <- .viewerBytecode(
  cerebro_root_path("viewer/shiny_server.R")
)
.viewer_server_index <- match("server", .viewer_server_bytecode$names)
## Where the package is loaded from source (pkgload: the tests), the compiler
## cannot place the names the lazy imports bind (R/lazy_imports.R), and the
## server stays as it is; an installed package has its byte code already.
if (is.na(.viewer_server_index)) {
  ## Not where the server code is loaded while a visitor waits for it
  ## (staged_start.R): compiling takes 0.9 s, and server() runs once per
  ## session.
  if (
    !inherits(get0("viewer_start", inherits = TRUE), "cerebro_staged_start")
  ) {
    server <- tryCatch(compiler::cmpfun(server), error = function(error) server)
  }
} else {
  ## The compiled `server <- function(...)` of this file, evaluated where the
  ## file is: the same closure, with a compiled body.
  eval(.viewer_server_bytecode$code[[.viewer_server_index]], environment())
}
rm(.viewer_server_bytecode, .viewer_server_index)
