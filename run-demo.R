#!/usr/bin/env Rscript

## Unified CerebroNexus demo data & app launcher.
##
## Usage:
##   Rscript run-demo.R [options]
##
## Options:
##   --data=IDS          Comma-separated demo IDs (default: 1m)
##                       Single-cell:   1m, ren, tcell
##                       Spatial multi: cosmx, allen, eae, ms
##                       Spatial 1-sec: xenium-prime, slide-tags-melanoma
##                       Visium multi:  dlpfc, mouse_brain, breast, prostate
##   --stage=STAGE       Stop after preparing stage: source | builder | viewer
##                       (omitting --stage prepares viewer/ and launches the app)
##   --app=APP           App to launch: viewer (default) | builder
##                       (--app=builder prepares builder/ and opens Builder UI)
##   --backend=BACKEND   Viewer expression backend: h5 | embedded
##                       (default: h5 for large demos, embedded for Visium)
##   --pictures=WHERE    Tissue pictures of the spatial demos: default | embedded
##                       | external. embedded keeps them inside the CRB;
##                       external moves them to files beside it, in
##                       <name>.pictures/, passed on as spatial_images (the CRB
##                       is smaller); default is each demo's own choice (small
##                       ones embedded, the rest external). external also
##                       converts data already prepared
##   --data-dir=PATH     Root data directory, REQUIRED (or set CEREBRO_DATA_DIR);
##                       there is no default, the data is up to ~160 GB
##   --export-app=DIR    Prepare viewer/ for the chosen demos, then write one
##                       standalone Viewer app into DIR (all chosen demos in one
##                       app) and exit. Copy DIR anywhere; start it with
##                       shiny::runApp("DIR"). Needs --data-dir like any run
##   --force             Force rebuild of the requested stage (with
##                       --export-app: also replace an existing DIR)
##   --prepare-only      Alias for --stage=viewer
##   --list              List available demos and exit

.run_demo_repo_root <- function() {
  script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(script_arg)) {
    script <- normalizePath(
      sub("^--file=", "", script_arg[[1L]]),
      mustWork = TRUE
    )
    normalizePath(dirname(script), mustWork = TRUE)
  } else {
    normalizePath(".", mustWork = TRUE)
  }
}

.run_demo_parse_args <- function(args, valid_ids) {
  opts <- list(
    data = "1m",
    stage = NULL,
    app = "viewer",
    backend = NULL,
    pictures = "default",
    data_dir = NULL,
    export_app = NULL,
    force = FALSE,
    check_immune = FALSE,
    list_only = FALSE,
    help_only = FALSE
  )
  for (arg in args) {
    if (arg %in% c("-h", "--help")) {
      opts$help_only <- TRUE
    } else if (identical(arg, "--check-immune")) {
      opts$check_immune <- TRUE
    } else if (identical(arg, "--list")) {
      opts$list_only <- TRUE
    } else if (identical(arg, "--force")) {
      opts$force <- TRUE
    } else if (identical(arg, "--prepare-only")) {
      opts$stage <- "viewer"
    } else if (startsWith(arg, "--data=")) {
      opts$data <- strsplit(sub("^--data=", "", arg), ",", fixed = TRUE)[[1L]]
      opts$data <- opts$data[nzchar(opts$data)]
    } else if (startsWith(arg, "--stage=")) {
      opts$stage <- sub("^--stage=", "", arg)
    } else if (startsWith(arg, "--app=")) {
      opts$app <- sub("^--app=", "", arg)
    } else if (startsWith(arg, "--backend=")) {
      opts$backend <- sub("^--backend=", "", arg)
    } else if (startsWith(arg, "--pictures=")) {
      opts$pictures <- sub("^--pictures=", "", arg)
    } else if (startsWith(arg, "--export-app=")) {
      opts$export_app <- sub("^--export-app=", "", arg)
    } else if (startsWith(arg, "--data-dir=")) {
      opts$data_dir <- sub("^--data-dir=", "", arg)
    } else {
      stop(
        "Unknown option: ",
        arg,
        "\nRun with --list to see available demos.",
        call. = FALSE
      )
    }
  }
  if (!opts$list_only && !opts$help_only) {
    if (!length(opts$data) || !all(opts$data %in% valid_ids)) {
      bad <- setdiff(opts$data, valid_ids)
      stop(
        "Unknown demo(s): ",
        paste(bad, collapse = ", "),
        "\nValid IDs: ",
        paste(valid_ids, collapse = ", "),
        call. = FALSE
      )
    }
    if (
      !is.null(opts$stage) && !opts$stage %in% c("source", "builder", "viewer")
    ) {
      stop("--stage must be one of: source, builder, viewer.", call. = FALSE)
    }
    if (!is.null(opts$export_app)) {
      if (!nzchar(opts$export_app)) {
        stop("--export-app needs a directory.", call. = FALSE)
      }
      if (!is.null(opts$stage) || !identical(opts$app, "viewer")) {
        stop(
          "--export-app cannot be combined with --stage or --app=builder.",
          call. = FALSE
        )
      }
    }
    if (!opts$app %in% c("viewer", "builder")) {
      stop("--app must be one of: viewer, builder.", call. = FALSE)
    }
    if (!is.null(opts$backend) && !opts$backend %in% c("h5", "embedded")) {
      stop("--backend must be one of: h5, embedded.", call. = FALSE)
    }
    if (!opts$pictures %in% c("default", "embedded", "external")) {
      stop(
        "--pictures must be one of: default, embedded, external.",
        call. = FALSE
      )
    }
  }
  opts
}

repo_root <- .run_demo_repo_root()
demos_dir <- file.path(repo_root, "data-raw", "external")
source(file.path(demos_dir, "helpers.R"), local = TRUE, encoding = "UTF-8")
source(file.path(demos_dir, "registry.R"), local = TRUE, encoding = "UTF-8")
registry <- demo_registry()
opts <- .run_demo_parse_args(commandArgs(trailingOnly = TRUE), names(registry))
if (opts$check_immune && !opts$help_only && !opts$list_only) {
  if (
    any(
      !grepl(
        "^--(check-immune$|force$|data-dir=)",
        commandArgs(trailingOnly = TRUE)
      )
    )
  ) {
    stop("--check-immune accepts only --data-dir and --force")
  }
  source(
    file.path(demos_dir, "immune_checks.R"),
    local = TRUE,
    encoding = "UTF-8"
  )
  check_immune_inputs(demo_data_dir(opts$data_dir), demos_dir, opts$force)
  quit(status = 0L)
}

if (opts$help_only) {
  cat(
    "Usage: Rscript run-demo.R [options]\n\n",
    "Options:\n",
    "  --check-immune      Download and verify immune input reference data only\n",
    "  --data=IDS          Comma-separated demo IDs (default: 1m)\n",
    "  --stage=STAGE       Stop after stage: source | builder | viewer\n",
    "  --app=APP           App to launch: viewer (default) | builder\n",
    "  --backend=BACKEND   Viewer backend: h5 | embedded\n",
    "  --pictures=WHERE    Tissue pictures: default (per demo) | embedded | external (files beside the CRB)\n",
    "  --data-dir=PATH     Root data directory, required (or set CEREBRO_DATA_DIR); no default\n",
    "  --export-app=DIR    Write one standalone Viewer app for the chosen demos into DIR\n",
    "  --force             Force rebuild of the requested stage (or replace DIR)\n",
    "  --prepare-only      Alias for --stage=viewer\n",
    "  --list              List available demos and exit\n",
    "  -h, --help          Show this help and exit\n\n",
    "Full guide: data-raw/external/README.md\n",
    sep = ""
  )
  quit(status = 0L)
}

if (opts$list_only) {
  root <- tryCatch(demo_data_dir(opts$data_dir), error = function(e) "not set")
  cat("Available demos (data root: ", root, "):\n", sep = "")
  for (entry in registry) {
    cat(sprintf(
      "  %-13s [%-14s] backends: %-12s %s\n",
      entry$id,
      entry$category,
      paste(entry$backends, collapse = ","),
      entry$label
    ))
  }
  quit(status = 0L)
}

## Exporting an app: the app folder must be free. The working data goes where
## the user says, like any other run
export_dir <- NULL
if (!is.null(opts$export_app)) {
  export_dir <- sub(
    "/+$",
    "",
    gsub("\\", "/", path.expand(opts$export_app), fixed = TRUE)
  )
  if (
    dir.exists(export_dir) &&
      length(list.files(export_dir, all.files = TRUE, no.. = TRUE)) &&
      !opts$force
  ) {
    stop(
      "The app folder already exists and is not empty: ",
      export_dir,
      "\nChoose another folder, or add --force to replace it.",
      call. = FALSE
    )
  }
}

## Stop before loading the package if the user did not say where the data goes
demo_data_dir(opts$data_dir)

if (!requireNamespace("pkgload", quietly = TRUE)) {
  stop("Install pkgload first: install.packages('pkgload')", call. = FALSE)
}
pkgload::load_all(repo_root, export_all = FALSE, quiet = TRUE, helpers = FALSE)
message("CerebroNexus checkout: ", repo_root)
message("Demo data root:        ", demo_data_dir(opts$data_dir))

## Source only the dataset scripts needed for this run
needed_scripts <- unique(vapply(
  opts$data,
  function(id) registry[[id]]$script,
  character(1)
))
for (sc in needed_scripts) {
  source(file.path(demos_dir, "datasets", sc), local = TRUE, encoding = "UTF-8")
}

## Clear all demo viewer env vars first so only selected demos appear in Viewer
for (entry in registry) {
  Sys.unsetenv(entry$viewer_env)
}

target_stage <- if (!is.null(opts$stage)) {
  opts$stage
} else if (identical(opts$app, "builder")) {
  "builder"
} else {
  "viewer"
}

## Exporting an app never rebuilds data (it can be tens of GB); --force then
## only replaces the app folder
rebuild <- opts$force && is.null(export_dir)
viewer_crbs <- character()

for (id in opts$data) {
  entry <- registry[[id]]
  if (identical(target_stage, "source")) {
    out <- entry$download(data_dir = opts$data_dir, overwrite = rebuild)
    message("[", id, "] source:  ", paste(out, collapse = ", "))
  } else if (identical(target_stage, "builder")) {
    out <- entry$builder(data_dir = opts$data_dir, overwrite = rebuild)
    message(
      "[",
      id,
      "] builder: ",
      normalizePath(out, winslash = "/", mustWork = FALSE)
    )
  } else {
    backend <- opts$backend %||% entry$default_backend
    crb <- entry$viewer(
      data_dir = opts$data_dir,
      backend = backend,
      overwrite = rebuild
    )
    demo_warn_stale_viewer(crb, paste0("[", id, "]"))
    ## Only demos with tissue pictures have a `pictures` default
    where <- if (identical(opts$pictures, "default")) {
      entry$pictures
    } else if (!is.null(entry$pictures)) {
      opts$pictures
    }
    if (identical(where, "external")) {
      moved <- demo_externalize_pictures(crb)
      if (moved) {
        message("[", id, "] pictures: ", moved, " moved out of the CRB")
      }
    } else if (identical(where, "embedded")) {
      back <- demo_embed_pictures(crb)
      if (back) {
        message("[", id, "] pictures: ", back, " put back into the CRB")
      }
    }
    viewer_crbs[[id]] <- normalizePath(crb, winslash = "/", mustWork = TRUE)
    do.call(
      Sys.setenv,
      stats::setNames(
        list(normalizePath(crb, mustWork = TRUE)),
        entry$viewer_env
      )
    )
    message("[", id, "] viewer:  ", normalizePath(crb, winslash = "/"))
  }
}

## Export one standalone Viewer app holding every chosen demo
if (!is.null(export_dir)) {
  ids <- opts$data
  pick <- function(field, default) {
    stats::setNames(
      vapply(
        ids,
        function(id) as.numeric(registry[[id]][[field]] %||% default),
        numeric(1)
      ),
      ids
    )
  }
  ## Pictures kept beside a CRB (--pictures=external) travel into the app
  pictures <- lapply(viewer_crbs[ids], demo_pictures_manifest, absolute = TRUE)
  pictures <- pictures[lengths(pictures) > 0L]
  message("Exporting a standalone Viewer app -> ", export_dir)
  CerebroNexus::createShinyApp(
    cerebro_data = viewer_crbs[ids],
    spatial_images = if (length(pictures)) pictures,
    dataset_labels = stats::setNames(
      vapply(ids, function(id) registry[[id]]$label, character(1)),
      ids
    ),
    result_dir = export_dir,
    launch_browser = FALSE,
    point_size = pick("point_size", 4),
    point_opacity = pick("point_opacity", 1),
    overwrite = TRUE
  )
  files <- list.files(
    export_dir,
    recursive = TRUE,
    full.names = TRUE,
    all.files = TRUE
  )
  message(sprintf(
    "Done: %d demo(s), %.2f GB. Start it with:
  Rscript -e \"shiny::runApp('%s')\"
Or copy the folder to another machine that has CerebroNexus installed.",
    length(ids),
    sum(file.size(files), na.rm = TRUE) / 1e9,
    export_dir
  ))
}

## Launch requested app unless --stage was given or an app was exported
if (is.null(opts$stage) && is.null(export_dir)) {
  port <- tryCatch(
    httpuv::randomPort(min = 7451L, max = 7451L, n = 1L),
    error = function(e) httpuv::randomPort()
  )
  if (identical(opts$app, "builder")) {
    message(sprintf(
      "Opening CerebroNexus Builder at http://127.0.0.1:%d",
      port
    ))
    CerebroNexus::launchCerebroBuilder(port = port, launch_browser = TRUE)
  } else {
    message(sprintf("Opening CerebroNexus Viewer at http://127.0.0.1:%d", port))
    shiny::runApp(
      file.path(repo_root, "inst"),
      host = "127.0.0.1",
      port = port,
      launch.browser = TRUE
    )
  }
}
