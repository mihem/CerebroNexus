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
##                       Spatial 1-sec: xenium-prime
##                       Visium multi:  dlpfc, mouse_brain, breast, prostate
##   --stage=STAGE       Stop after preparing stage: source | builder | viewer
##                       (omitting --stage prepares viewer/ and launches the app)
##   --app=APP           App to launch: viewer (default) | builder
##                       (--app=builder prepares builder/ and opens Builder UI)
##   --backend=BACKEND   Viewer expression backend: h5 | embedded
##                       (default: h5 for large demos, embedded for Visium)
##   --data-dir=PATH     Root data directory, REQUIRED (or set CEREBRO_DATA_DIR);
##                       there is no default, the data is up to ~160 GB
##   --force             Force rebuild of the requested stage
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
    data_dir = NULL,
    force = FALSE,
    list_only = FALSE,
    help_only = FALSE
  )
  for (arg in args) {
    if (arg %in% c("-h", "--help")) {
      opts$help_only <- TRUE
    } else if (identical(arg, "--list")) {
      opts$list_only <- TRUE
    } else if (identical(arg, "--force")) {
      opts$force <- TRUE
    } else if (identical(arg, "--prepare-only")) {
      opts$stage <- "viewer"
    } else if (identical(arg, "--builder")) {
      opts$stage <- "builder"
    } else if (startsWith(arg, "--data=")) {
      opts$data <- strsplit(sub("^--data=", "", arg), ",", fixed = TRUE)[[1L]]
      opts$data <- opts$data[nzchar(opts$data)]
    } else if (startsWith(arg, "--stage=")) {
      opts$stage <- sub("^--stage=", "", arg)
    } else if (startsWith(arg, "--app=")) {
      opts$app <- sub("^--app=", "", arg)
    } else if (startsWith(arg, "--backend=")) {
      opts$backend <- sub("^--backend=", "", arg)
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
    if (!opts$app %in% c("viewer", "builder")) {
      stop("--app must be one of: viewer, builder.", call. = FALSE)
    }
    if (!is.null(opts$backend) && !opts$backend %in% c("h5", "embedded")) {
      stop("--backend must be one of: h5, embedded.", call. = FALSE)
    }
  }
  opts
}

repo_root <- .run_demo_repo_root()
demos_dir <- file.path(repo_root, "data-raw", "external")
source(file.path(demos_dir, "helpers.R"), local = TRUE)
source(file.path(demos_dir, "registry.R"), local = TRUE)
registry <- demo_registry()
opts <- .run_demo_parse_args(commandArgs(trailingOnly = TRUE), names(registry))

if (opts$help_only) {
  cat(
    "Usage: Rscript run-demo.R [options]\n\n",
    "Options:\n",
    "  --data=IDS          Comma-separated demo IDs (default: 1m)\n",
    "  --stage=STAGE       Stop after stage: source | builder | viewer\n",
    "  --app=APP           App to launch: viewer (default) | builder\n",
    "  --backend=BACKEND   Viewer backend: h5 | embedded\n",
    "  --data-dir=PATH     Root data directory, required (or set CEREBRO_DATA_DIR); no default\n",
    "  --force             Force rebuild of the requested stage\n",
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
  source(file.path(demos_dir, "datasets", sc), local = TRUE)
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

for (id in opts$data) {
  entry <- registry[[id]]
  if (identical(target_stage, "source")) {
    out <- entry$download(data_dir = opts$data_dir, overwrite = opts$force)
    message("[", id, "] source:  ", paste(out, collapse = ", "))
  } else if (identical(target_stage, "builder")) {
    out <- entry$builder(data_dir = opts$data_dir, overwrite = opts$force)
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
      overwrite = opts$force
    )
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

## Launch requested app unless --stage was given
if (is.null(opts$stage)) {
  port <- tryCatch(
    httpuv::randomPort(min = 7451L, max = 7451L, n = 1L),
    error = function(e) httpuv::randomPort()
  )
  if (identical(opts$app, "builder")) {
    message(sprintf(
      "Opening CerebroNexus Builder at http://127.0.0.1:%d",
      port
    ))
    CerebroNexus::launchCerebroBuilder(port = port, launch.browser = TRUE)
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
