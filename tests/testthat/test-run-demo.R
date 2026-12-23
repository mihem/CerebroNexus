run_demo <- function(options, scope = new.env(parent = globalenv())) {
  launcher <- testthat::test_path("..", "..", "run-demo.R")
  testthat::skip_if_not(file.exists(launcher), "repository-only launcher")
  scope$commandArgs <- function(trailingOnly) {
    if (trailingOnly) options else paste0("--file=", normalizePath(launcher))
  }
  sys.source(launcher, scope)
}

test_that("run-demo prepares selected demos and launches Viewer or Builder", {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  helpers_path <- file.path(root, "data-raw", "external", "helpers.R")
  registry_path <- file.path(root, "data-raw", "external", "registry.R")
  testthat::skip_if_not(
    file.exists(helpers_path) && file.exists(registry_path),
    "repository-only launcher"
  )
  reg_env <- new.env(parent = globalenv())
  sys.source(helpers_path, reg_env)
  sys.source(registry_path, reg_env)
  reg <- reg_env$demo_registry()

  env_vars <- vapply(reg, function(x) x$viewer_env, character(1))
  withr::local_envvar(stats::setNames(rep(NA, length(env_vars)), env_vars))
  ## The data directory has no default; the user has to name one
  withr::local_envvar(c(
    CEREBRO_DATA_DIR = tempfile("demo-data-"),
    CEREBRO_LARGE_CACHE = NA
  ))

  fake_crbs <- stats::setNames(
    tempfile(paste0(names(reg), "-"), fileext = ".crb"),
    names(reg)
  )
  file.create(fake_crbs)
  withr::defer(unlink(fake_crbs))

  loaded <- NULL
  launched_viewer <- NULL
  launched_builder <- NULL
  testthat::local_mocked_bindings(
    load_all = function(path, ...) loaded <<- path,
    .package = "pkgload"
  )
  testthat::local_mocked_bindings(
    randomPort = function(...) 18765L,
    .package = "httpuv"
  )
  testthat::local_mocked_bindings(
    runApp = function(appDir, host, port, launch.browser) {
      launched_viewer <<- list(appDir = appDir, host = host, port = port)
    },
    .package = "shiny"
  )
  exported <- NULL
  testthat::local_mocked_bindings(
    createShinyApp = function(...) exported <<- list(...),
    .package = "CerebroNexus"
  )
  testthat::local_mocked_bindings(
    launchCerebroBuilder = function(port, launch_browser) {
      launched_builder <<- list(port = port, launch_browser = launch_browser)
    },
    .package = "CerebroNexus"
  )

  make_scope <- function(calls) {
    scope <- new.env(parent = globalenv())
    orig_source <- base::source
    scope$source <- function(file, local = FALSE, ...) {
      if (endsWith(file, "helpers.R") || endsWith(file, "registry.R")) {
        orig_source(file, local = scope)
        ## The fake CRBs are empty files: only record where pictures go
        scope$demo_externalize_pictures <- function(crb_path) {
          calls$pictures <- c(calls$pictures, "external")
          0L
        }
        scope$demo_embed_pictures <- function(crb_path) {
          calls$pictures <- c(calls$pictures, "embedded")
          0L
        }
      } else {
        scope$download_1m <- function(data_dir = NULL, overwrite = FALSE) {
          calls$log <<- c(calls$log, "download:1m")
          "src_1m"
        }
        scope$prepare_builder_1m <- function(
          data_dir = NULL,
          overwrite = FALSE
        ) {
          calls$log <<- c(calls$log, "builder:1m")
          "bld_1m"
        }
        scope$prepare_viewer_1m <- function(
          data_dir = NULL,
          backend = "h5",
          overwrite = FALSE
        ) {
          calls$log <<- c(calls$log, paste0("viewer:1m:", backend))
          fake_crbs[["1m"]]
        }
        scope$download_visium <- function(
          id,
          data_dir = NULL,
          overwrite = FALSE
        ) {
          calls$log <<- c(calls$log, paste0("download:", id))
          paste0("src_", id)
        }
        scope$prepare_builder_visium <- function(
          id,
          data_dir = NULL,
          overwrite = FALSE
        ) {
          calls$log <<- c(calls$log, paste0("builder:", id))
          paste0("bld_", id)
        }
        scope$prepare_viewer_visium <- function(
          id,
          data_dir = NULL,
          backend = "embedded",
          overwrite = FALSE
        ) {
          calls$log <<- c(calls$log, paste0("viewer:", id, ":", backend))
          calls$data_dir <<- data_dir
          calls$overwrite <<- overwrite
          fake_crbs[[id]]
        }
      }
    }
    scope
  }

  ## 1. Default run prepares 1m viewer (h5) and launches Viewer
  calls <- new.env(parent = emptyenv())
  calls$log <- character()
  run_demo(character(), make_scope(calls))
  expect_identical(loaded, root)
  expect_identical(calls$log, "viewer:1m:h5")
  expect_identical(
    Sys.getenv("CEREBRO_1M_DEMO_CRB"),
    normalizePath(fake_crbs[["1m"]])
  )
  expect_false(is.null(launched_viewer))
  expect_identical(launched_viewer$port, 18765L)

  ## 2. --stage=builder stops without launching any app
  launched_viewer <- NULL
  launched_builder <- NULL
  calls$log <- character()
  run_demo(c("--data=dlpfc", "--stage=builder"), make_scope(calls))
  expect_identical(calls$log, "builder:dlpfc")
  expect_null(launched_viewer)
  expect_null(launched_builder)

  ## 3. --app=builder prepares builder/ and launches Builder UI
  calls$log <- character()
  run_demo(c("--data=dlpfc", "--app=builder"), make_scope(calls))
  expect_identical(calls$log, "builder:dlpfc")
  expect_null(launched_viewer)
  expect_false(is.null(launched_builder))
  expect_identical(launched_builder$port, 18765L)
  expect_true(launched_builder$launch_browser)

  ## 4. --stage=source only downloads
  calls$log <- character()
  run_demo(c("--data=1m,dlpfc", "--stage=source"), make_scope(calls))
  expect_identical(calls$log, c("download:1m", "download:dlpfc"))

  ## 5. Invalid options fail clearly
  expect_error(run_demo("--data=nope", make_scope(calls)), "Unknown demo")
  expect_error(
    run_demo("--stage=invalid", make_scope(calls)),
    "--stage must be"
  )
  expect_error(run_demo("--bogus", make_scope(calls)), "Unknown option")
  ## --stage=builder is the one way to ask for the Builder stage
  expect_error(run_demo("--builder", make_scope(calls)), "Unknown option")

  ## 6. No --data-dir and no environment variable: stop before doing anything
  withr::local_envvar(c(CEREBRO_DATA_DIR = NA, CEREBRO_LARGE_CACHE = NA))
  calls$log <- character()
  loaded <- NULL
  expect_error(
    run_demo("--data=dlpfc", make_scope(calls)),
    "No data directory is set"
  )
  expect_identical(calls$log, character())
  expect_null(loaded)
  ## ... but an explicit --data-dir is enough
  calls$log <- character()
  run_demo(
    c("--data=dlpfc", "--stage=builder", "--data-dir=D:/explicit"),
    make_scope(calls)
  )
  expect_identical(calls$log, "builder:dlpfc")

  ## 7. --export-app writes one app for every chosen demo and opens nothing
  app_dir <- file.path(tempfile("apps-"), "visium-app")
  launched_viewer <- NULL
  calls$log <- character()
  run_demo(
    c(
      "--data=dlpfc,breast",
      paste0("--export-app=", app_dir),
      "--data-dir=D:/explicit"
    ),
    make_scope(calls)
  )
  expect_identical(
    calls$log,
    c("viewer:dlpfc:embedded", "viewer:breast:embedded")
  )
  expect_identical(calls$data_dir, "D:/explicit")
  expect_identical(names(exported$cerebro_data), c("dlpfc", "breast"))
  expect_identical(names(exported$dataset_labels), c("dlpfc", "breast"))
  expect_identical(
    normalizePath(exported$result_dir, winslash = "/", mustWork = FALSE),
    normalizePath(app_dir, winslash = "/", mustWork = FALSE)
  )
  expect_false(exported$launch_browser)
  expect_null(launched_viewer)

  ## 8. Without a data directory an export stops like any other run: the data
  ## never goes to a place the user did not name
  exported <- NULL
  calls$log <- character()
  expect_error(
    run_demo(
      c("--data=dlpfc", paste0("--export-app=", app_dir)),
      make_scope(calls)
    ),
    "No data directory is set"
  )
  expect_null(exported)
  expect_identical(calls$log, character())
  expect_false(dir.exists(paste0(app_dir, "-data")))

  ## ... a data directory from the environment is enough
  withr::local_envvar(c(CEREBRO_DATA_DIR = "D:/from-env"))
  expect_no_warning(
    run_demo(
      c("--data=dlpfc", paste0("--export-app=", app_dir)),
      make_scope(calls)
    )
  )
  expect_identical(calls$data_dir, NULL)

  ## 9. A filled app folder is not replaced without --force; --force never rebuilds data
  dir.create(app_dir, recursive = TRUE)
  file.create(file.path(app_dir, "app.R"))
  exported <- NULL
  expect_error(
    run_demo(
      c("--data=dlpfc", paste0("--export-app=", app_dir)),
      make_scope(calls)
    ),
    "already exists"
  )
  expect_null(exported)
  run_demo(
    c("--data=dlpfc", paste0("--export-app=", app_dir), "--force"),
    make_scope(calls)
  )
  expect_false(is.null(exported))
  expect_false(calls$overwrite)

  ## 10. --export-app does not mix with --stage or the Builder
  expect_error(
    run_demo(
      c("--data=dlpfc", "--export-app=x", "--stage=builder"),
      make_scope(calls)
    ),
    "cannot be combined"
  )
  expect_error(
    run_demo(
      c("--data=dlpfc", "--export-app=x", "--app=builder"),
      make_scope(calls)
    ),
    "cannot be combined"
  )

  ## 11. --pictures takes default, embedded or external, nothing else
  expect_error(
    run_demo(c("--data=dlpfc", "--pictures=sidecar"), make_scope(calls)),
    "--pictures must be"
  )

  ## ... by default each demo keeps its pictures as the registry says (the big
  ## ones outside, the small ones inside); a demo without pictures is left alone
  where <- function(options) {
    calls$pictures <- character()
    run_demo(c(options, "--stage=viewer"), make_scope(calls))
    calls$pictures
  }
  expect_identical(reg$dlpfc$pictures, "external")
  expect_identical(reg$breast$pictures, "embedded")
  expect_null(reg$`1m`$pictures)
  expect_identical(where("--data=dlpfc,breast,1m"), c("external", "embedded"))
  ## ... and the option decides for every demo that has pictures
  expect_identical(
    where(c("--data=dlpfc,breast,1m", "--pictures=embedded")),
    c("embedded", "embedded")
  )
  expect_identical(
    where(c("--data=dlpfc,breast,1m", "--pictures=external")),
    c("external", "external")
  )

  ## 12. Pictures kept beside a CRB are passed on as spatial_images, with
  ## absolute paths; a CRB without any adds nothing
  app_dir <- tempfile("apps-")
  exported <- NULL
  run_demo(
    c("--data=dlpfc,breast", paste0("--export-app=", app_dir)),
    make_scope(calls)
  )
  expect_null(exported$spatial_images)

  folder <- sub("[.]crb$", ".pictures", fake_crbs[["breast"]])
  dir.create(folder)
  withr::defer(unlink(folder, recursive = TRUE))
  writeBin(as.raw(1:3), file.path(folder, "s1.png"))
  saveRDS(
    list(`spatial [s1]` = list(hires = list(path = "s1.png", bounds = 1:4))),
    file.path(folder, "pictures.rds")
  )
  exported <- NULL
  run_demo(
    c("--data=dlpfc,breast", paste0("--export-app=", app_dir)),
    make_scope(calls)
  )
  expect_identical(names(exported$spatial_images), "breast")
  picture <- exported$spatial_images$breast$`spatial [s1]`$hires
  expect_true(file.exists(picture$path))
  expect_true(grepl("^([A-Za-z]:)?/", picture$path))
  expect_identical(picture$bounds, 1:4)
})
