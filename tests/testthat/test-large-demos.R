## Tests for the unified data-raw/external/ helpers, registry, and h5ad round-trip.

demos_env <- function() {
  root <- testthat::test_path("..", "..", "data-raw", "external")
  helpers <- file.path(root, "helpers.R")
  registry <- file.path(root, "registry.R")
  testthat::skip_if_not(
    file.exists(helpers) && file.exists(registry),
    "data-raw/external not present (expected when checking a built package)"
  )
  env <- new.env(parent = globalenv())
  sys.source(helpers, envir = env)
  sys.source(registry, envir = env)
  env
}

test_that("demo_data_dir respects argument > CEREBRO_DATA_DIR > CEREBRO_LARGE_CACHE and has no default", {
  env <- demos_env()
  withr::local_envvar(c(
    CEREBRO_DATA_DIR = NA,
    CEREBRO_LARGE_CACHE = NA
  ))
  expect_error(env$demo_data_dir(), "No data directory is set")

  withr::local_envvar(c(CEREBRO_LARGE_CACHE = "/tmp/legacy-cache"))
  expect_identical(env$demo_data_dir(), "/tmp/legacy-cache")

  withr::local_envvar(c(CEREBRO_DATA_DIR = "/tmp/new-data-dir"))
  expect_identical(env$demo_data_dir(), "/tmp/new-data-dir")
  expect_identical(env$demo_data_dir("/tmp/explicit"), "/tmp/explicit")

  expect_identical(
    env$demo_source_dir("cosmx", "/tmp/root"),
    file.path("/tmp/root", "cosmx", "source")
  )
  expect_identical(
    env$demo_builder_dir("cosmx", "/tmp/root"),
    file.path("/tmp/root", "cosmx", "builder")
  )
  expect_identical(
    env$demo_viewer_dir("cosmx", "h5", "/tmp/root"),
    file.path("/tmp/root", "cosmx", "viewer", "h5")
  )
  expect_identical(
    env$demo_viewer_dir("dlpfc", "embedded", "/tmp/root"),
    file.path("/tmp/root", "dlpfc", "viewer", "embedded")
  )
})

test_that("demo_check_backend, demo_stage_ready, and demo_publish_dir enforce clean contracts", {
  env <- demos_env()
  expect_identical(env$demo_check_backend("h5", "h5", "1M"), "h5")
  expect_error(
    env$demo_check_backend("embedded", "h5", "1M"),
    'supports viewer backend "h5" only'
  )

  root <- withr::local_tempdir()
  f <- file.path(root, "out.rds")
  expect_false(env$demo_stage_ready(f))
  writeLines("ok", f)
  expect_true(env$demo_stage_ready(f))
  expect_false(env$demo_stage_ready(f, overwrite = TRUE))

  stage <- file.path(root, "stage")
  target <- file.path(root, "target")
  dir.create(stage)
  writeLines("v1", file.path(stage, "file.txt"))
  env$demo_publish_dir(stage, target, "test")
  expect_identical(readLines(file.path(target, "file.txt")), "v1")
  expect_false(dir.exists(stage))

  stage2 <- file.path(root, "stage2")
  dir.create(stage2)
  writeLines("v2", file.path(stage2, "file.txt"))
  env$demo_publish_dir(stage2, target, "test")
  expect_identical(readLines(file.path(target, "file.txt")), "v2")
})

test_that("demo_registry covers all 12 demos and every dataset script parses cleanly", {
  env <- demos_env()
  reg <- env$demo_registry()
  expected_ids <- c(
    "1m",
    "ren",
    "cosmx",
    "tcell",
    "allen",
    "eae",
    "ms",
    "xenium-prime",
    "dlpfc",
    "mouse_brain",
    "breast",
    "prostate"
  )
  expect_setequal(names(reg), expected_ids)

  datasets_dir <- testthat::test_path(
    "..",
    "..",
    "data-raw",
    "external",
    "datasets"
  )
  for (id in expected_ids) {
    entry <- reg[[id]]
    script_path <- file.path(datasets_dir, entry$script)
    expect_true(file.exists(script_path), info = id)
    expect_true(is.function(entry$download), info = id)
    expect_true(is.function(entry$builder), info = id)
    expect_true(is.function(entry$viewer), info = id)
    if (entry$category != "visium-multi") {
      expect_identical(entry$backends, "h5", info = id)
    } else {
      expect_setequal(entry$backends, c("embedded", "h5"))
    }
  }

  ## Source every dataset script into a fresh env to verify syntax and symbol wiring
  script_env <- new.env(parent = env)
  for (sc in unique(vapply(reg, function(x) x$script, character(1)))) {
    expect_no_error(sys.source(file.path(datasets_dir, sc), envir = script_env))
  }
})

test_that("demo_write_h5ad produces a valid AnnData readable by convertH5adToCerebro", {
  skip_if_not_installed("rhdf5")
  env <- demos_env()
  root <- withr::local_tempdir()
  h5ad_path <- file.path(root, "mini.h5ad")

  counts <- Matrix::Matrix(
    c(1, 0, 2, 0, 3, 1, 0, 4, 2, 0, 1, 5),
    nrow = 3L,
    ncol = 4L,
    sparse = TRUE,
    dimnames = list(c("G1", "G2", "G3"), c("c1", "c2", "c3", "c4"))
  )
  obs <- data.frame(
    sample = factor(c("S1", "S1", "S2", "S2")),
    cluster = factor(c("A", "B", "A", "B")),
    row.names = colnames(counts)
  )
  umap <- matrix(c(0, 1, 2, 3, 3, 2, 1, 0), nrow = 4L, ncol = 2L)

  env$demo_write_h5ad(
    path = h5ad_path,
    x = counts,
    obs_index = colnames(counts),
    obs = obs,
    var_index = rownames(counts),
    obsm = list(X_umap = umap)
  )
  expect_true(file.exists(h5ad_path))

  out_dir <- file.path(root, "viewer")
  crb <- CerebroNexus::convertH5adToCerebro(
    h5ad_file = h5ad_path,
    result_dir = out_dir,
    groups = c("sample", "cluster"),
    main_group = "cluster",
    experiment_name = "Mini h5ad test",
    organism = "Homo sapiens",
    expression_matrix_mode = "h5",
    verbose = FALSE
  )
  expect_true(file.exists(crb))
  expect_true(file.exists(sub("[.]crb$", ".h5", crb)))
  obj <- CerebroNexus::readCerebro(crb)
  expect_identical(nrow(obj$meta_data), 4L)
})
