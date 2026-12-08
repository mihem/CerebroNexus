ren_demo_env <- function() {
  root <- testthat::test_path("..", "..", "data-raw", "external")
  scripts <- c(
    file.path(root, "helpers.R"),
    file.path(root, "datasets", "covid_ren.R")
  )
  testthat::skip_if_not(
    all(file.exists(scripts)),
    "data-raw/external not present (expected when checking a built package)"
  )
  env <- new.env(parent = globalenv())
  for (s in scripts) {
    sys.source(s, envir = env)
  }
  env
}

test_that("the Ren demo registers the full published atlas in Viewer", {
  helper <- viewer_test_path("external_demos.R")
  env <- new.env(parent = baseenv())
  sys.source(helper, envir = env)

  original <- list(
    crb_file_to_load = c(Small = "small.crb"),
    point_size = c(Small = 5),
    point_opacity = c(Small = 1),
    percentage_cells_to_show = 100
  )
  expect_identical(env$viewerAddRenDemo(original, ""), original)

  root <- withr::local_tempdir()
  crb <- file.path(root, "ren.crb")
  file.create(crb)
  file.create(file.path(root, "ren.h5"))

  configured <- env$viewerAddRenDemo(original, crb)
  label <- "Ren et al. COVID-19 atlas (1.46M + TCR/BCR)"
  expect_identical(
    unname(configured$crb_file_to_load[label]),
    normalizePath(crb)
  )
  expect_equal(unname(configured$percentage_cells_to_show[label]), 100)

  unlink(file.path(root, "ren.h5"))
  expect_error(
    env$viewerAddRenDemo(original, crb),
    "CEREBRO_REN_DEMO_CRB must name a .crb with an adjacent .h5 file.",
    fixed = TRUE
  )
})

test_that("Ren helper specs and repertoire formatting work cleanly", {
  env <- ren_demo_env()
  specs <- env$.ren_file_specs()
  expect_setequal(
    names(specs),
    c("archive", "annotation", "tcr", "bcr", "clinical")
  )
  expect_identical(
    env$.ren_paste_genes("TRAV1", NA, "TRAJ2", "TRAC"),
    "TRAV1.TRAJ2.TRAC"
  )
  expect_identical(env$.ren_chain_pair("TRAV1", "TRBV2"), "TRAV1_TRBV2")
  expect_identical(env$.ren_chain_pair("", "TRBV2"), "TRBV2")
})
