## Pure unit tests for Xenium Prime 5K microscopy compositing and analysis parsing.

xenium_prime_env <- function() {
  root <- testthat::test_path("..", "..", "data-raw", "external")
  scripts <- c(
    file.path(root, "helpers.R"),
    file.path(root, "datasets", "xenium_prime.R")
  )
  testthat::skip_if_not(
    all(file.exists(scripts)),
    "repository-only demo preparation"
  )
  env <- new.env(parent = globalenv())
  for (s in scripts) {
    sys.source(s, envir = env)
  }
  env
}

test_that("Prime 5K pyramid level, contrast window, and 4-stain compositing behave as expected", {
  env <- xenium_prime_env()
  sizes <- matrix(
    c(34154, 17077, 8538, 4269, 2134, 23912, 11956, 5978, 2989, 1494),
    ncol = 2L
  )
  expect_identical(env$.xenium_prime_level(sizes, 4096L), 4L)
  expect_identical(env$.xenium_prime_level(sizes, 50000L), 1L)

  expect_identical(env$.xenium_prime_window(c(0, 0, NA)), c(0, 1))
  w <- env$.xenium_prime_window(seq(1, 1000))
  expect_true(w[[2L]] > w[[1L]])

  planes <- array(0, dim = c(4L, 5L, 4L))
  planes[1, 1, 1] <- 100
  planes[2, 2, 2] <- 100
  planes[3, 3, 3] <- 100
  planes[4, 4, 4] <- 100
  comp <- env$.xenium_prime_compose(planes)
  expect_identical(dim(comp$rgb), c(4L, 5L, 3L))
  expect_true(all(comp$rgb >= 0 & comp$rgb <= 1))
})

test_that("Prime 5K reads published analysis archive by barcode", {
  env <- xenium_prime_env()
  root <- withr::local_tempdir()
  paths <- c(
    "analysis/clustering/gene_expression_graphclust/clusters.csv",
    "analysis/umap/gene_expression_2_components/projection.csv"
  )
  for (p in paths) {
    dir.create(file.path(root, dirname(p)), recursive = TRUE)
  }
  utils::write.csv(
    data.frame(Barcode = c("c2", "c1"), Cluster = c(1L, 2L)),
    file.path(root, paths[[1L]]),
    row.names = FALSE
  )
  utils::write.csv(
    data.frame(Barcode = c("c2", "c1"), UMAP_1 = c(2, 1), UMAP_2 = c(20, 10)),
    file.path(root, paths[[2L]]),
    row.names = FALSE
  )
  archive <- file.path(root, "analysis.tar.gz")
  withr::with_dir(
    root,
    utils::tar(archive, files = paths, compression = "gzip", tar = "internal")
  )

  res <- env$.xenium_prime_read_analysis(archive, root, c("c1", "c2", "c3"))
  expect_identical(
    as.character(res$cluster),
    c("Cluster 2", "Cluster 1", "Unassigned")
  )
  expect_identical(rownames(res$umap), c("c1", "c2", "c3"))
  expect_equal(unname(res$umap[, 1L]), c(1, 2, NA))
  expect_equal(unname(res$umap[, 2L]), c(10, 20, NA))
})
