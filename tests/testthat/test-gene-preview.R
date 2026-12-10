test_that("a gene preview samples every step-th cell and keeps the order", {
  scope <- new.env()
  sys.source(
    viewer_test_path("core", "func_gene_preview.R"),
    scope
  )
  sample <- scope$expression_gene_preview_sample

  small <- sample(c(0, 1.234, NA, 3))
  expect_identical(small$n, 4L)
  expect_identical(small$step, 1L)
  expect_identical(small$v, c(0, 1.23, 0, 3))
  expect_identical(small$max, 3)

  value <- seq_len(20000L) / 10
  big <- sample(value, max = 5000L)
  expect_identical(big$n, 20000L)
  expect_identical(big$step, 4L)
  expect_identical(big$v[1:3], value[c(1L, 5L, 9L)])
  expect_lte(length(big$v), 5000L)

  expect_null(sample(numeric()))
  expect_null(sample("a"))
  expect_identical(sample(c(0, 0))$max, 0)
})

test_that("a spatial gene preview keeps the cells with a position and their values", {
  scope <- new.env()
  sys.source(
    viewer_test_path("spatial", "func_spatial_helpers.R"),
    scope
  )
  sys.source(
    viewer_test_path("core", "func_gene_preview.R"),
    scope
  )
  sample <- scope$spatial_gene_preview_sample

  xy <- data.frame(x = c(1, NA, 3, 4), y = c(5, 6, 7, Inf))
  got <- sample(xy, c(0, 9, 2.345, 1))
  expect_identical(got$x, c(1, 3))
  expect_identical(got$y, c(5, 7))
  expect_identical(got$v, c(0, 2.35))
  expect_identical(got$max, 2.35)

  big <- data.frame(x = seq_len(20000L), y = 1)
  spread <- sample(big, seq_len(20000L) / 10, max = 5000L)
  expect_lte(length(spread$x), 5000L)
  expect_identical(spread$x[[1L]], 1)
  expect_identical(length(spread$x), length(spread$v))

  expect_null(sample(xy, c(1, 2)))
  expect_null(sample(xy, letters[1:4]))
  expect_null(sample(data.frame(x = NA_real_, y = 1), 1))
})
