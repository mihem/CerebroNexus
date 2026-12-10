test_that("a gene preview samples every step-th cell and keeps the order", {
  scope <- new.env()
  sys.source(
    viewer_test_path("gene_expression", "func_gene_preview.R"),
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
