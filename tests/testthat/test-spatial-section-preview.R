test_that("a section preview takes a spread sample of the positioned cells", {
  coordinates <- data.frame(
    x = c(seq_len(20000L), NA),
    y = c(rev(seq_len(20000L)), 5)
  )
  points <- spatial_section_preview_points(coordinates, max = 100L)
  expect_lte(length(points$x), 100L)
  expect_identical(length(points$x), length(points$y))
  expect_true(all(is.finite(points$x)))
  expect_lt(min(points$x), 200)
  expect_gt(max(points$x), 19800)

  small <- spatial_section_preview_points(data.frame(x = 1:3, y = c(1, NA, 3)))
  expect_identical(small$x, c(1, 3))

  expect_null(spatial_section_preview_points(data.frame(
    x = numeric(),
    y = numeric()
  )))
  expect_null(spatial_section_preview_points(NULL))
  expect_null(spatial_section_preview_points(data.frame(x = "a", y = "b")))
})
