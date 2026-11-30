## The Configure preview of each projection draws only the share of cells that
## "Initial cells shown" will show in the Viewer.
skip_on_cran()

builder_e2e_source_runtime(environment())
builder_stage_contract_source_runtime(environment())

test_that("the preview hides the cells beyond the share, with the Viewer's hash", {
  ## cellHash() of the Viewer (cell_views.js) for the first cells.
  hash <- function(i) {
    ((as.numeric(i) * 2654435761) %% 4294967296) / 4294967296
  }
  expect_identical(
    builder_preview_hidden_points(405L, 100),
    rep(FALSE, 405L)
  )
  expect_identical(
    builder_preview_hidden_points(405L, 40),
    hash(seq_len(405L)) >= 0.4
  )
  ## Counted in the browser by builder.js for the same 405 points.
  expect_identical(sum(!builder_preview_hidden_points(405L, 40)), 161L)
  expect_identical(sum(!builder_preview_hidden_points(405L, 10)), 40L)
  ## A lower share only removes points: the subset is stable.
  expect_true(all(
    builder_preview_hidden_points(405L, 40)[
      builder_preview_hidden_points(405L, 70)
    ]
  ))
  expect_identical(builder_preview_hidden_points(0L, 40), logical())
  expect_identical(builder_preview_hidden_points(3L, NA), rep(FALSE, 3L))
})

test_that("the preview markup carries the share and keeps every point", {
  points <- data.frame(
    x = seq_len(50),
    y = rev(seq_len(50)),
    group = rep(c("a", "b"), 25L)
  )
  count <- function(html, pattern) {
    lengths(regmatches(html, gregexpr(pattern, html, fixed = TRUE)))
  }
  full <- as.character(builder_scatter_thumbnail_ui(points))
  expect_identical(count(full, "viewer-scatter-point"), 50L)
  expect_identical(count(full, 'display="none"'), 0L)
  part <- as.character(builder_scatter_thumbnail_ui(points, percentage = 30))
  expect_identical(count(part, "viewer-scatter-point"), 50L)
  expect_identical(
    count(part, 'display="none"'),
    sum(builder_preview_hidden_points(50L, 30))
  )
})
