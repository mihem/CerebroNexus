test_that("a page still loading shows the shape of what is coming", {
  page <- paste(
    readLines(viewer_test_path("ui_page.R"), warn = FALSE),
    collapse = "\n"
  )
  ## The loader holds a plot's shape and a result's, and a small status.
  expect_match(
    page,
    paste0(
      'id = "cerebro-page-loader"[\\s\\S]{0,400}cn-skel-plot-shape',
      '[\\s\\S]{0,800}cn-skel-result-shape[\\s\\S]{0,1200}',
      'id = "cerebro-page-loader-detail"'
    ),
    perl = TRUE
  )
  ## The first paint is the app's frame, not a lone logo.
  expect_match(
    page,
    'id = "cerebro-startup"[\\s\\S]{0,200}class = "cn-start-shell"',
    perl = TRUE
  )
  expect_match(page, "cn-start-side", fixed = TRUE)
  expect_match(page, "cn-start-pills", fixed = TRUE)
  expect_match(page, "data-startup-message", fixed = TRUE)

  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## The loader covers its region; a result's shape unless in a plot's view.
  expect_match(
    css,
    "body \\.cerebro-page-loader \\{\\s*inset: 0;",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cerebro-page-loader \\.cn-skel-plot-shape \\{ display: none; \\}",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cerebro-cell-view-host > \\.cerebro-page-loader \\.cn-skel-plot-shape,",
    perl = TRUE
  )
  ## Before the loader, the page's own card already shows the shape.
  expect_match(
    css,
    paste0(
      "\\.cerebro-page-initializing \\.cerebro-cell-view-host \\{[^}]*",
      "cv-skeleton-shimmer"
    ),
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cerebro-page-initializing \\.cerebro-result-slot:empty \\{",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cerebro-page-initializing \\.cn-plot-actionbar \\{ visibility: hidden; \\}",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cerebro-page-initializing \\.cn-page-bar::before \\{",
    perl = TRUE
  )
})

test_that("a result being recomputed keeps showing the last one", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  rule <- regmatches(
    css,
    regexpr(
      "body \\.shiny-bound-output\\.cerebro-output-waiting \\{[^}]*\\}",
      css,
      perl = TRUE
    )
  )
  expect_length(rule, 1L)
  expect_match(rule, "opacity: 1;", fixed = TRUE)
  expect_match(rule, "animation: cn-output-refresh", fixed = TRUE)
  expect_match(css, "body .recalculating { opacity: 1; }", fixed = TRUE)
})
