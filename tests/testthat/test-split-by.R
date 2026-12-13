split_by_env <- new.env()
sys.source(viewer_test_path("core", "split_by.R"), split_by_env)

test_that("split choices keep categorical columns of moderate cardinality", {
  metadata <- data.frame(
    cell_barcode = paste0("c", 1:6),
    condition = factor(c("a", "b", "a", "b", "a", "b")),
    sample = c("s1", "s2", "s3", "s4", "s5", "s6"),
    constant = "x",
    empty_plus_one = c("x", "", "", "x", NA, "x"),
    nUMI = c(1, 2, 3, 4, 5, 6),
    flag = c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE),
    cluster = c("1", "1", "2", "2", "3", "3"),
    stringsAsFactors = FALSE
  )
  choices <- split_by_env$viewerSplitByChoices(metadata, c("cluster", "none"))
  expect_equal(unname(choices[1]), "__none__")
  expect_equal(unname(choices[-1]), c("cluster", "condition", "flag"))
})

test_that("split payload sends level codes with missing values as -1", {
  metadata <- data.frame(
    group = c("b", "a", "", NA, "b"),
    stringsAsFactors = FALSE
  )
  split <- split_by_env$viewerSplitPayload("group", metadata, c(1L, 2L, 3L, 4L))
  expect_equal(as.character(split$levels), c("a", "b"))
  expect_equal(as.integer(split$codes), c(1L, 0L, -1L, -1L))
  expect_null(split$resource)
})

test_that("split payload uses the pack resource without inline codes", {
  asset <- list(url = "codes", levels = c("x", "y"))
  split <- split_by_env$viewerSplitPayload(
    "group",
    data.frame(group = c("x", "y")),
    1:2,
    codes_asset = asset
  )
  expect_identical(split$resource, asset)
  expect_null(split$codes)
  expect_equal(as.character(split$levels), c("x", "y"))
})

test_that("split by cuts a frame into panels that share positions", {
  expect_node_fixture(
    "split-by-spaces.js",
    viewer_test_path("www", "cell_views.js")
  )
})

test_that("split value accepts only a listed column", {
  expect_null(split_by_env$viewerSplitByValue("__none__", "a"))
  expect_null(split_by_env$viewerSplitByValue("b", "a"))
  expect_equal(split_by_env$viewerSplitByValue("a", "a"), "a")
})

test_that("the limits live in one place and reach the browser", {
  limits <- split_by_env$viewerSplitLimits()
  expect_identical(limits$max_panels, split_by_env$viewer_split_max_panels)
  expect_identical(limits$max_levels, split_by_env$viewer_split_max_levels)
  expect_gte(limits$max_panels, 100L)
  expect_lt(limits$max_panels, limits$max_levels)

  ## every frame carries the panel limit
  metadata <- data.frame(group = c("b", "a"), stringsAsFactors = FALSE)
  split <- split_by_env$viewerSplitPayload("group", metadata, 1:2)
  expect_identical(split$max_panels, limits$max_panels)

  ## the notice names what is shown, what there is and the column
  expect_match(
    split_by_env$viewerSplitLimitNotice(100L, 150L, "section"),
    "first 100 of 150 groups in `section`"
  )

  ## the Linked views bundle is sent the same limits
  bundle <- paste(
    readLines(viewer_test_path("coordinated_views", "bundle.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    bundle,
    "split_limits = if (exists(\"viewerSplitLimits\"",
    fixed = TRUE
  )
})
