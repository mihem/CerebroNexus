projection_inspector_env <- function() {
  env <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "inspector_cards.R"), envir = env)
  sys.source(viewer_test_path("core", "inspector_groups.R"), envir = env)
  sys.source(viewer_test_path("overview", "func_inspector.R"), envir = env)
  env
}

test_that("projection inspector keeps the rows the browser's % mask keeps", {
  f <- projection_inspector_env()
  ## cellHash(i) of cell_views.js for i = 0..4, computed by hand:
  ## ((i + 1) * 2654435761 mod 2^32) / 2^32.
  hash <- ((1:5 * 2654435761) %% 2^32) / 2^32
  expect_identical(f$projectionInspectorPercentageMask(5, 50), hash < 0.5)
  expect_true(all(f$projectionInspectorPercentageMask(4, 100)))
  expect_length(f$projectionInspectorPercentageMask(0, 50), 0L)
  kept <- mean(f$projectionInspectorPercentageMask(100000, 30))
  expect_true(abs(kept - 0.3) < 0.01)
})

test_that("projection inspector hashes rows exactly as Math.imul does", {
  f <- projection_inspector_env()
  ## Math.imul(i + 1, 2654435761) >>> 0 from node, for 0-based rows i; a
  ## double product loses exactness past i = 3,393,262.
  i <- c(0, 1, 3393262, 3393263, 4000000, 123456789, 2147483646)
  expected <- c(
    2654435761,
    1013904226,
    3693904447,
    2053372912,
    2427171505,
    505557558,
    3788015183
  )
  expect_identical(f$projectionInspectorImul(i + 1), expected)
  naive <- ((i + 1) * 2654435761) %% 2^32
  expect_false(identical(naive, expected))
})

test_that("projection inspector counts levels of the cells shown", {
  f <- projection_inspector_env()
  values <- factor(
    c("b", "a", "b", "c", "b", NA),
    levels = c("a", "b", "c", "d")
  )
  colors <- c(a = "#111111", b = "#222222", c = "#333333", d = "#444444")
  out <- f$projectionInspectorLevelCounts(values, colors = colors)
  expect_identical(out$table$level, c("b", "a", "c", "NA"))
  expect_identical(out$table$n, c(3L, 1L, 1L, 1L))
  expect_equal(sum(out$table$pct), 100)
  expect_equal(out$table$pct[[1L]], 50)
  expect_identical(out$table$color, c("#222222", "#111111", "#333333", NA))
  expect_identical(out$groups, 4L)
  expect_identical(out$total, 6L)
  expect_identical(sum(out$table$n), out$total)
  expect_identical(out$hidden_groups, 0L)
})

test_that("projection inspector leaves hidden groups out and says so", {
  f <- projection_inspector_env()
  values <- c("x", "y", "y", "z", "z", "z")
  out <- f$projectionInspectorLevelCounts(values, hidden = c("z", "gone"))
  expect_identical(out$table$level, c("y", "x"))
  expect_identical(out$total, 3L)
  expect_identical(out$groups, 2L)
  expect_identical(out$hidden_groups, 1L)
  expect_identical(out$hidden_cells, 3L)
  expect_equal(out$table$pct, c(200 / 3, 100 / 3))
})

test_that("projection inspector lists at most 12 levels, then the rest", {
  f <- projection_inspector_env()
  values <- rep(sprintf("L%02d", 1:15), times = 15:1)
  out <- f$projectionInspectorLevelCounts(values)
  expect_identical(nrow(out$table), 12L)
  expect_identical(out$groups, 15L)
  expect_identical(out$more, 3L)
  expect_identical(out$more_cells, 3L + 2L + 1L)
  expect_identical(out$table$level[[1L]], "L01")
  expect_identical(sum(out$table$n) + out$more_cells, out$total)
})

test_that("projection inspector handles no values", {
  f <- projection_inspector_env()
  for (values in list(NULL, character())) {
    out <- f$projectionInspectorLevelCounts(values)
    expect_identical(nrow(out$table), 0L)
    expect_identical(out$total, 0L)
  }
  expect_null(f$projectionInspectorColumn(NULL, "a"))
  expect_null(f$projectionInspectorColumn(data.frame(a = 1), "b"))
  expect_null(f$projectionInspectorColumn(data.frame(a = 1), NULL))
  expect_null(f$projectionInspectorColumn(data.frame(a = 1), NA_character_))
  expect_identical(f$projectionInspectorColumn(data.frame(a = 1:2), "a"), 1:2)
})

test_that("projection inspector summarises a numeric colour variable", {
  f <- projection_inspector_env()
  out <- f$projectionInspectorNumericSummary(c(4, NA, 1, 10))
  expect_equal(out$min, 1)
  expect_equal(out$median, 4)
  expect_equal(out$max, 10)
  expect_identical(out$n, 3L)
  expect_identical(out$n_missing, 1L)
  expect_null(f$projectionInspectorNumericSummary(c(NA_real_, NA_real_)))
  expect_null(f$projectionInspectorNumericSummary(c("a", "b")))
  expect_null(f$projectionInspectorNumericSummary(NULL))
})

test_that("projection inspector reads hidden groups of the loaded data set", {
  f <- projection_inspector_env()
  request <- list(groups = list("a", "b"), dataset_context = list())
  expect_identical(f$projectionInspectorHiddenGroups(request), c("a", "b"))
  expect_identical(
    f$projectionInspectorHiddenGroups(request, same_dataset = FALSE),
    character()
  )
  expect_identical(f$projectionInspectorHiddenGroups(NULL), character())
})

test_that("projection inspector finds the selected cells' rows", {
  f <- projection_inspector_env()
  by_row <- data.frame(row = c(4L, 2L, NA, 4L))
  expect_identical(f$projectionInspectorSelectionRows(by_row), c(4L, 2L))
  by_name <- data.frame(selection_key = c("c3", "c1", "zz"))
  expect_identical(
    f$projectionInspectorSelectionRows(
      by_name,
      barcodes = c("c1", "c2", "c3", "c4")
    ),
    c(3L, 1L)
  )
  by_xy <- data.frame(x = 1, y = 2, identifier = "1-2")
  expect_null(f$projectionInspectorSelectionRows(by_xy))
  expect_null(f$projectionInspectorSelectionRows(by_name))
  expect_null(f$projectionInspectorSelectionRows(NULL))
  expect_null(f$projectionInspectorSelectionRows(data.frame(row = integer())))
})

test_that("projection inspector counts only selected cells the plot draws", {
  f <- projection_inspector_env()
  values <- c("a", "a", "b", "b", "c", "c")
  ## Rows 5 and 6 are not drawn (sampled away or a hidden group).
  out <- f$projectionInspectorSelectionSummary(
    selected = c(1L, 3L, 5L, 6L),
    visible = 1:4,
    values = values
  )
  expect_identical(out$n, 2L)
  expect_identical(out$n_shown, 4L)
  expect_identical(out$n_not_shown, 2L)
  expect_lte(out$n, out$n_shown)
  expect_identical(out$shares$level, c("a", "b"))
  expect_equal(out$shares$pct_selected, c(50, 50))
  expect_equal(out$shares$pct_shown, c(50, 50))

  none <- f$projectionInspectorSelectionSummary(5:6, 1:4, values)
  expect_identical(none$n, 0L)
  expect_identical(none$n_not_shown, 2L)
  expect_null(none$shares)
  html <- as.character(f$projectionInspectorSelectionCard(none, "v"))
  expect_match(html, "2 selected cells are not shown", fixed = TRUE)
  expect_false(grepl("lasso", html, fixed = TRUE))

  numeric <- f$projectionInspectorSelectionSummary(1:2, 1:4, c(1, 2, 3, 4))
  expect_identical(numeric$n, 2L)
  expect_null(numeric$shares)

  by_xy <- f$projectionInspectorSelectionSummary(NULL, 1:3, n_reported = 9L)
  expect_identical(by_xy$n, 3L)
  expect_null(by_xy$shares)
})

test_that("projection inspector replays the browser's group filters", {
  f <- projection_inspector_env()
  metadata <- data.frame(
    cluster = c("a", "b", NA, "a"),
    sample = factor(c("s1", "s1", "s2", NA)),
    stringsAsFactors = FALSE
  )
  ## A cell without a value has no level code: never drawn under a filter.
  expect_identical(
    f$projectionInspectorFilterMask(metadata, list(cluster = c("a", "b"))),
    c(TRUE, TRUE, FALSE, TRUE)
  )
  expect_identical(
    f$projectionInspectorFilterMask(
      metadata,
      list(cluster = "a", sample = c("s1", "s2"))
    ),
    c(TRUE, FALSE, FALSE, FALSE)
  )
  ## A filter on a column the frame lacks is ignored.
  expect_identical(
    f$projectionInspectorFilterMask(
      metadata,
      list(missing = "x", cluster = "b")
    ),
    c(FALSE, TRUE, FALSE, FALSE)
  )
  expect_identical(
    f$projectionInspectorFilterMask(metadata, list()),
    rep(TRUE, 4L)
  )
})

test_that("projection inspector compares selection and shown shares", {
  f <- projection_inspector_env()
  shown <- c(rep("a", 6), rep("b", 3), "c")
  selected <- c("b", "b", "b", "a")
  out <- f$projectionInspectorSelectionShares(
    selected,
    shown,
    colors = c(a = "#aaaaaa", b = "#bbbbbb")
  )
  expect_identical(out$level, c("b", "a"))
  expect_identical(out$n, c(3L, 1L))
  expect_equal(out$pct_selected, c(75, 25))
  expect_equal(out$pct_shown, c(30, 60))
  expect_identical(out$color, c("#bbbbbb", "#aaaaaa"))
  expect_identical(attr(out, "more"), 0L)

  many <- f$projectionInspectorSelectionShares(
    rep(letters[1:10], times = 10:1),
    letters[1:10]
  )
  expect_identical(nrow(many), 8L)
  expect_identical(attr(many, "more"), 2L)
  expect_identical(many$level[[1L]], "a")

  for (empty in list(NULL, character(), c(1, 2))) {
    out <- f$projectionInspectorSelectionShares(empty, shown)
    expect_identical(nrow(out), 0L)
  }
})

test_that("projection inspector cards draw real counts and plot colours", {
  f <- projection_inspector_env()
  groups <- c(
    list(numeric = FALSE),
    f$projectionInspectorLevelCounts(
      c("a", "b", "b", "c"),
      hidden = "c",
      colors = c(a = "#123456", b = "#abcdef", c = "#000000")
    )
  )
  html <- as.character(f$projectionInspectorGroupsCard(groups, "cluster<1>"))
  expect_match(html, 'data-card="groups"', fixed = TRUE)
  expect_match(html, "cluster&lt;1&gt;", fixed = TRUE)
  expect_match(
    html,
    'data-level="b"[\\s\\S]{0,200}background:#abcdef[\\s\\S]{0,200}>2<',
    perl = TRUE
  )
  expect_match(html, "66.7%", fixed = TRUE)
  expect_match(html, "1 group hidden in the legend (1 cells)", fixed = TRUE)
  expect_false(grepl("#000000", html, fixed = TRUE))

  numeric <- list(
    numeric = TRUE,
    summary = f$projectionInspectorNumericSummary(c(1, 2, 10))
  )
  html <- as.character(f$projectionInspectorGroupsCard(numeric, "nUMI"))
  expect_match(html, ">10.0<", fixed = TRUE)
  expect_match(html, "Cells with a value", fixed = TRUE)

  empty <- as.character(f$projectionInspectorSelectionCard(NULL))
  expect_match(empty, "lasso or box select", fixed = TRUE)

  selection <- list(
    n = 4L,
    n_shown = 10L,
    shares = f$projectionInspectorSelectionShares(
      c("b", "b", "b", "a"),
      c(rep("a", 6), rep("b", 3), "c")
    )
  )
  html <- as.character(f$projectionInspectorSelectionCard(selection, "cluster"))
  expect_match(html, "40.0%", fixed = TRUE)
  expect_match(html, "75.0%[\\s\\S]{0,80}30.0%", perl = TRUE)
  expect_match(html, "cn-insp-bar-mark", fixed = TRUE)

  view <- as.character(f$projectionInspectorViewCard(list(
    projection = "UMAP",
    axes = c("UMAP_1", "UMAP_2"),
    n_shown = 1500L,
    n_total = 3000L,
    percentage = 50,
    point_size = 2,
    point_opacity = 0.8,
    gpu = TRUE
  )))
  expect_match(view, "UMAP_1\\s*\u00d7\\s*UMAP_2", perl = TRUE)
  expect_match(view, "1,500", fixed = TRUE)
  expect_match(view, "50%", fixed = TRUE)
  expect_match(view, "On (WebGPU / WebGL)", fixed = TRUE)
  view <- as.character(f$projectionInspectorViewCard(list(projection = "PCA")))
  expect_false(grepl("Axes|Point size|GPU", view))

  failed <- f$inspectorSafeCard("view", "View", stop("boom"), quiet = TRUE)
  expect_match(as.character(failed), "Could not compute", fixed = TRUE)
  expect_null(f$inspectorSafeCard(
    "view",
    "View",
    shiny::req(FALSE),
    quiet = TRUE
  ))
  ## Gene expression's cards say so instead of leaving a card out.
  expect_match(
    as.character(f$inspectorSafeCard("view", "View", shiny::req(FALSE))),
    "Could not compute",
    fixed = TRUE
  )
})

test_that("Projection's plot sits in the overview inspector layout", {
  ui <- paste(
    readLines(viewer_test_path("overview", "UI_projection.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    ui,
    paste0(
      "cerebroInspectorLayout\\([\\s\\S]{0,40}\"overview_inspector\"",
      "[\\s\\S]{0,200}main = tagList\\([\\s\\S]{0,40}",
      "cerebroCellViewOutput\\(\"overview_projection\", card = TRUE\\)"
    ),
    perl = TRUE
  )

  page <- viewer_ui_test_pages()$overview
  query <- htmltools::tagQuery(page)
  panel <- query$find("aside#overview_inspector.cn-insp-panel")
  expect_equal(panel$length(), 1L)
  expect_equal(
    query$find(".cn-insp-main > #overview_projection_cell_view_host")$length(),
    1L
  )
  expect_equal(query$find("#overview_inspector_UI")$length(), 1L)
})

test_that("the bar's share stays in the Selection card beside an open inspector", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Beside an open inspector with a Selection card of cells, the status bar
  ## leaves out the main group's share and the view it was drawn in; the
  ## composition card stays on every page.
  open_with_card <- paste0(
    "\\.cn-insp-split\\.is-open:not\\(:has\\(> ",
    "\\[data-selection-card=\"false\"\\]\\)\\)\\s*"
  )
  for (target in c(
    "cerebro-selection-status-profile",
    "cerebro-selection-status-origin"
  )) {
    expect_match(
      css,
      paste0(open_with_card, "\\.", target),
      perl = TRUE
    )
  }
  expect_false(grepl(
    paste0(open_with_card, "\\.cerebro-selection-composition-slot"),
    css,
    perl = TRUE
  ))
})

test_that("a closed projection inspector builds nothing", {
  server <- paste(
    readLines(viewer_test_path("overview", "obj_inspector.R"), warn = FALSE),
    collapse = "\n"
  )
  reactives <- regmatches(
    server,
    gregexpr("overview_inspector_[a-z_]+ <- reactive\\(\\{", server)
  )[[1L]]
  expect_gt(length(reactives), 5L)
  out <- paste(
    readLines(viewer_test_path("overview", "out_inspector.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    out,
    "renderUI\\(\\{[\\s\\S]{0,20}req\\(overview_inspector_is_open\\(\\)\\)",
    perl = TRUE
  )
})

test_that("Projection puts its plot first: one bar, a plot card, a floating selection", {
  page <- viewer_ui_test_pages()$overview
  query <- htmltools::tagQuery(page)
  ## The title and the toolbar share one bar.
  expect_equal(
    query$find(".cn-page-bar > .cerebro-viz-page-heading")$length(),
    1L
  )
  expect_equal(query$find(".cn-page-bar > .cerebro-viz-toolbar")$length(), 1L)
  ## The selection status sits over the plot, not in the toolbar.
  expect_equal(
    query$find(
      ".cn-insp-main > .cn-plot-actionbar #overview_projection_selection_active"
    )$length(),
    1L
  )
  expect_equal(
    query$find(".cerebro-viz-toolbar .cerebro-selection-status-slot")$length(),
    0L
  )
  ## The legend and the plot share one card.
  expect_equal(
    query$find(
      "#overview_projection_cell_view_host > .cerebro-cell-view-surface.cn-plot-card"
    )$length(),
    1L
  )
  scope <- viewer_ui_test_env()
  plain <- as.character(scope$cerebroCellViewOutput("x"))
  expect_no_match(plain, "cn-plot-card", fixed = TRUE)

  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    "body \\.cn-page-bar > \\.cerebro-viz-page-heading,\\s*body \\.cn-page-bar > \\.cerebro-viz-toolbar \\{\\s*display: contents !important;",
    perl = TRUE
  )
  ## The card's edge takes no room: the cell view sizes its panes as before.
  expect_match(
    css,
    "\\.cn-plot-card \\{[^}]*box-shadow: inset 0 0 0 1px var\\(--c-border\\);",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cn-insp-split\\.is-open \\.cn-plot-actionbar \\{ right: var\\(--c-inspector-room\\); \\}",
    perl = TRUE
  )
  js <- paste(
    readLines(viewer_test_path("www", "inspector.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    js,
    'span(main.querySelectorAll(".cn-plot-card"), false);',
    fixed = TRUE
  )
})

test_that("the selection card reads its shares in one sentence", {
  f <- projection_inspector_env()
  only <- f$projectionInspectorSelectionShares(
    c("T", "T", "T"),
    c(rep("B", 6), rep("T", 3), "M")
  )
  expect_identical(
    as.character(f$projectionInspectorSelectionNote(only)),
    as.character(htmltools::p(
      class = "cn-insp-note",
      "Only T, ",
      "3.3\u00d7 their share of the cells shown."
    ))
  )
  mostly <- f$projectionInspectorSelectionShares(
    c("T", "T", "T", "B"),
    c(rep("B", 6), rep("T", 3), "M")
  )
  expect_match(
    as.character(f$projectionInspectorSelectionNote(mostly)),
    "Mostly T \\(75\\.0%\\), [\\s\\S]{0,12}2\\.5\u00d7 their share",
    perl = TRUE
  )
  ## Nothing stands out: no sentence.
  even <- f$projectionInspectorSelectionShares(c("B", "T"), c("B", "T"))
  expect_null(f$projectionInspectorSelectionNote(even))
  expect_null(f$projectionInspectorSelectionNote(NULL))
})
