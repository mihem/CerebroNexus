## The inspector's pure functions, without its reactives (they need a session).
trajectory_inspector_functions <- function() {
  env <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "inspector_cards.R"), envir = env)
  sys.source(viewer_test_path("core", "inspector_groups.R"), envir = env)
  source_text <- readLines(
    viewer_test_path("trajectory", "inspector.R"),
    warn = FALSE
  )
  cut <- grep("^## Reactives and output", source_text)[[1L]]
  eval(parse(text = source_text[seq_len(cut - 2L)]), envir = env)
  env
}

test_that("trajectory inspector lists states in pseudotime order", {
  f <- trajectory_inspector_functions()
  state <- c("late", "early", "early", "mid", "late", "late")
  pseudotime <- c(9, 1, 2, 5, 8, 10)
  out <- f$trajectoryInspectorStates(
    state,
    pseudotime,
    colors = c(early = "#111111", late = "#333333")
  )
  expect_identical(out$table$level, c("early", "mid", "late"))
  expect_identical(out$table$n, c(2L, 1L, 3L))
  expect_equal(out$table$median, c(1.5, 5, 9))
  expect_equal(sum(out$table$pct), 100)
  expect_identical(out$table$color, c("#111111", NA, "#333333"))
  expect_identical(out$states, 3L)
  expect_identical(out$total, 6L)

  many <- f$trajectoryInspectorStates(1:15, 15:1, max_rows = 12L)
  expect_identical(nrow(many$table), 12L)
  expect_identical(many$more, 3L)
  expect_identical(many$table$level[[1L]], "15")

  empty <- f$trajectoryInspectorStates(character(), numeric())
  expect_identical(empty$states, 0L)
})

test_that("trajectory inspector finds the selected cells by row or by name", {
  f <- trajectory_inspector_functions()
  index <- c(10L, 20L, 30L, 40L)
  expect_identical(
    f$trajectoryInspectorSelectedMask(data.frame(row = c(20, 40, 99)), index),
    c(FALSE, TRUE, FALSE, TRUE)
  )
  expect_identical(
    f$trajectoryInspectorSelectedMask(
      data.frame(selection_key = c("c", "a")),
      index,
      barcodes = c("a", "b", "c", "d")
    ),
    c(TRUE, FALSE, TRUE, FALSE)
  )
  expect_identical(
    f$trajectoryInspectorSelectedMask(data.frame(x = 1), index),
    rep(FALSE, 4L)
  )
  expect_identical(
    f$trajectoryInspectorSelectedMask(NULL, index),
    rep(FALSE, 4L)
  )

  out <- f$trajectoryInspectorSelectionSummary(
    c(TRUE, TRUE, FALSE, FALSE),
    c("a", "a", "b", "b"),
    c(1, 3, 5, 7)
  )
  expect_identical(out$n, 2L)
  expect_identical(out$n_trajectory, 4L)
  expect_equal(out$pseudotime$median, 2)
  expect_equal(out$shares$pct_selected, 100)
  expect_equal(out$shares$pct_shown, 50)
})

test_that("trajectory inspector cards say what they count", {
  f <- trajectory_inspector_functions()
  html <- as.character(f$trajectoryInspectorTrajectoryCard(list(
    method = "monocle2",
    name = "<traj>",
    n = 800L,
    n_total = 1000L,
    pseudotime = f$projectionInspectorNumericSummary(c(0, 5, 10)),
    states = 3L
  )))
  expect_match(html, 'data-card="trajectory"', fixed = TRUE)
  expect_match(html, "&lt;traj&gt;", fixed = TRUE)
  expect_match(html, "80.0%", fixed = TRUE)
  expect_match(html, ">5.00<", fixed = TRUE)

  states <- f$trajectoryInspectorStates(c("1", "2", "2"), c(1, 2, 3))
  html <- as.character(f$trajectoryInspectorStatesCard(states))
  expect_match(html, 'data-level="1"[\\s\\S]*data-level="2"', perl = TRUE)
  expect_match(
    html,
    "of [\\s\\S]{0,10}3[\\s\\S]{0,10} trajectory cells",
    perl = TRUE
  )

  expect_match(
    as.character(f$trajectoryInspectorSelectionCard(NULL)),
    "lasso or box select",
    fixed = TRUE
  )
  selection <- f$trajectoryInspectorSelectionSummary(
    c(TRUE, FALSE, FALSE, FALSE),
    c("a", "a", "b", "b"),
    c(1, 3, 5, 7)
  )
  html <- as.character(f$trajectoryInspectorSelectionCard(selection))
  expect_match(html, "25.0%[\\s\\S]{0,80}of the trajectory", perl = TRUE)
  expect_match(html, "100.0%[\\s\\S]{0,80}50.0%", perl = TRUE)
})

trajectory_inspector_server <- function(calls) {
  function(input, output, session) {
    cells <- data.frame(
      DR_1 = 1:5,
      DR_2 = 5:1,
      pseudotime = c(0, 1, 2, 3, 4),
      state = factor(c("1", "1", "2", "2", "3")),
      cell_index = c(2L, 4L, 6L, 8L, 10L)
    )
    trajectory_cells_reactive <- function(...) {
      calls$n <- calls$n + 1L
      cells
    }
    trajectory_selected_method <- function() "monocle2"
    trajectory_selected_name <- function() "traj"
    viewerProjectionFirstFrameMetadata <- function() data.frame(x = 1:10)
    assignColorsToGroups <- function(table, name) NULL
    cerebro_group_colors <- function(n) {
      c("#aa0000", "#00aa00", "#0000aa")[seq_len(n)]
    }
    viewerCellBarcodesAt <- function(index) paste0("c", index)
    trajectory_projection_selected_cells <- shiny::reactive({
      rows <- input[["test_rows"]]
      if (length(rows)) data.frame(row = rows)
    })
    sys.source(
      viewer_test_path("core", "inspector_cards.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("core", "inspector_groups.R"),
      envir = environment()
    )
    sys.source(
      viewer_test_path("trajectory", "inspector.R"),
      envir = environment()
    )
  }
}

test_that("a closed trajectory inspector reads nothing", {
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(trajectory_inspector_server(calls), {
    expect_error(output$trajectory_inspector_UI)
    session$setInputs(trajectory_inspector_open = FALSE)
    expect_error(output$trajectory_inspector_UI)
    expect_identical(calls$n, 0L)
  })
})

test_that("an open trajectory inspector shows the trajectory and selection", {
  calls <- new.env()
  calls$n <- 0L
  shiny::testServer(trajectory_inspector_server(calls), {
    session$setInputs(trajectory_inspector_open = TRUE)
    html <- output$trajectory_inspector_UI$html
    for (card in c("trajectory", "states", "selection")) {
      expect_match(html, paste0('data-card="', card, '"'), fixed = TRUE)
    }
    expect_match(html, "50.0%", fixed = TRUE)
    expect_match(html, "background:#aa0000", fixed = TRUE)
    expect_match(html, "lasso or box select", fixed = TRUE)

    session$setInputs(test_rows = c(8L, 10L, 3L))
    html <- output$trajectory_inspector_UI$html
    expect_match(html, "40.0%[\\s\\S]{0,80}of the trajectory", perl = TRUE)
    expect_match(html, "Pseudotime of the selection", fixed = TRUE)
  })
})

test_that("the Trajectory plot sits in the inspector layout", {
  page <- viewer_ui_test_pages()$trajectory
  query <- htmltools::tagQuery(page)
  expect_equal(
    query$find("aside#trajectory_inspector.cn-insp-panel")$length(),
    1L
  )
  expect_equal(
    query$find(
      ".cn-insp-main > #trajectory_projection_cell_view_host"
    )$length(),
    1L
  )
  expect_equal(query$find("#trajectory_inspector_UI")$length(), 1L)
  server <- paste(
    readLines(viewer_test_path("trajectory", "server.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(server, '"inspector.R"', fixed = TRUE)
})
