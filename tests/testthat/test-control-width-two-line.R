test_that("a field of two-line options is as wide as its names", {
  settings <- paste(
    readLines(viewer_test_path("hla_tcr_motifs", "settings.R"), warn = FALSE),
    collapse = "\n"
  )
  ## The chosen option, drawn as its name only, says the field is two-line.
  expect_match(
    settings,
    "item: function\\(item, escape\\)[\\s\\S]{0,120}data-two-line",
    perl = TRUE
  )

  js <- paste(
    readLines(viewer_test_path("www", "control-width.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(js, 'querySelector("[data-two-line]")', fixed = TRUE)
  ## The name sizes the field; the open list sizes itself (below).
  expect_match(
    js,
    paste0(
      'split\\("\\|"\\);[\\s\\S]{0,40}longest = Math\\.max\\(longest, ',
      "textWidth\\(parts\\[0\\], font\\)\\)"
    ),
    perl = TRUE
  )
  expect_false(grepl("--cerebro-fit-list", js, fixed = TRUE))
})

test_that("no dropdown cuts an option short", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Every open list is as wide as its longest option, never narrower than
  ## its field and never wider than the window.
  expect_match(
    css,
    paste0(
      "body \\.selectize-control > \\.selectize-dropdown \\{",
      "[\\s\\S]{0,40}width: max-content !important;",
      "[\\s\\S]{0,40}min-width: 100%;",
      "[\\s\\S]{0,40}max-width: min\\(560px, calc\\(100vw - 24px\\)\\);"
    ),
    perl = TRUE
  )
  ## An option longer than that wraps instead of ending in an ellipsis.
  expect_match(
    css,
    paste0(
      "body \\.selectize-dropdown \\.option \\{[^}]{0,200}",
      "white-space: normal;[^}]{0,80}overflow-wrap: anywhere;"
    ),
    perl = TRUE
  )

  ## A list opened near the right edge moves left to stay in the window.
  js <- paste(
    readLines(viewer_test_path("www", "control-width.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    js,
    paste0(
      'instance\\.on\\("dropdown_open"[\\s\\S]{0,200}',
      "getBoundingClientRect\\(\\)\\.right - \\(window\\.innerWidth - 12\\)",
      "[\\s\\S]{0,80}marginLeft = -Math\\.ceil\\(over\\)"
    ),
    perl = TRUE
  )
})
