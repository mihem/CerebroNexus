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
  ## The name sizes the field; the explanation sizes only the open list.
  expect_match(
    js,
    paste0(
      'split\\("\\|"\\);[\\s\\S]{0,40}longest = Math\\.max\\(longest, ',
      "textWidth\\(parts\\[0\\], font\\)\\)"
    ),
    perl = TRUE
  )
  expect_match(js, 'setProperty("--cerebro-fit-list"', fixed = TRUE)
  expect_match(js, 'removeProperty("--cerebro-fit-list")', fixed = TRUE)

  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    paste0(
      '\\.form-group\\[style\\*="--cerebro-fit-list"\\] \\.selectize-dropdown \\{',
      "\\s*width: var\\(--cerebro-fit-list\\) !important;\\s*min-width: 100%;"
    ),
    perl = TRUE
  )
})
