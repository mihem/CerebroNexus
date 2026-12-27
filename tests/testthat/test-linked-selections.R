test_that("selection conditions use full precision, preserve missingness and pack in cell order", {
  env <- new.env()
  sys.source(viewer_test_path("coordinated_views", "selections.R"), env)
  term <- function(kind, field, op, value) {
    list(kind = kind, field = field, op = op, value = value)
  }
  metadata <- function(name) {
    list(group = factor(c("a", "b", NA, "a")), x = c(1, 2, 3, 4))[[name]]
  }
  gene <- function(name) if (name == "G") c(0, 0.00001, 2, NA_real_)
  evaluate <- function(..., mode = "all") {
    env$cv_selection_eval(
      list(mode = mode, terms = list(...)),
      4,
      metadata,
      gene
    )
  }
  g <- term("gene", "G", ">", "0")
  m <- term("meta", "group", "!=", "a")
  expect_equal(which(evaluate(g, m)), 2L)
  expect_equal(which(evaluate(g, m, mode = "any")), 2:3)
  expect_equal(which(evaluate(term("meta", "x", "<=", "2"))), 1:2)
  expect_error(evaluate(term("gene", "missing", "==", "1")), "unavailable")
  expect_error(evaluate(term("gene", "G", "==", "x")), "number")
  expect_error(evaluate(term("meta", "group", ">", "a")), "categorical")
  expect_error(evaluate(term("meta", "x", "invalid", "1")), "Unsupported")
  expect_error(evaluate(), "conditions")
  expect_identical(
    base64enc::base64decode(env$cv_selection_bits(c(
      TRUE,
      rep(FALSE, 7),
      TRUE
    ))),
    as.raw(c(1, 1))
  )
})

test_that("selection snapshots preserve membership and set operations mask padding", {
  expect_node_fixture(
    "linked-selections.js",
    viewer_test_path("www", "linked-selections.js"),
    pass = "PASS saved selections"
  )
})
