## A multi-select field with two or more items collapses to its first chip and
## a count (multiselect.js). Removing an item, with the real mouse, must leave
## exactly the other items:
## - the cross in the Chosen list removes its item on mousedown; the list then
##   goes away (one item left) and an option moves under the pointer. Selectize
##   chooses an option on "mouseup click", and only the click was dropped, so
##   the option under the pointer was added in place of the removed item;
## - the cross on the field's own chip did nothing: the mousedown opened the
##   field, which hides its chips, so the click never reached the cross.

chosen_remove_page <- function() {
  skip_if_no_chrome()
  browser <- chromote::ChromoteSession$new(width = 1000, height = 800)
  evaluate <- function(code) {
    result <- browser$Runtime$evaluate(
      expression = code,
      awaitPromise = TRUE,
      returnByValue = TRUE
    )
    if (!is.null(result$exceptionDetails)) {
      stop(
        result$exceptionDetails$exception$description %||%
          result$exceptionDetails$text,
        call. = FALSE
      )
    }
    result$result$value
  }
  read_js <- function(path) {
    paste(readLines(path, warn = FALSE), collapse = "\n")
  }
  style <- function(path) {
    evaluate(sprintf(
      "{const s=document.createElement('style');s.textContent=%s;document.head.append(s);}",
      jsonlite::toJSON(read_js(path), auto_unbox = TRUE)
    ))
  }
  shared <- system.file("www/shared", package = "shiny")
  evaluate(read_js(file.path(shared, "jquery.js")))
  evaluate(read_js(file.path(shared, "selectize", "js", "selectize.min.js")))
  style(file.path(shared, "selectize", "css", "selectize.bootstrap3.css"))
  style(viewer_test_path("www", "custom.css"))
  ## The Viewer's gene field: created options, a cross on each chip.
  evaluate(paste0(
    "document.body.innerHTML = '<div style=\"width:220px;margin:40px\">",
    "<select id=\"expression_genes_input\" multiple></select></div>';",
    "$('#expression_genes_input').selectize({maxOptions: 1000, create: true,",
    "  plugins: ['remove_button'],",
    "  options: Array.from({length: 60}, (_, i) => ({value: 'G' + i, text: 'G' + i}))});",
    "void 0;"
  ))
  evaluate(read_js(viewer_test_path("www", "multiselect.js")))
  evaluate(paste0(
    "new Promise(resolve => { document.dispatchEvent(new Event('shiny:connected'));",
    "  setTimeout(resolve, 50); })"
  ))
  ## A press and release at the centre of the first visible match, as a hand
  ## does: the button is held a moment, and the page may change in between.
  press <- function(selector) {
    at <- evaluate(sprintf(
      paste0(
        "(() => { const e = Array.from(document.querySelectorAll(%s)).find(e => {",
        "  const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; });",
        "  if (!e) return null; const r = e.getBoundingClientRect();",
        "  return {x: r.left + r.width / 2, y: r.top + r.height / 2}; })()"
      ),
      jsonlite::toJSON(selector, auto_unbox = TRUE)
    ))
    expect_false(is.null(at), info = selector)
    browser$Input$dispatchMouseEvent(type = "mouseMoved", x = at$x, y = at$y)
    browser$Input$dispatchMouseEvent(
      type = "mousePressed",
      x = at$x,
      y = at$y,
      button = "left",
      clickCount = 1
    )
    Sys.sleep(0.1)
    browser$Input$dispatchMouseEvent(
      type = "mouseReleased",
      x = at$x,
      y = at$y,
      button = "left",
      clickCount = 1
    )
    Sys.sleep(0.3)
  }
  value <- function() {
    unlist(evaluate(
      "document.getElementById('expression_genes_input').selectize.getValue()"
    ))
  }
  choose <- function(values) {
    evaluate(sprintf(
      paste0(
        "(() => { const s = document.getElementById('expression_genes_input').selectize;",
        "  s.blur(); s.setValue(%s); })()"
      ),
      jsonlite::toJSON(values)
    ))
    Sys.sleep(0.2)
  }
  list(
    browser = browser,
    evaluate = evaluate,
    press = press,
    value = value,
    choose = choose
  )
}

test_that("the cross in the Chosen list removes its item and chooses nothing", {
  page <- chosen_remove_page()
  on.exit(page$browser$close(), add = TRUE)

  page$choose(c("G1", "G2"))
  page$press(".cerebro-ms-more")
  expect_true(page$evaluate(
    "!!document.querySelector('.cerebro-ms-chosen [data-remove=\"G2\"]')"
  ))
  ## The last chip but one: the list goes away and the options move up.
  page$press(".cerebro-ms-chosen [data-remove='G2']")
  expect_identical(page$value(), "G1")

  ## Three items: the list stays, one item goes.
  page$choose(c("G1", "G2", "G3"))
  page$press(".cerebro-ms-more")
  page$press(".cerebro-ms-chosen [data-remove='G3']")
  expect_identical(page$value(), c("G1", "G2"))
})

test_that("the cross on the field's chip removes its item while others are hidden", {
  page <- chosen_remove_page()
  on.exit(page$browser$close(), add = TRUE)

  page$choose(c("G1", "G2"))
  page$press(".selectize-input > .item > .remove")
  expect_identical(page$value(), "G2")

  page$choose(c("G1", "G2", "G3"))
  page$press(".selectize-input > .item > .remove")
  expect_identical(page$value(), c("G2", "G3"))
})
