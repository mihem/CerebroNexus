test_that("a local shortcut can be removed and undone without changing the cohort", {
  skip_if_demo_data_missing()
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  inst <- viewer_app_test_path()
  suppressWarnings(shinytest2::local_app_support(inst))
  app <- shinytest2::AppDriver$new(
    inst,
    name = "linked_shortcuts",
    height = 900,
    width = 1450,
    load_timeout = 90000
  )
  withr::defer(app$stop())
  app$wait_for_js(
    "Shiny.shinyapp.$inputValues.crb_file_selector !== undefined",
    timeout = 60000
  )
  app$set_inputs(crb_file_selector = "Mouse brain (Trekker)", wait_ = FALSE)
  app$wait_for_idle(timeout = 60000)
  app$click(selector = 'a[href="#shiny-tab-coordinated_views"]')
  app$wait_for_js(
    "!!document.querySelector('.cv-library-launch')",
    timeout = 60000
  )
  app$click(selector = ".cv-library-launch")
  app$run_js(paste0(
    "const d=document.querySelector('.cv-library-dialog');",
    "d.querySelector('[aria-label=Field]').value='cell_barcode';",
    "d.querySelector('[aria-label=Operator]').value='!=';",
    "d.querySelector('[aria-label=Value]').value='__not_a_barcode__';",
    "d.querySelector('[placeholder=\"Selection name\"]').value='All nuclei';",
    "d.querySelector('.primary').click();"
  ))
  app$wait_for_js(
    "!!document.querySelector('.cv-chip-remove') && !document.querySelector('.cv-library-dialog').open",
    timeout = 30000
  )
  count <- "window.cerebroLinkedViewsState.summary().selectedCells"
  selected <- app$get_js(count)
  expect_gt(selected, 0)
  app$run_js("document.querySelector('.cv-library-chip').focus()")
  app$wait_for_js(
    "getComputedStyle(document.querySelector('.cv-chip-remove')).opacity === '1'"
  )
  app$click(selector = ".cv-chip-remove")
  app$wait_for_js("!!document.querySelector('.cv-library-toast button')")
  expect_false(app$get_js("!!document.querySelector('.cv-chip-remove')"))
  expect_equal(app$get_js(count), selected)
  app$click(selector = ".cv-library-toast button")
  app$wait_for_js("!!document.querySelector('.cv-chip-remove')")
  expect_equal(app$get_js(count), selected)
})
