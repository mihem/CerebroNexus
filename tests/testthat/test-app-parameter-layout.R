test_that("parameter bars use available width and wrap without losing controls", {
  skip_if_demo_data_missing()
  skip_if_not_installed("scRepertoire")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("shinycssloaders")
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  app_dir <- viewer_app_test_path()
  suppressWarnings(shinytest2::local_app_support(app_dir))
  app <- shinytest2::AppDriver$new(
    app_dir,
    name = "parameter_layout",
    width = 1440,
    height = 950,
    load_timeout = 60000
  )
  withr::defer(app$stop())
  ## set_window_size() waits for Shiny to stay idle for half a second after
  ## every resize. The checks below sample the layout until it stops moving,
  ## so only let the browser process the resize and paint before sampling.
  resize <- function(width) {
    app$set_window_size(width = width, height = 950, wait = FALSE)
    app$get_js(paste0(
      "new Promise(resolve => requestAnimationFrame(() => ",
      "requestAnimationFrame(() => resolve(true))))"
    ))
  }
  probe <- paste(
    readLines(test_path("fixtures", "parameter-layout.js")),
    collapse = "\n"
  )
  artifacts <- Sys.getenv("CEREBRO_LAYOUT_ARTIFACTS")
  if (nzchar(artifacts)) {
    dir.create(artifacts, recursive = TRUE, showWarnings = FALSE)
  }
  pages <- c(
    overview = "PBMC - Full (T+B)",
    groups = "PBMC - Full (T+B)",
    coordinated_views = "PBMC - Full (T+B)",
    geneExpression = "PBMC - Full (T+B)",
    trajectory = "PBMC - Full (T+B)",
    immune_repertoire = "PBMC - Full (T+B)",
    spatial = "Mouse brain (Visium)",
    trekker = "Mouse brain (Trekker)",
    hla_tcr_motifs = "HLA & TCR"
  )
  previous <- pages[[1]]
  measure <- function(page, suffix = page) {
    for (width in c(1440, 760, 390)) {
      resize(width)
      expression <- sprintf(
        "(%s)(%s)",
        probe,
        jsonlite::toJSON(page, auto_unbox = TRUE)
      )
      app$run_js("window.previousParameters=null;window.stableParameters=0")
      app$wait_for_js(
        sprintf(
          paste0(
            "(() => {const next=JSON.stringify(%s);",
            "stableParameters=next===previousParameters?stableParameters+1:0;",
            "previousParameters=next;return stableParameters>=3;})()"
          ),
          expression
        ),
        interval = 100
      )
      layout <- app$get_js(expression)
      label <- paste(suffix, width)
      expect_gt(layout$count, 0, label = label)
      expect_false(layout$overflow, info = label)
      expect_false(layout$overlap, info = label)
      expect_true(layout$inputsFillFields, info = label)
      if (page == "geneExpression") {
        expect_identical(layout$geneVisible, suffix != "rgb", info = label)
        expect_identical(layout$rgbVisible, suffix == "rgb", info = label)
        if (suffix != "rgb" && width == 1440) {
          ## The gene field is as wide as what it shows (control-width.js),
          ## never narrower than the toolbar's minimum field width.
          expect_gte(layout$geneWidth, 139, label = label)
          expect_equal(layout$fieldRows, 1, info = label)
        }
      }
      if (nzchar(artifacts)) {
        shot <- app$get_chromote_session()$Page$captureScreenshot(
          format = "png"
        )
        writeBin(
          jsonlite::base64_dec(shot$data),
          file.path(artifacts, paste0(suffix, "-", width, ".png"))
        )
      }
    }
    resize(1440)
  }
  for (page in names(pages)) {
    if (pages[[page]] != previous) {
      app$set_inputs(crb_file_selector = pages[[page]])
      app$wait_for_js(
        "document.getElementById('cerebro-dataset-loading').hidden",
        timeout = 60000
      )
      previous <- pages[[page]]
    }
    selector <- paste0('a[href="#shiny-tab-', page, '"]')
    app$wait_for_js(
      sprintf(
        "document.querySelector('%s')?.getClientRects().length > 0",
        selector
      ),
      timeout = 30000
    )
    app$click(selector = selector)
    app$wait_for_js(
      sprintf(
        paste0(
          "Array.from(document.querySelectorAll(",
          "'#shiny-tab-%s .cerebro-viz-primary .form-group, #shiny-tab-%s .cv-filters .cv-ctl, ",
          "#shiny-tab-%s .cerebro-groups-controls .form-group'))",
          ".some(e=>e.getBoundingClientRect().width>0)"
        ),
        page,
        page,
        page
      ),
      timeout = 30000
    )
    app$wait_for_idle(timeout = 30000)
    if (page == "geneExpression") {
      viewer_set_selectize(
        app,
        "expression_genes_input",
        c("MS4A1", "CD3D", "CD79A", "CD3E")
      )
      app$set_inputs(
        expression_projection_genes_in_separate_panels = "separate"
      )
      expect_identical(
        unlist(app$get_js(paste0(
          "Array.from(document.querySelectorAll(",
          "'#expression_genes_input + .selectize-control .item')).map(e=>e.firstChild.textContent)"
        ))),
        c("MS4A1", "CD3D", "CD79A", "CD3E")
      )
    }
    measure(page)
    if (page == "geneExpression") {
      app$set_inputs(expression_projection_genes_in_separate_panels = "rgb")
      measure(page, "rgb")
      app$set_inputs(
        expression_projection_genes_in_separate_panels = "separate"
      )
      expect_identical(
        unlist(app$get_js(
          "document.getElementById('expression_genes_input').selectize.getValue()"
        )),
        c("MS4A1", "CD3D", "CD79A", "CD3E")
      )
    }
    if (page == "groups") {
      next
    }
    ## Resizes and display-mode changes can still have reactive UI updates in
    ## flight. Let them settle before opening an overlay that those updates
    ## would otherwise close or replace.
    app$wait_for_idle(timeout = 30000)
    app$click(selector = paste0('#shiny-tab-', page, ' .cerebro-more-btn'))
    app$wait_for_js(
      "!!document.querySelector('.cerebro-settings-drawer.is-open')"
    )
    for (width in c(1440, 390)) {
      resize(width)
      app$wait_for_js(paste0(
        "(() => {const drawer=document.querySelector('.cerebro-settings-drawer.is-open');",
        "if(!drawer)return false;",
        "const fields=Array.from(drawer.querySelectorAll('.form-group')).filter(e=>e.getClientRects().length);",
        "const bounds=drawer.getBoundingClientRect();return fields.length>0 && fields.every(e=>{",
        "const r=e.getBoundingClientRect();return r.left>=bounds.left && r.right<=bounds.right;});})()"
      ))
      expect_true(
        app$get_js(paste0(
          "Array.from(document.querySelectorAll('.cerebro-settings-drawer.is-open .selectize-control'))",
          ".filter(e=>e.getClientRects().length).every(e=>Math.abs(e.clientWidth-e.closest('.form-group').clientWidth)<2)"
        )),
        info = paste(page, "settings", width)
      )
      if (nzchar(artifacts)) {
        shot <- app$get_chromote_session()$Page$captureScreenshot(
          format = "png"
        )
        writeBin(
          jsonlite::base64_dec(shot$data),
          file.path(artifacts, paste0(page, "-settings-", width, ".png"))
        )
      }
    }
    app$click(
      selector = '.cerebro-settings-drawer.is-open .cerebro-settings-close'
    )
    resize(1440)
  }
})
