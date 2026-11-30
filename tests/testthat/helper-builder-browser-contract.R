builder_browser_contract_app <- function(
  app_dir,
  contract_version,
  .local_envir = parent.frame()
) {
  stopifnot(contract_version %in% c(0L, 1L))
  app_dir <- normalizePath(app_dir, winslash = "/", mustWork = TRUE)
  source_root <- normalizePath(
    file.path(app_dir, "..", ".."),
    winslash = "/",
    mustWork = TRUE
  )
  source_available <- file.exists(file.path(source_root, "DESCRIPTION")) &&
    dir.exists(file.path(source_root, "R"))
  withr::local_envvar(
    CEREBRO_PACKAGE_SOURCE = if (source_available) {
      source_root
    } else {
      NA_character_
    },
    .local_envir = .local_envir
  )
  fixture_root <- tempfile("builder-contract-")
  fixture_dir <- file.path(fixture_root, "builder")
  viewer_dir <- file.path(dirname(app_dir), "viewer")
  if (!dir.exists(viewer_dir)) {
    stop("Builder Viewer support is unavailable.", call. = FALSE)
  }
  dir.create(fixture_root, recursive = TRUE)
  fs::dir_copy(app_dir, fixture_dir)
  fs::dir_copy(viewer_dir, file.path(fixture_root, "viewer"))
  withr::defer(
    unlink(fixture_root, recursive = TRUE, force = TRUE),
    envir = .local_envir
  )

  prerequisite <- file.path(fixture_dir, "prerequisite.R")
  writeLines(
    c(
      readLines(prerequisite, warn = FALSE),
      "",
      "## Test fixture: fix the active Viewer contract in this process.",
      sprintf(
        "builder_installed_app_contract_version <- function(...) %dL",
        as.integer(contract_version)
      ),
      sprintf(
        "builder_source_app_contract_version <- function(...) %dL",
        as.integer(contract_version)
      )
    ),
    prerequisite
  )
  fixture_dir
}

builder_browser_current_contract_app <- function(
  app_dir,
  .local_envir = parent.frame()
) {
  builder_browser_contract_app(app_dir, 1L, .local_envir)
}

builder_browser_old_contract_app <- function(
  app_dir,
  .local_envir = parent.frame()
) {
  builder_browser_contract_app(app_dir, 0L, .local_envir)
}

## The gallery offers the real data sets only. The synthetic Complete Viewer and
## Trekker examples, which most browser tests need for their attachments, stay in
## the catalog, which the server loads from; this adds the button the gallery
## used to have for them, next to the gallery's own.
builder_browser_add_synthetic_examples_button <- function(
  app,
  timeout = 60000
) {
  app$wait_for_js(
    paste0(
      "(() => { const button = document.querySelector(",
      "'.example-btn[data-ex=example_datasets]'); return button !== null && ",
      "button.getAttribute('aria-disabled') === 'false'; })()"
    ),
    timeout = timeout
  )
  members <- list(
    list(id = "complete_viewer_data", label = "Complete Viewer demo"),
    list(id = "trekker_spatial", label = "Trekker spatial demo"),
    list(id = "spatial_alignment", label = "Visium breast cancer demo")
  )
  app$run_js(sprintf(
    paste0(
      "(() => { const gallery = document.querySelector(",
      "'.example-btn[data-ex=example_datasets]'); ",
      "if (document.querySelector(",
      "'.example-btn[data-ex=complete_viewer_data]')) return; ",
      "const button = gallery.cloneNode(true); ",
      "button.dataset.ex = 'complete_viewer_data'; ",
      "button.dataset.label = 'Complete Viewer demo'; ",
      "button.dataset.examples = %s; ",
      "gallery.parentNode.appendChild(button); })()"
    ),
    jsonlite::toJSON(
      jsonlite::toJSON(members, auto_unbox = TRUE),
      auto_unbox = TRUE
    )
  ))
  invisible(TRUE)
}

builder_browser_wait_for_example_ready <- function(
  app,
  example = "complete_viewer_data",
  timeout = 60000
) {
  stopifnot(
    is.character(example),
    length(example) == 1L,
    !is.na(example),
    grepl("^[A-Za-z0-9_-]+$", example)
  )
  if (identical(example, "complete_viewer_data")) {
    builder_browser_add_synthetic_examples_button(app, timeout)
  }
  app$wait_for_js(
    sprintf(
      paste0(
        "(() => { const button = document.querySelector(",
        "'.example-btn[data-ex=%s]'); return button !== null && ",
        "button.disabled === false && ",
        "button.getAttribute('aria-disabled') === 'false'; })()"
      ),
      example
    ),
    timeout = timeout
  )
  invisible(TRUE)
}

builder_browser_click_dynamic <- function(app, selector) {
  stopifnot(
    is.character(selector),
    length(selector) == 1L,
    !is.na(selector),
    nzchar(selector)
  )
  selector_json <- jsonlite::toJSON(selector, auto_unbox = TRUE)
  app$run_js(sprintf(
    paste0(
      "(() => { const node = document.querySelector(%s); ",
      "if (node === null) throw new Error('Dynamic action is unavailable: ' + %s); ",
      "node.click(); })()"
    ),
    selector_json,
    selector_json
  ))
  invisible(TRUE)
}

## Checking a dataset can keep Shiny busy for more than 10 s on a busy CI
## runner, and wait_for_idle() then fails with "An error occurred while
## waiting for Shiny to be stable".
builder_browser_check_all_datasets <- function(app, timeout = 60000) {
  for (attempt in seq_len(20L)) {
    can_continue <- app$get_js(paste0(
      "document.getElementById('continue_to_review') !== null && ",
      "document.getElementById('continue_to_review').disabled === false"
    ))
    if (isTRUE(can_continue)) {
      return(invisible(TRUE))
    }
    app$wait_for_js(
      paste0(
        "document.getElementById('complete_dataset_check') !== null && ",
        "document.getElementById('complete_dataset_check').disabled === false"
      ),
      timeout = timeout
    )
    organism_missing <- app$get_js(paste0(
      "document.getElementById('core-organism').selectize.getValue() === ''"
    ))
    if (isTRUE(organism_missing)) {
      builder_browser_click_dynamic(app, "#complete_dataset_check")
      app$wait_for_js(
        paste0(
          "(() => { const box = document.getElementById('core-organism')",
          ".closest('.shiny-input-container').getBoundingClientRect(); ",
          "return box.top >= 0 && box.bottom <= window.innerHeight; })()"
        ),
        timeout = timeout
      )
      app$run_js(
        "document.getElementById('core-organism').selectize.setValue('hg');"
      )
      app$wait_for_idle(timeout = timeout)
    }
    builder_browser_click_dynamic(app, "#complete_dataset_check")
    app$wait_for_idle(timeout = timeout)
  }
  stop("Datasets did not become checked.", call. = FALSE)
}

builder_browser_dismiss_project_offer <- function(app, timeout = 60000) {
  app$wait_for_js(
    paste0(
      "document.querySelector('.ds--client-upload') === null && ",
      "document.querySelector('.ds--import') === null"
    ),
    timeout = timeout
  )
  offered <- app$get_js(paste0(
    "document.querySelector('#shiny-modal .modal-title') !== null && ",
    "document.querySelector('#shiny-modal .modal-title')",
    ".textContent.trim() === 'Save this project'"
  ))
  if (isTRUE(offered)) {
    builder_browser_click_dynamic(app, "#shiny-modal [data-dismiss=modal]")
    app$wait_for_js(
      "document.getElementById('shiny-modal') === null",
      timeout = timeout
    )
  }
  invisible(TRUE)
}

builder_expect_clean_browser_logs <- function(app) {
  logs <- app$get_logs()
  failures <- logs[
    as.character(logs$location) == "chromote" &
      tolower(as.character(logs$level)) %in%
        c("error", "warning", "assert", "throw"),
    ,
    drop = FALSE
  ]
  expect_identical(
    nrow(failures),
    0L,
    info = paste(failures$message, collapse = "\n")
  )
}
