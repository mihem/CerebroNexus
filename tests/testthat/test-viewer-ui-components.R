test_that("visualization toolbars render their selection status and actions", {
  pages <- viewer_ui_test_pages()
  for (page in names(pages)) {
    ui <- htmltools::tagQuery(pages[[page]])
    toolbar <- ui$find(
      if (page == "coordinated_views") ".cv-topbar" else ".cerebro-viz-toolbar"
    )
    expect_equal(toolbar$length(), 1L, info = page)
    status <- switch(
      page,
      immune_repertoire = "#ir_selection_status_UI",
      coordinated_views = "#cv-selbar",
      ".cerebro-selection-status-slot"
    )
    ## One bar holds the title and the controls; the selection status floats
    ## over the plot, not in the toolbar.
    bar <- ui$find(".cn-page-bar")
    expect_equal(bar$length(), 1L, info = page)
    expect_equal(bar$find("h1")$length(), 1L, info = page)
    expect_equal(bar$find(".cerebro-toolbar-actions")$length(), 1L, info = page)
    expect_equal(
      ui$find(".cn-plot-actionbar")$find(status)$length(),
      1L,
      info = page
    )
    expect_equal(toolbar$find(status)$length(), 0L, info = page)
    ## A single plot and its legend share one card (Linked views keeps a card
    ## per panel).
    if (page != "coordinated_views") {
      expect_gte(
        ui$find(".cerebro-cell-view-surface.cn-plot-card")$length(),
        1L,
        label = page
      )
    }

    actions <- toolbar$find(".cerebro-toolbar-actions")
    expect_equal(actions$length(), 1L, info = page)
    settings <- actions$find("button.cerebro-more-btn")$selectedTags()
    expect_equal(length(settings), 1L, info = page)
    target <- settings[[1L]]$attribs[["aria-controls"]]
    # Trekker deliberately opens the drawer owned by Linked views.
    drawer_page <- if (page == "trekker") {
      pages$coordinated_views
    } else {
      pages[[page]]
    }
    expect_equal(
      htmltools::tagQuery(drawer_page)$find(paste0("#", target))$length(),
      1L,
      info = page
    )
    expect_identical(
      settings[[1L]]$attribs[["data-cerebro-drawer-target"]],
      target
    )
    drawer <- htmltools::tagQuery(drawer_page)$find(paste0("#", target))
    expect_identical(drawer$selectedTags()[[1L]]$attribs$role, "dialog")
    expect_identical(
      drawer$selectedTags()[[1L]]$attribs[["aria-hidden"]],
      "true"
    )

    share <- actions$find("button.cerebro-toolbar-share")$selectedTags()
    expect_equal(length(share), if (page == "trekker") 0L else 1L, info = page)
    if (length(share)) {
      # The initial markup must not offer an export before a plot is ready.
      expect_identical(share[[1L]]$attribs[["aria-disabled"]], "true")
      expect_identical(share[[1L]]$attribs$disabled, "disabled")
      expect_identical(
        share[[1L]]$attribs[["aria-controls"]],
        "cv-config-dialog"
      )
    }
  }
})

test_that("Linked views renders its heading and status outside the canvases", {
  ui <- htmltools::tagQuery(viewer_ui_test_pages()$coordinated_views)
  expect_equal(ui$find("h1")$length(), 1L)
  expect_equal(ui$find("#cv-meta")$length(), 1L)
  expect_equal(ui$find(".cn-page-bar #cv-meta")$length(), 1L)
  expect_equal(ui$find(".cn-plot-actionbar #cv-selbar")$length(), 1L)
  expect_equal(ui$find(".cv-panes #cv-selbar")$length(), 0L)
  expect_gt(ui$find(".cv-pane")$length(), 0L)
  expect_equal(
    ui$find(".cv-pane.cv-hidden")$length(),
    ui$find(".cv-pane")$length()
  )
  expect_equal(ui$find(".cv-resize-handle")$length(), 0L)
})

test_that("Linked settings expose the shared display and data controls", {
  ui <- htmltools::tagQuery(viewer_ui_test_pages()$coordinated_views)
  drawer <- ui$find("#cv-more")
  expect_equal(drawer$length(), 1L)
  for (id in c(
    "cv-labels",
    "cv-borders",
    "cv-square-plots",
    "cv-ps",
    "cv-opacity",
    "cv-pct",
    "cv-dissolve",
    "cv-niche",
    "cv-clip"
  )) {
    expect_equal(drawer$find(paste0("#", id))$length(), 1L, info = id)
  }
  html <- as.character(drawer$selectedTags()[[1]])
  for (label in c(
    "Background image",
    "Appearance",
    "Data",
    "Spatial mapping",
    "Group filters",
    "Colour range"
  )) {
    expect_match(html, label, fixed = TRUE)
  }
  share <- ui$find("#cv-config-open")$selectedTags()[[1]]
  expect_identical(share$attribs[["data-view-id"]], "linked_views")
})

test_that("an empty view shows a quiet message and no selection hint", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    paste0(
      "\\.cerebro-cell-view-host\\.cerebro-view-terminal ~ ",
      "\\.cn-plot-actionbar \\{ display: none; \\}"
    ),
    perl = TRUE
  )
  empty <- regmatches(
    css,
    regexpr(
      "\\.cerebro-local-feedback\\.is-empty \\{[^}]*\\}",
      css,
      perl = TRUE
    )
  )
  expect_match(empty, "border-color: var(--c-border);", fixed = TRUE)
  expect_match(empty, "color: var(--c-text-2);", fixed = TRUE)
  expect_no_match(empty, "amber", fixed = TRUE)
})

test_that("Linked views fields never scroll sideways", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    paste0(
      "\\.cn-page-bar-linked \\.cv-topbar \\.selectize-control ",
      "\\.selectize-input \\{\\s*overflow: visible !important;"
    ),
    perl = TRUE
  )
  ## Its meta line stays visible: cell_views.js reads it to know the
  ## workspace is on screen.
  expect_match(
    css,
    "\\.cn-page-bar-linked \\.cerebro-viz-page-meta \\{\\s*display: block;",
    perl = TRUE
  )
})

test_that("tool pages and About take the page bar and the card layout", {
  for (page in c("color_management", "gene_id_conversion")) {
    ui <- paste(
      readLines(viewer_test_path(page, "UI.R"), warn = FALSE),
      collapse = "\n"
    )
    expect_match(
      ui,
      'class = "cn-page-bar",[\\s\\S]{0,40}cerebroVizPageHeader\\(',
      perl = TRUE,
      info = page
    )
  }
  gid <- paste(
    readLines(viewer_test_path("gene_id_conversion", "UI.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    gid,
    'class = "cerebro-viz-primary",[\\s\\S]{0,40}"geneIdConversion_organism"',
    perl = TRUE
  )

  about <- paste(
    readLines(viewer_test_path("about", "server.R"), warn = FALSE),
    collapse = "\n"
  )
  for (part in c("cn-about-hero", "cn-about-version", "cn-about-grid")) {
    expect_match(about, part, fixed = TRUE)
  }
  ## A link ends where its sentence's punctuation begins.
  expect_match(about, '.noWS = "outside"', fixed = TRUE)
})

test_that("a result page's bar is as low as its pills", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## The loading room of the controls (min-height 90 px) and their margin
  ## below would make the bar twice as tall as the plot pages' bar.
  expect_match(
    css,
    paste0(
      "\\.cn-page-bar \\.cerebro-result-controls:not\\(:empty\\),\\s*",
      "body \\.cn-page-bar \\.cerebro-groups-controls:not\\(:empty\\) \\{",
      "\\s*min-height: 0;\\s*margin-bottom: 0;"
    ),
    perl = TRUE
  )
})

test_that("the bar shows the title only while the sidebar is out of view", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Screen readers keep the heading; the eye gets it back when the sidebar
  ## is collapsed or the page is in full screen (or fills the window).
  expect_match(
    css,
    paste0(
      "\\.cn-page-bar \\.cerebro-viz-page-heading h1 \\{\\s*",
      "position: absolute;\\s*width: 1px;"
    ),
    perl = TRUE
  )
  for (state in c(
    "body\\.sidebar-collapse \\.cn-page-bar",
    "\\.tab-pane:fullscreen \\.cn-page-bar",
    "\\.tab-pane\\.cn-page-maximized \\.cn-page-bar"
  )) {
    expect_match(
      css,
      paste0(state, " \\.cerebro-viz-page-heading h1"),
      perl = TRUE,
      info = state
    )
  }
  ## Info sits with the actions: the switch, info, then Share and Settings.
  expect_match(
    css,
    "body \\.cn-page-bar \\.cerebro-page-info-btn \\{\\s*order: 5;",
    perl = TRUE
  )
  ## A chosen segment looks like the subgroup rail's chosen chip.
  expect_match(
    css,
    paste0(
      "body \\.cerebro-layout-segments button\\[aria-pressed=\"true\"\\],",
      "[\\s\\S]{0,200}color: var\\(--c-amber-700\\);"
    ),
    perl = TRUE
  )

  ## Its accessible name says what it is about, without the title beside it.
  ui <- paste(
    readLines(viewer_test_path("shiny_UI.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_equal(
    lengths(regmatches(
      ui,
      gregexpr("`aria-label` = paste\\(\"About\", title\\)", ui, perl = TRUE)
    )),
    2L
  )
})

test_that("Groups takes the bar, and several plots each get a card", {
  groups <- paste(
    readLines(viewer_test_path("groups", "UI.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    groups,
    paste0(
      'class = "cn-page-bar cn-page-bar-result",[\\s\\S]{0,200}',
      '"groups_controls_UI",\\s*class = "cerebro-groups-controls cerebro-viz-primary"'
    ),
    perl = TRUE
  )

  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  several <- "\\.cn-plot-card:has\\(\\.cv-pane:not\\(\\.cv-hidden\\) ~ \\.cv-pane:not\\(\\.cv-hidden\\)\\)"
  ## The outer card steps back and each plot is a card.
  expect_match(
    css,
    paste0(several, " \\{\\s*padding: 0;\\s*background: transparent;"),
    perl = TRUE
  )
  expect_match(
    css,
    paste0(
      several,
      " \\.cv-pane:not\\(\\.cv-hidden\\) \\{[^}]*box-shadow: inset 0 0 0 1px var\\(--c-border\\);"
    ),
    perl = TRUE
  )
  ## One plot has nothing to enlarge.
  expect_match(
    css,
    paste0(
      "\\.cn-plot-card:not\\(:has\\(\\.cv-pane:not\\(\\.cv-hidden\\) ~ ",
      "\\.cv-pane:not\\(\\.cv-hidden\\)\\)\\) \\.cv-pane-head \\.cv-focus-btn \\{",
      "\\s*display: none !important;"
    ),
    perl = TRUE
  )

  ## A scale shared by several genes is not named after the first one.
  js <- paste(
    readLines(viewer_test_path("www", "cell_views.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(js, "shared scale' : fld.label", fixed = TRUE)
})

test_that("a single plot starts right under its legend", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Its empty header row takes no height (it overlays the plot's top edge).
  expect_match(
    css,
    paste0(
      "\\.cn-plot-card:not\\(:has\\(\\.cv-pane:not\\(\\.cv-hidden\\) ~ ",
      "\\.cv-pane:not\\(\\.cv-hidden\\)\\)\\) \\.cv-pane:not\\(\\.cv-hidden\\) > ",
      "\\.cv-pane-head \\{\\s*position: absolute;"
    ),
    perl = TRUE
  )
})

test_that("a legend of more than 30 entries shows three and Show more", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Collapsed: entries from the fourth on are hidden, in both legends.
  expect_match(
    css,
    paste0(
      "\\.cv-legend\\.cv-legend-long:not\\(\\.cv-legend-open\\) > ",
      "\\.cv-lg:nth-of-type\\(n\\+4\\),\\s*",
      "body \\.cn-figure-legend\\.cn-figure-legend-long:not\\(",
      "\\.cn-figure-legend-open\\) > \\.cn-lg:nth-of-type\\(n\\+4\\) \\{",
      "\\s*display: none;"
    ),
    perl = TRUE
  )
  js <- paste(
    readLines(viewer_test_path("www", "cell_views.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(js, "var LEGEND_LONG = 30,", fixed = TRUE)
  expect_match(
    js,
    "legendOpen ? 'Show less' : 'Show more'",
    fixed = TRUE
  )
})

test_that("the Linked views hint shows until it is closed", {
  ui <- htmltools::tagQuery(viewer_ui_test_pages()$coordinated_views)
  close <- ui$find("#cv-workspace-guide > #cv-workspace-close")
  expect_equal(close$length(), 1L)
  expect_identical(
    close$selectedTags()[[1L]]$attribs[["aria-label"]],
    "Close this hint"
  )
  js <- paste(
    readLines(viewer_test_path("www", "cell_views.js"), warn = FALSE),
    collapse = "\n"
  )
  ## Only the close is remembered (not the showing); nothing floats over
  ## the plots while a view is enlarged (its Restore button goes back).
  expect_match(
    js,
    "var GUIDE_CLOSED_KEY = 'cerebro_linked_guide_closed';",
    fixed = TRUE
  )
  expect_match(
    js,
    "guideClosed = true;\n    try { window.localStorage.setItem(GUIDE_CLOSED_KEY, '1');",
    fixed = TRUE
  )
  expect_no_match(js, "GUIDE_SEEN_KEY", fixed = TRUE)
  expect_match(
    js,
    "revealEl(guide, !!D && !active && !focusPanel && !guideClosed);",
    fixed = TRUE
  )
})

test_that("charts take the window's height unless given their own", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## The base rule of every summary chart (cerebro-charts.js); a chart with
  ## an inline height (Immune repertoire's fill their box) keeps it.
  expect_match(
    css,
    paste0(
      "\\.cerebro-chart \\{\\s*position: relative;\\s*display: flex;\\s*",
      "height: max\\(400px, calc\\(100vh - 304px\\)\\);"
    ),
    perl = TRUE
  )
  expect_no_match(css, "#shiny-tab-groups .cerebro-chart {", fixed = TRUE)
})

test_that("a phone gets the menu button and bar-sized switches", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## The desktop's round edge button is undone on a phone, after it.
  edge <- regexpr(
    "html body\\.skin-blue \\.main-header \\.navbar \\.sidebar-toggle \\{\\s*top: [^;]+;\\s*left: 214px;",
    css,
    perl = TRUE
  )
  phone <- regexpr(
    paste0(
      "@media \\(max-width: 767px\\) \\{\\s*",
      "html body\\.skin-blue \\.main-header \\.navbar \\.sidebar-toggle,\\s*",
      "html body\\.skin-blue\\.sidebar-collapse \\.main-header \\.navbar \\.sidebar-toggle \\{",
      "\\s*top: 8px;\\s*left: 8px;\\s*width: 40px;\\s*height: 40px;"
    ),
    css,
    perl = TRUE
  )
  expect_gt(edge, 0)
  expect_gt(phone, edge)
  expect_match(
    css,
    paste0(
      "@media \\(pointer: coarse\\) \\{\\s*",
      "body \\.cn-page-bar \\.cerebro-layout-segments button \\{",
      "\\s*min-height: 0;\\s*height: 24px;"
    ),
    perl = TRUE
  )
})

test_that("the sidebar shows there is more menu and its toggles sit at the top", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## A menu longer than the window: shades that scroll away at its ends.
  expect_match(
    css,
    paste0(
      "body\\.skin-blue \\.sidebar > \\.sidebar-menu \\{[^}]{0,400}",
      "no-repeat local,[^}]{0,200}no-repeat local,[^}]{0,200}no-repeat scroll"
    ),
    perl = TRUE
  )
  ## The sidebar's toggle is on the page bar's row, not halfway down, and a
  ## collapsed sidebar's toggle does not cover the page.
  expect_match(
    css,
    paste0(
      "Sidebar toggle: a small round button[\\s\\S]{0,500}",
      "\\.sidebar-toggle \\{\\s*top: calc\\(var\\(--cn-content-pad-top\\) \\+ 16px\\);"
    ),
    perl = TRUE
  )
  expect_match(
    css,
    paste0(
      "sidebar-collapse \\.content-wrapper,[\\s\\S]{0,80}",
      "padding-left: 34px !important;"
    ),
    perl = TRUE
  )

  ## The open page's item is scrolled into view, in the menu only.
  js <- paste(
    readLines(viewer_test_path("www", "viewer-shell.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    js,
    paste0(
      "function revealActiveMenuItem\\(\\)[\\s\\S]{0,400}menu\\.scrollTop[\\s\\S]{0,400}",
      "shown\\.bs\\.tab\\.cerebroMenu"
    ),
    perl = TRUE
  )
  expect_false(grepl("scrollIntoView", js, fixed = TRUE))
})

test_that("sidebar icons are one slate and the hidden skip link casts no shadow", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## No page has an icon colour of its own; the open page's icon is amber.
  expect_no_match(
    css,
    "\\.sidebar-menu > li > a\\[data-value=[^]]+\\] > i \\{ color: #",
    perl = TRUE
  )
  expect_match(
    css,
    paste0(
      "\\.sidebar-menu > li\\.active > a > i,[\\s\\S]{0,80}",
      "color: var\\(--c-amber-700\\) !important;"
    ),
    perl = TRUE
  )
  ## Out of view, the skip link has no shadow to reach into the window;
  ## focused, it has its shadow again.
  expect_match(
    css,
    "\\.cerebro-skip-link \\{[^}]{0,400}box-shadow: none;",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cerebro-skip-link:focus-visible \\{\\s*box-shadow: var\\(--shadow-3\\);",
    perl = TRUE
  )
})

test_that("the data set field stays one row and its list fits the sidebar", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Open, selectize's .input-active would make it inline-block, and the
  ## caret wrapped under the name.
  expect_match(
    css,
    paste0(
      "\\.cerebro-dataset-switcher \\.selectize-control\\.single ",
      "\\.selectize-input\\.input-active \\{\\s*display: flex !important;",
      "\\s*flex-wrap: nowrap;"
    ),
    perl = TRUE
  )
  ## The sidebar clips: the list is the field's width, names wrap.
  expect_match(
    css,
    paste0(
      "\\.sidebar \\.cerebro-dataset-switcher \\.selectize-control > ",
      "\\.selectize-dropdown \\{\\s*width: 100% !important;"
    ),
    perl = TRUE
  )
})

test_that("the selection bar is a compact pill and no card floats over views", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Light, one row, as wide as what it holds; its room is set on its slot.
  expect_match(
    css,
    paste0(
      "\\.cv-status-slot > \\.cv-selbar \\{\\s*display: inline-flex !important;",
      "[\\s\\S]{0,200}width: auto;\\s*max-width: 100%;\\s*height: 36px;",
      "[\\s\\S]{0,200}background: rgba\\(255, 255, 255, 0\\.94\\);"
    ),
    perl = TRUE
  )
  expect_match(
    css,
    paste0(
      "\\.cn-plot-actionbar > \\.cerebro-selection-status-slot,\\s*",
      "\\.cn-plot-actionbar > \\.cv-status-slot \\{ max-width: calc\\(100% - 24px\\); \\}"
    ),
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cerebro-selection-status-origin,[\\s\\S]{0,80}#cv-selorigin \\{ display: none !important; \\}",
    perl = TRUE
  )
  ## The composition card stays on every page, compact: no title or
  ## "Selected cells" line, above the bar, and off a view made small.
  expect_false(grepl(
    "data-selection-card=\"false\"\\]\\)\\) \\.cerebro-selection-composition-slot \\{\\s*display: none",
    css,
    perl = TRUE
  ))
  expect_match(
    css,
    "\\.cerebro-selection-composition-sub \\{ display: none !important; \\}",
    perl = TRUE
  )
  expect_match(
    css,
    "body \\.cerebro-selection-composition-slot \\{ bottom: 60px; \\}",
    perl = TRUE
  )
  cv <- paste(
    readLines(viewer_test_path("www", "cell_views.js"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    cv,
    "if \\(hit && focusPanel && !hit\\.pane\\.classList\\.contains\\('cv-focus-primary'\\)\\)",
    perl = TRUE
  )
  expect_match(cv, "var COMPOSITION_LIFT = 60;", fixed = TRUE)
})

test_that("the selection bar can be dragged off the data", {
  js <- paste(
    readLines(viewer_test_path("www", "viewer-shell.js"), warn = FALSE),
    collapse = "\n"
  )
  ## Dragged by anything but its buttons and chips, after a few pixels (a
  ## click stays a click); kept inside the plot; one place per page for the
  ## session; a double click puts it back.
  expect_match(
    js,
    'var NOT_HANDLE = "button, a, input, select, .cerebro-selection-status-profile, .cv-coverage-item";',
    fixed = TRUE
  )
  expect_match(
    js,
    "if \\(Math\\.abs\\(mx\\) < START && Math\\.abs\\(my\\) < START\\) return;",
    perl = TRUE
  )
  expect_match(
    js,
    "x = Math\\.max\\(f\\.left \\+ EDGE - baseLeft, Math\\.min\\(f\\.right - EDGE - r\\.width - baseLeft, x\\)\\);",
    perl = TRUE
  )
  expect_match(
    js,
    '"cerebro.selbar." + (pane ? pane.id : "page")',
    fixed = TRUE
  )
  expect_match(
    js,
    'addEventListener\\("dblclick"[\\s\\S]{0,300}apply\\(bar, 0, 0, true\\);',
    perl = TRUE
  )
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    "\\.cv-status-slot > \\.cv-selbar \\{\\s*position: relative;\\s*padding-left: 24px;\\s*cursor: grab;",
    perl = TRUE
  )
})

test_that("Linked views' bar fits one row with its notes under it", {
  ui <- paste(
    readLines(viewer_test_path("coordinated_views", "UI.R"), warn = FALSE),
    collapse = "\n"
  )
  ## The GPU note is in the bar (beside the meta line), not above it.
  expect_match(
    ui,
    'class = "cn-page-bar cn-page-bar-linked",\\s*cerebroPanelCapNote\\(\\),',
    perl = TRUE
  )
  expect_match(ui, 'label = "Highlight",', fixed = TRUE)
  expect_match(
    ui,
    'tags$label("Clones", title = "Clonal layout")',
    fixed = TRUE
  )
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    "body \\.cn-page-bar-linked::after \\{\\s*content: \"\";\\s*order: 7;\\s*flex: 0 0 100%;",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cn-page-bar-linked > \\.cerebro-cap-note \\{\\s*order: 9;",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.selectize-control\\.multi \\.selectize-input\\.has-items \\{[^}]*height: 32px !important;",
    perl = TRUE
  )
})

test_that("smaller page fixes keep their shape", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## A switch in the bar is a pill of the fields' height.
  expect_match(
    css,
    paste0(
      "\\.cn-page-bar \\.cerebro-viz-toolbar \\.cerebro-groups-switches \\{",
      "\\s*display: inline-flex !important;[^}]*height: 32px;[^}]*",
      "border-radius: var\\(--r-pill\\);"
    ),
    perl = TRUE
  )
  ## Share with nothing to share is left out.
  expect_match(
    css,
    "body \\.cerebro-toolbar-share:disabled \\{ display: none; \\}",
    perl = TRUE
  )
  ## Immune repertoire's sub-tab line is quiet text.
  expect_match(
    css,
    "\\.ir-plot-help \\{\\s*padding: 0;\\s*border: 0;\\s*background: transparent;",
    perl = TRUE
  )
  expect_match(
    css,
    "td\\.cn-gid-id \\{ color: var\\(--c-text\\); \\}",
    perl = TRUE
  )
})

test_that("Data info, Gene expression, Colour management and About fixes", {
  read <- function(...) {
    paste(readLines(viewer_test_path(...), warn = FALSE), collapse = "\n")
  }
  css <- read("www", "custom.css")
  ## Data info's page name is hidden as every page's (kept for readers).
  expect_match(
    read("load_data", "UI.R"),
    'tags$h1("Data info", class = "cn-data-info-title")',
    fixed = TRUE
  )
  expect_match(
    css,
    "#shiny-tab-loadData > h1\\.cn-data-info-title \\{\\s*position: absolute;",
    perl = TRUE
  )
  ## Gene expression says it waits for a gene.
  expect_match(
    css,
    "\\.cerebro-expression-no-gene #expression_projection_cell_view_host::after \\{\\s*content: \"Choose a gene",
    perl = TRUE
  )
  expect_match(
    read("www", "gene-feedback.js"),
    "pane.classList.toggle('cerebro-expression-no-gene', empty);",
    fixed = TRUE
  )
  ## Colour management filters its levels by name or colour.
  expect_match(
    read("color_management", "UI.R"),
    'id = "cn-colour-filter"',
    fixed = TRUE
  )
  expect_match(
    read("www", "colour-page.js"),
    "colour.toLowerCase().indexOf(query.replace(/^#/, '')) >= 0",
    fixed = TRUE
  )
  ## About's links in the accent colour.
  expect_match(
    css,
    "\\.cn-about a:not\\(\\.cn-about-btn\\) \\{ color: var\\(--c-amber-700\\);",
    perl = TRUE
  )
})

test_that("motion eases out and nothing appears without a fade", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_false(grepl("ease-spring", css, fixed = TRUE))
  expect_match(
    css,
    "\\.cn-figure-legend-open > \\.cn-lg:nth-of-type\\(n\\+4\\) \\{\\s*animation: cv-skeleton-in",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cv-selbar:not\\(\\.cv-collapse\\) \\{\\s*animation: cerebro-pop-in",
    perl = TRUE
  )
})

test_that("phone layout, bar rows and the last page details", {
  read <- function(...) {
    paste(readLines(viewer_test_path(...), warn = FALSE), collapse = "\n")
  }
  css <- read("www", "custom.css")
  ## A row passed into a bar drops its clearfix (an empty item before the
  ## first field moved it right).
  expect_match(
    css,
    "\\.cn-page-bar \\.row::before,\\s*\\.cn-page-bar \\.row::after,[\\s\\S]{0,120}content: none;",
    perl = TRUE
  )
  ## A phone: chart legends under the plot, the selection bar under the
  ## plots, the GPU note on its own line.
  expect_match(
    css,
    "@media \\(max-width: 600px\\) \\{\\s*\\.cerebro-chart \\{ flex-direction: column; \\}",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cn-plot-actionbar \\{\\s*position: static;\\s*margin-top: 8px;",
    perl = TRUE
  )
  ## Gene ID conversion's tables have one Download menu.
  expect_match(
    read("gene_id_conversion", "server.R"),
    'extend = "collection",\\s*text = "Download",',
    perl = TRUE
  )
  expect_match(
    css,
    "#hla_export_analysis \\{\\s*float: right;",
    perl = TRUE
  )
})

test_that("a phone keeps its bar rows, card width and no shortcut hints", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    css,
    "@media \\(max-width: 767px\\) \\{\\s*body \\.cn-page-bar \\.cerebro-page-feedback \\{ margin-left: 0 !important; \\}",
    perl = TRUE
  )
  expect_match(
    css,
    "\\.cn-page-bar-result \\.cerebro-page-info-btn \\{ margin-left: auto !important; \\}",
    perl = TRUE
  )
  expect_match(
    css,
    "@media \\(pointer: coarse\\) \\{\\s*\\.cn-cmdk-trigger-key,\\s*\\.cn-cmdk-field > kbd \\{ display: none; \\}",
    perl = TRUE
  )
  ## The composition head: grip, count across the middle (a drag starts
  ## there), collapse at the end.
  expect_match(
    css,
    "body \\.cerebro-selection-composition-head \\{\\s*grid-template-columns: 16px minmax\\(0, 1fr\\) 20px;",
    perl = TRUE
  )
})

test_that("stacked cards keep one rhythm and card heads one height", {
  css <- paste(
    readLines(viewer_test_path("www", "custom.css"), warn = FALSE),
    collapse = "\n"
  )
  ## Cards under a page's plot: 12 px from it and from each other.
  expect_match(
    css,
    paste0(
      "\\.tab-pane \\.cerebro-viz-row ~ \\.row,\\s*",
      "\\.tab-pane \\.cerebro-viz-row ~ \\.shiny-html-output:not\\(:empty\\) \\{\\s*margin-top: 12px;"
    ),
    perl = TRUE
  )
  expect_match(
    css,
    "body \\.tab-pane \\.cerebro-viz-row ~ \\* \\.box \\{ margin-bottom: 0 !important; \\}",
    perl = TRUE
  )
  ## A card's info button keeps its head 51 px; its collapse button is
  ## centred on the title.
  expect_match(
    css,
    "body \\.box > \\.box-header \\.cerebro-info-btn \\{\\s*width: 20px;\\s*height: 20px;",
    perl = TRUE
  )
  expect_match(
    css,
    "body \\.box > \\.box-header > \\.box-tools \\{\\s*top: 50%;\\s*transform: translateY\\(-50%\\);",
    perl = TRUE
  )
  ## About and Colour management: 12 px between cards.
  expect_match(css, "column-count: 3; column-gap: 12px;", fixed = TRUE)
  expect_match(
    css,
    "\\.cn-about-grid \\{\\s*display: block;\\s*columns: 2 320px;\\s*column-gap: 12px;",
    perl = TRUE
  )
})
