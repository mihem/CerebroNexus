##----------------------------------------------------------------------------##
## Custom functions.
##----------------------------------------------------------------------------##
## Shared by the page and the server's controls (and the tests' runtime).
source(
  file.path(Cerebro.options[["cerebro_root"]], "viewer/ui_rgb_fields.R"),
  local = TRUE
)

## The background-image editor of the pages that have one.
source(
  file.path(
    Cerebro.options[["cerebro_root"]],
    "viewer/ui_background_image_editor.R"
  ),
  local = TRUE
)

## The point size field with its "Auto" switch (Spatial and Linked views).
source(
  file.path(Cerebro.options[["cerebro_root"]], "viewer/ui_point_size.R"),
  local = TRUE
)

cerebroIcon <- function(name) {
  result <- icon(name)
  result$attribs[["aria-label"]] <- NULL
  result$attribs[["aria-hidden"]] <- "true"
  result
}

cerebroBox <- function(
  title,
  content,
  collapsible = TRUE,
  collapsed = FALSE
) {
  box(
    title = title,
    status = "primary",
    solidHeader = TRUE,
    width = 12,
    collapsible = collapsible,
    collapsed = collapsed,
    content
  )
}

cerebroInfoButton <- function(
  id,
  ...,
  label = "info",
  icon = NULL,
  class = "btn-xs cerebro-info-btn"
) {
  actionButton(
    inputId = id,
    label = label,
    icon = icon,
    class = class,
    title = "Show additional information for this panel.",
    ...
  )
}

boxTitle <- function(title) {
  p(title, style = "padding-right: 5px; display: inline")
}

## Stored-result pages share a stable frame; only their demanded content is
## dynamic. This does not gate rendering or read any dataset contents.
## `overview_id` adds an output above the result; `aside` is static UI shown
## beside it (Marker genes' gene panel). `actions` is static UI at the right
## of the heading. Without them the frame is unchanged.
cerebroResultPage <- function(
  title,
  controls_id,
  result_id,
  info_id,
  overview_id = NULL,
  aside = NULL,
  actions = NULL
) {
  result <- uiOutput(result_id, class = "cerebro-result-slot")
  if (!is.null(aside)) {
    result <- div(
      class = "cerebro-result-layout",
      div(class = "cerebro-result-main", result),
      aside
    )
  }
  body <- div(
    class = "cerebro-page-loading-region",
    if (!is.null(overview_id)) {
      uiOutput(overview_id, class = "cerebro-result-overview")
    },
    result
  )
  ## One bar, as on the plot pages (.cn-page-bar): the title and its info,
  ## the result's controls as pills, the actions. The result follows in a
  ## card without a header of its own.
  tagList(
    div(
      class = "cn-page-bar cn-page-bar-result",
      div(
        class = "cerebro-viz-page-heading",
        h1(title),
        cerebroInfoButton(
          info_id,
          label = "Info",
          icon = cerebroIcon("circle-info"),
          class = "cerebro-page-info-btn",
          `aria-label` = paste("About", title)
        ),
        if (!is.null(actions)) div(class = "cerebro-page-actions", actions)
      ),
      div(
        class = "cerebro-viz-toolbar",
        uiOutput(
          controls_id,
          class = "cerebro-result-controls cerebro-viz-primary"
        )
      )
    ),
    fluidRow(cerebroBox(title = NULL, body, collapsible = FALSE))
  )
}

## Heading button that shows the page `target` (its tab pane's id) in full
## screen; www/result-page.js toggles it, keeps its icon and aria-pressed in
## step and hides it where the browser has no full screen.
cerebroFullscreenButton <- function(target) {
  tags$button(
    type = "button",
    class = "btn btn-default cn-result-fullscreen",
    title = "Full screen",
    `aria-label` = "Full screen",
    `aria-pressed` = "false",
    `data-cerebro-fullscreen` = target,
    icon("expand")
  )
}

cerebroSettingsButton <- function(id, target) {
  tags$button(
    type = "button",
    id = id,
    class = "cerebro-more-btn",
    title = "Settings",
    `aria-expanded` = "false",
    `aria-controls` = target,
    `data-cerebro-drawer-target` = target,
    cerebroIcon("sliders"),
    tags$span("Settings"),
    tags$span(class = "cerebro-more-caret")
  )
}

## The sidebar's groups (ui_page.R): a label above the items of a group, and
## each item marked with its group. A group whose items the data set does
## not have hides its label (custom.css, .cerebro-nav-header).
cerebroNavHeader <- function(label, group) {
  tags$li(
    class = "cerebro-nav-header",
    `data-nav-group` = group,
    role = "presentation",
    label
  )
}
cerebroNavGroup <- function(group, ...) {
  lapply(list(...), function(item) {
    shiny::tagAppendAttributes(item, `data-nav-group` = group)
  })
}

conditionalSidebarItem <- function(label, tab_name, icon_name) {
  shiny::tagAppendAttributes(
    menuItem(label, tabName = tab_name, icon = cerebroIcon(icon_name)),
    id = paste0("sidebar_item_", tab_name),
    style = "display: none;"
  )
}

cerebroVizPageHeader <- function(title, info_id, subtitle, meta_id = NULL) {
  div(
    class = "cerebro-viz-page-heading",
    tags$h1(title),
    tags$span(id = meta_id, class = "cerebro-viz-page-meta", subtitle),
    cerebroInfoButton(
      info_id,
      label = "Info",
      icon = cerebroIcon("circle-info"),
      class = "cerebro-page-info-btn",
      `aria-label` = paste("About", title)
    )
  )
}

cerebroSettingsSection <- function(title, content, info = NULL) {
  div(
    class = "cerebro-settings-section",
    div(
      class = "cerebro-settings-heading",
      tags$span(title),
      info
    ),
    div(class = "cerebro-settings-content", content)
  )
}

cerebroSettingsDrawer <- function(id, ...) {
  div(
    id = id,
    class = "cerebro-settings-drawer",
    role = "dialog",
    `aria-modal` = "false",
    `aria-hidden` = "true",
    `aria-labelledby` = paste0(id, "_title"),
    div(
      class = "cerebro-settings-titlebar",
      tags$span(id = paste0(id, "_title"), "Settings"),
      tags$button(
        type = "button",
        class = "cerebro-settings-close",
        `data-cerebro-drawer-close` = "",
        `aria-label` = "Close Settings",
        HTML("&times;")
      )
    ),
    div(class = "cerebro-settings-body", ...)
  )
}

## `card`: the legend and the plot share one card (custom.css,
## .cn-plot-card): the legend sits inside its top edge and the pane draws no
## frame or title of its own when it is the only one.
cerebroCellViewOutput <- function(id, card = FALSE) {
  div(
    id = paste0(id, "_cell_view_host"),
    class = "coordviews-page cerebro-cell-view-host cerebro-page-loading-region",
    `data-cell-view-id` = id,
    div(
      class = paste(
        c("cerebro-cell-view-surface", if (card) "cn-plot-card"),
        collapse = " "
      ),
      `aria-live` = "polite"
    ),
    shiny::uiOutput(
      paste0(id, "_composition"),
      class = "cerebro-selection-composition-slot"
    )
  )
}

## A page's plot area with a collapsible inspector column on its right
## (www/inspector.js, the .cn-insp-* rules in custom.css). Collapsed by
## default to a round toggle on the plot's right edge; the browser reports
## the state as input `<id>_open`, so the server builds the body only while
## the panel is open. `body` defaults to the output `<id>_UI`.
## `selection_card`: whether the panel has a Selection card of the plot's
## cells. Such a panel opens on a new selection (inspector.js) and takes the
## floating composition card's place (custom.css); FALSE for one that reads
## something else (genes, motifs).
cerebroInspectorLayout <- function(
  id,
  main,
  title,
  body = shiny::uiOutput(paste0(id, "_UI")),
  icon = "bar-chart",
  selection_card = TRUE
) {
  body_id <- paste0(id, "_body")
  div(
    class = "cn-insp-split",
    div(class = "cn-insp-main", main),
    tags$aside(
      id = id,
      class = "cn-insp-panel",
      `data-cn-inspector` = id,
      `data-selection-card` = if (isTRUE(selection_card)) "true" else "false",
      `data-title` = title,
      `aria-label` = title,
      tags$button(
        type = "button",
        class = "cn-insp-toggle",
        `aria-expanded` = "false",
        `aria-controls` = body_id,
        `aria-label` = paste("Show", title),
        title = paste("Show", title),
        ## Shown as the button's text only in a narrow window (custom.css).
        `data-title` = title,
        span(class = "cn-insp-toggle-chevron", `aria-hidden` = "true")
      ),
      div(
        id = body_id,
        class = "cn-insp-body",
        inert = NA,
        div(
          class = "cn-insp-inner",
          div(
            class = "cn-insp-title",
            cerebroIcon(icon),
            span(title)
          ),
          body
        )
      )
    )
  )
}

cerebroShareButton <- function(
  plot_id,
  ...,
  class = "cerebro-config-open cerebro-toolbar-share"
) {
  tags$button(
    type = "button",
    class = class,
    ...,
    `data-view-id` = plot_id,
    disabled = "disabled",
    `aria-disabled` = "true",
    `aria-haspopup` = "dialog",
    `aria-controls` = "cv-config-dialog",
    cerebroIcon("share-alt"),
    tags$span("Share")
  )
}

cerebroToolbarActions <- function(settings_button, share_button = NULL) {
  div(
    class = "cerebro-toolbar-actions",
    share_button,
    settings_button
  )
}

cerebroSelectionStatus <- function(
  plot_id,
  count_output_id,
  client_actions = TRUE,
  portable = TRUE,
  extra_actions = NULL
) {
  focus_button <- function() {
    if (!client_actions) {
      return(NULL)
    }
    tags$button(
      id = paste0(plot_id, "_focus_selection"),
      type = "button",
      class = paste(
        "btn btn-xs btn-default btn-breathing",
        "cerebro-selection-action-focus"
      ),
      `data-cell-view-id` = plot_id,
      `data-cell-view-action` = "focus",
      `aria-pressed` = "false",
      cerebroIcon("crop-simple"),
      tags$span("Focus")
    )
  }
  clear_button <- function() {
    input_id <- paste0(plot_id, "_clear_selection")
    contents <- tagList(cerebroIcon("eraser"), tags$span("Clear"))
    class <- paste(
      "btn btn-xs btn-default btn-breathing",
      "cerebro-selection-action-clear"
    )
    if (!client_actions) {
      return(actionButton(input_id, contents, class = class))
    }
    tags$button(
      id = input_id,
      type = "button",
      class = class,
      `data-cell-view-id` = plot_id,
      `data-cell-view-action` = "clear",
      contents
    )
  }
  tagList(
    if (portable) cerebroShareButton(plot_id),
    div(
      class = "cerebro-selection-status-slot",
      div(
        id = paste0(plot_id, "_selection_guide"),
        class = "cerebro-selection-status-guide",
        tags$span(
          class = "cerebro-selection-status-kicker",
          cerebroIcon("arrow-pointer"),
          "Selection workspace"
        ),
        tags$span(
          class = "cerebro-selection-status-text",
          "Drag on the plot to create an active cohort."
        )
      ),
      tags$div(
        id = paste0(plot_id, "_selection_active"),
        class = paste(
          "cerebro-selection-status-active",
          "cerebro-selection-status-hidden"
        ),
        `aria-live` = "polite",
        tags$span(class = "cerebro-selection-status-kicker", "Active cohort"),
        shiny::tagAppendAttributes(
          htmlOutput(count_output_id, inline = TRUE),
          class = "cerebro-selection-status-count"
        ),
        tags$div(
          class = "cerebro-selection-actions",
          focus_button(),
          extra_actions,
          clear_button()
        )
      )
    )
  )
}

## Read an entire file into a single string. Used to inline .js/.svg/.html
## assets into the UI. readChar reads `size` bytes (the file's byte count) and
## stops at EOF, which faithfully covers ASCII/UTF-8 assets. Defined here,
## before the per-tab UI.R files are sourced with local = TRUE, so it is in
## scope for every one of them.
cerebro_read_file <- function(path) {
  readChar(path, file.info(path)$size)
}

## Serve the www/ directory as cacheable static assets, so the app's own CSS/JS
## are delivered as <link>/<script src> (browser-cached, downloaded in parallel,
## deferred) instead of being inlined into every page's HTML on every connection.
## Runs once when this file is sourced — by inst/app.R and by exported apps alike
## (both source shiny_UI.R with Cerebro.options already set).
cerebro_www_dir <- normalizePath(
  file.path(Cerebro.options[["cerebro_root"]], "viewer/www"),
  mustWork = FALSE
)
## Register under a prefix UNIQUE to this directory. addResourcePath's namespace
## is process-global, so a fixed "cerebro_www" would let a second exported app in
## the same process silently replace the first app's mapping and serve assets
## from the wrong bundle. Reuse a prefix already pointing here (idempotent);
## otherwise allocate a fresh, unused one. NULL = registration unavailable, so
## callers inline the asset instead.
cerebro_www_prefix <- local({
  if (!dir.exists(cerebro_www_dir)) {
    return(NULL)
  }
  existing <- shiny::resourcePaths()
  same <- names(existing)[vapply(
    existing,
    function(p) normalizePath(p, mustWork = FALSE) == cerebro_www_dir,
    logical(1)
  )]
  if (length(same)) {
    return(same[[1]])
  }
  prefix <- "cerebro_www"
  i <- 1L
  while (prefix %in% names(existing)) {
    prefix <- paste0("cerebro_www_", i)
    i <- i + 1L
  }
  tryCatch(
    {
      shiny::addResourcePath(prefix, cerebro_www_dir)
      prefix
    },
    error = function(e) NULL
  )
})

## Content-hashed URL for a registered asset: append ?v=<md5> so a redeployed
## app at the same address cannot keep serving a stale cached file. The token
## changes exactly when the file's bytes change — which is when the browser must
## refetch. (The per-directory prefix only prevents same-process path
## collisions; the path is identical across versions, so it does nothing for
## cross-version caching.)
cerebro_asset_url <- function(file) {
  url <- paste0(cerebro_www_prefix, "/", file)
  ver <- tryCatch(
    unname(tools::md5sum(file.path(cerebro_www_dir, file))),
    error = function(e) NA_character_
  )
  if (is.na(ver)) url else paste0(url, "?v=", substr(ver, 1, 10))
}

## Emit a <link>/<script> for a www asset, or — when registration was
## unavailable — inline the file contents so the page still works instead of
## 404-ing. This is the fallback the previous cerebro_asset() described in a
## comment but never actually provided.
cerebro_css <- function(file) {
  if (!is.null(cerebro_www_prefix)) {
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = cerebro_asset_url(file)
    )
  } else {
    tags$style(HTML(cerebro_read_file(file.path(cerebro_www_dir, file))))
  }
}
cerebro_js <- function(file, defer = FALSE) {
  if (!is.null(cerebro_www_prefix)) {
    src <- cerebro_asset_url(file)
    if (defer) tags$script(defer = NA, src = src) else tags$script(src = src)
  } else {
    tags$script(HTML(cerebro_read_file(file.path(cerebro_www_dir, file))))
  }
}

##----------------------------------------------------------------------------##
## timeout function
##----------------------------------------------------------------------------##

timeoutSeconds <- 600
timeoutWarningSeconds <- 60

inactivity <- sprintf(
  "function idleTimer() {
var warningTimer;
var logoutTimer;
var countdownTimer;
var deadline;
var previousFocus;
var warning = document.getElementById('session-timeout-warning');
var countdown = document.getElementById('session-timeout-countdown');
var continueButton = document.getElementById('session-timeout-continue');

function clearTimers() {
clearTimeout(warningTimer);
clearTimeout(logoutTimer);
clearInterval(countdownTimer);
}

function closeWarning(restoreFocus) {
clearInterval(countdownTimer);
if (warning && warning.open) warning.close();
if (restoreFocus && previousFocus && previousFocus.isConnected) previousFocus.focus();
previousFocus = null;
}

function logout() {
clearTimers();
closeWarning(false);
Shiny.setInputValue('timeOut', '%ss')
}

function updateCountdown() {
if (!countdown) return;
countdown.textContent = Math.max(0, Math.ceil((deadline - Date.now()) / 1000));
}

function showWarning() {
if (!warning) return;
document.dispatchEvent(new CustomEvent('cerebro:overlay-opening', {
detail: { owner: 'session-timeout' }
}));
previousFocus = document.activeElement;
deadline = Date.now() + %s;
updateCountdown();
countdownTimer = setInterval(updateCountdown, 1000);
if (!warning.open) warning.showModal();
if (continueButton) continueButton.focus();
}

function resetTimer() {
clearTimers();
if (document.documentElement.classList.contains('cerebro-access-is-denied')) return;
closeWarning(true);
warningTimer = setTimeout(showWarning, %s);
logoutTimer = setTimeout(logout, %s);
}

if (continueButton) continueButton.addEventListener('click', resetTimer);
if (warning) warning.addEventListener('cancel', function(event) {
event.preventDefault();
resetTimer();
});
window.addEventListener('cerebro:access-denied', function() {
clearTimers();
closeWarning(false);
});
['mousemove', 'mousedown', 'pointerdown', 'click', 'scroll', 'keydown'].forEach(function(name) {
window.addEventListener(name, resetTimer, { passive: name !== 'keydown' });
});
resetTimer();
}
idleTimer();",
  timeoutSeconds,
  timeoutWarningSeconds * 1000,
  (timeoutSeconds - timeoutWarningSeconds) * 1000,
  timeoutSeconds * 1000
)

##----------------------------------------------------------------------------##
## The Spatial page's scroll indicator.
##
## shinyjs::extendShinyjs() does two things: it returns the script for the
## page, and it defines the functions in shinyjs::js, in this R process, for
## the server to call (spatial/obj_projection_selected_cells.R). The second has
## to happen in every process, also in one that reads its page from the cache
## and evaluates no page file: so it is called here, and spatial/UI.R only
## places the script.
##----------------------------------------------------------------------------##
viewer_spatial_page_script <- shinyjs::extendShinyjs(
  text = cerebro_read_file(file.path(
    Cerebro.options[["cerebro_root"]],
    "viewer/spatial/js_page_helpers.js"
  )),
  functions = c("showScrollDownIndicator", "hideScrollDownIndicator")
)

##----------------------------------------------------------------------------##
## The page.
##
## Building it (the 17 UI.R files, the dashboard and the one-time rendering of
## its static branches) took 0.7 s of every start, and gives the same page
## until a Viewer file or a package it uses changes. The finished page is
## therefore kept in the user's cache directory and read back at the next
## start (ui_cache.R says what a kept page is valid for).
##----------------------------------------------------------------------------##
source(
  file.path(Cerebro.options[["cerebro_root"]], "viewer/ui_cache.R"),
  local = TRUE
)
viewerUiBuild <- function() {
  ## An app.R that attaches its packages after the page is sent
  ## (staged_start.R) attaches them now: the page files use them.
  staged <- get0("viewer_start", inherits = TRUE)
  if (inherits(staged, "cerebro_staged_start")) {
    staged$attach()
  }
  source(
    file.path(Cerebro.options[["cerebro_root"]], "viewer/ui_page.R"),
    local = TRUE
  )
  ui
}
ui <- viewerUiCached(
  viewerUiCacheKey(
    file.path(Cerebro.options[["cerebro_root"]], "viewer"),
    c(
      version = as.character(Cerebro.options[["cerebro_version"]] %||% ""),
      www_prefix = as.character(cerebro_www_prefix %||% "")
    )
  ),
  viewerUiBuild
)

## The page opens on the App's start page (viewerStartTab() in
## viewer/core/shared_resources.R): its sidebar link is marked here, so that
## Shiny's first message names that page and the session starts there instead
## of on Data info. Not in the page that is kept (above), which does not
## depend on the data sets; a kept document is marked as it is restored.
if (!exists("viewerUiStartTab", mode = "function")) {
  source(
    file.path(
      Cerebro.options[["cerebro_root"]],
      "viewer/core/shared_resources.R"
    ),
    local = TRUE
  )
}
ui <- viewerUiStartTab(ui, viewerStartTab(Cerebro.options))
