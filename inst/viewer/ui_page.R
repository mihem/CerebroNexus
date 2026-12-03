##----------------------------------------------------------------------------##
## The page: the content of every tab and the dashboard around them.
##
## Evaluated by viewerUiBuild() in shiny_UI.R, which defines the helpers used
## here. Nothing the server needs is defined in this file or in the UI.R files
## it sources: when the finished page is taken from the cache (ui_cache.R),
## none of them is evaluated.
##----------------------------------------------------------------------------##

##----------------------------------------------------------------------------##
## Load UI content for each tab.
##----------------------------------------------------------------------------##
for (ui_page in c(
  "load_data",
  "overview",
  "groups",
  "marker_genes",
  "gene_expression",
  "gene_id_conversion",
  "color_management",
  "about",
  "most_expressed_genes",
  "enriched_pathways",
  "extra_material",
  "immune_repertoire",
  "trajectory",
  "spatial",
  "trekker",
  "coordinated_views",
  "hla_tcr_motifs"
)) {
  source(
    file.path(Cerebro.options[["cerebro_root"]], "viewer", ui_page, "UI.R"),
    local = TRUE
  )
}

##----------------------------------------------------------------------------##
## Create dashboard with different tabs.
##----------------------------------------------------------------------------##
## Use the recorded version so standalone bundles need no installed package.
brand_version <- Cerebro.options[["cerebro_version"]]
brand_version_label <- NULL
if (
  length(brand_version) &&
    !is.na(brand_version[[1L]]) &&
    nzchar(as.character(brand_version[[1L]]))
) {
  brand_version_label <- tags$span(
    class = "cerebro-brand-version",
    paste0("v", as.character(brand_version[[1L]]))
  )
}
ui <- dashboardPage(
  title = "CerebroNexus",
  ## Header is collapsed to zero height by the theme (see www/custom.css); the
  ## brand now lives at the top of the sidebar. We keep an empty
  ## dashboardHeader() because shinydashboard requires one for layout.
  dashboardHeader(title = NULL),
  dashboardSidebar(
    tags$head(tags$style(HTML(".content-wrapper {overflow-x: scroll;}"))),
    div(
      class = "cerebro-brand",
      ## Rounded-geometric wordmark: the letters are vector outlines (Fredoka,
      ## SIL OFL), so it renders identically without depending on any installed
      ## font. Cerebro in near-black, Nexus in the amber accent. Kept in its own
      ## file (www/cerebronexus.svg) rather than inlined as ~10KB of path data.
      HTML(
        paste(
          readLines(
            paste0(
              Cerebro.options[["cerebro_root"]],
              "/viewer/www/cerebronexus.svg"
            ),
            warn = FALSE
          ),
          collapse = ""
        )
      ),
      brand_version_label
    ),
    tags$button(
      type = "button",
      id = "cerebro-nav-close",
      class = "cerebro-nav-close",
      `aria-label` = "Close navigation",
      HTML("&times;")
    ),
    uiOutput("crb_file_selector_UI", class = "cerebro-dataset-switcher"),
    ## Opens the palette that jumps to a page or a gene (www/command-palette.js;
    ## also Cmd+K or Ctrl+K anywhere).
    tags$button(
      type = "button",
      class = "cn-cmdk-trigger",
      `data-command-palette` = "",
      `aria-haspopup` = "dialog",
      `aria-label` = "Search pages and genes",
      title = "Go to a page or gene",
      tags$i(class = "fas fa-magnifying-glass", `aria-hidden` = "true"),
      tags$span(class = "cn-cmdk-trigger-label", "Search"),
      tags$kbd(class = "cn-cmdk-trigger-key", "\u2318K")
    ),
    ## In the order of a usual analysis: the data set, then exploring its
    ## cells, the stored results, the specialised analyses the data set has,
    ## and the tools. Labelled groups (cerebroNavHeader()); Data info stands
    ## alone at the top.
    sidebarMenu(
      id = "sidebar",
      menuItem(
        "Data info",
        tabName = "loadData",
        icon = cerebroIcon("info"),
        selected = TRUE
      ),
      cerebroNavHeader("Explore", "explore"),
      cerebroNavGroup(
        "explore",
        ## Shown by default; hidden for a data set without projections.
        shiny::tagAppendAttributes(
          menuItem(
            "Projection",
            tabName = "overview",
            icon = cerebroIcon("home")
          ),
          id = "sidebar_item_overview"
        ),
        menuItem(
          "Gene expression",
          tabName = "geneExpression",
          icon = cerebroIcon("signal")
        ),
        menuItem(
          "Groups",
          tabName = "groups",
          icon = cerebroIcon("layer-group")
        ),
        ## Conditional items are present when shinydashboard binds the
        ## sidebar, then shown only for data sets that support them. Keeping
        ## their anchors in the initial DOM lets updateTabItems() select them
        ## reliably.
        conditionalSidebarItem(
          "Linked views",
          "coordinated_views",
          "link"
        )
      ),
      cerebroNavHeader("Results", "results"),
      cerebroNavGroup(
        "results",
        conditionalSidebarItem("Marker genes", "markerGenes", "list-alt"),
        conditionalSidebarItem(
          "Most expressed genes",
          "mostExpressedGenes",
          "bullhorn"
        ),
        conditionalSidebarItem(
          "Enriched pathways",
          "enrichedPathways",
          "sitemap"
        ),
        conditionalSidebarItem("Extra material", "extra_material", "gift")
      ),
      cerebroNavHeader("Specialised", "specialised"),
      cerebroNavGroup(
        "specialised",
        conditionalSidebarItem("Trajectory", "trajectory", "route"),
        conditionalSidebarItem("Spatial", "spatial", "map-pin"),
        conditionalSidebarItem("Trekker", "trekker", "map-marked-alt"),
        conditionalSidebarItem(
          "Immune repertoire",
          "immune_repertoire",
          "dna"
        ),
        conditionalSidebarItem(
          "HLA & TCR Motifs",
          "hla_tcr_motifs",
          "fingerprint"
        )
      ),
      cerebroNavHeader("Tools", "tools"),
      cerebroNavGroup(
        "tools",
        menuItem(
          "Gene ID conversion",
          tabName = "geneIdConversion",
          icon = cerebroIcon("barcode")
        ),
        menuItem(
          "Colour management",
          tabName = "color_management",
          icon = cerebroIcon("palette")
        ),
        menuItem("About", tabName = "about", icon = cerebroIcon("at"))
      )
    ),
    uiOutput("preferences_options", class = "cerebro-sidebar-preferences")
  ),
  dashboardBody(
    shinyjs::useShinyjs(),
    tags$button(
      type = "button",
      id = "cerebro-nav-scrim",
      `aria-label` = "Close navigation",
      `aria-hidden` = "true",
      tabindex = "-1"
    ),
    tags$div(
      id = "cerebro-update-status",
      class = "sr-only",
      role = "status",
      `aria-live` = "polite",
      `aria-atomic` = "true"
    ),
    tags$dialog(
      id = "session-timeout-warning",
      role = "dialog",
      `aria-modal` = "true",
      `aria-labelledby` = "session-timeout-warning-title",
      `aria-describedby` = "session-timeout-warning-message",
      tags$h2(id = "session-timeout-warning-title", "Session expiring"),
      tags$p(
        id = "session-timeout-warning-message",
        "Your session will end in ",
        tags$span(id = "session-timeout-countdown", "60"),
        " seconds unless you continue."
      ),
      tags$button(
        id = "session-timeout-continue",
        type = "button",
        class = "btn btn-primary",
        "Continue session"
      )
    ),
    ## App CSS/JS as cacheable static resources (served from the cerebro_www
    ## resource path registered above) instead of inlined into every page. The
    ## browser caches them across connections and downloads them in parallel;
    ## scripts are deferred so they run after the document parses (each is a
    ## self-contained IIFE with its own Shiny-readiness retry, so order-safe).
    ##  - custom.css      : Console design language; overrides AdminLTE 2 chrome.
    ##  - fill_height.js  : sizes any .cerebro-fill element to the live viewport.
    ##  - trekker.css     : Trekker insight/QC presentation shared with Linked views.
    ##  - hla_motifs.*    : HLA association table and the node-size slider.
    tags$head(
      tags$style(HTML(
        paste(
          "html, body { background: #f7f7f9; } .cerebro-starting .wrapper { visibility: hidden; }",
          "#cerebro-startup { position: fixed; inset: 0; z-index: 2147483000; background: #f7f7f9; color: #51545c; font: 13px system-ui, -apple-system, 'Segoe UI', Arial, sans-serif; transition: opacity .12s ease-out; }",
          ".cn-start-shell { position: absolute; inset: 0; display: grid; grid-template-columns: 230px 1fr; }",
          ".cn-start-side { display: flex; flex-direction: column; gap: 18px; padding: 150px 24px 0; background: #fff; border-right: 1px solid #ececef; }",
          ".cn-start-main { display: flex; flex-direction: column; gap: 22px; padding: 8px 18px 4px 10px; }",
          ".cn-start-pills { display: flex; gap: 10px; }",
          ".cn-start-bar, .cn-start-pill, .cn-start-card { display: block; background: linear-gradient(100deg, #ececef 30%, #f6f6f8 50%, #ececef 70%); background-size: 300% 100%; animation: cn-start-shimmer 1.2s linear infinite; }",
          ".cn-start-bar { height: 12px; border-radius: 6px; }",
          ".cn-start-pill { height: 32px; border-radius: 999px; }",
          ".cn-start-card { flex: 1 1 auto; border-radius: 14px; background: #fff; border: 1px solid #ececef; animation: none; }",
          ".cn-start-center { position: absolute; inset: 0 0 0 230px; display: grid; place-content: center; justify-items: center; gap: 14px; text-align: center; }",
          ".cn-start-logo svg { width: 180px; height: auto; display: block; opacity: .9; }",
          "#cerebro-startup button { margin-top: 4px; }",
          "@keyframes cn-start-shimmer { from { background-position: 100% 0; } to { background-position: 0 0; } }",
          "@media (max-width: 767px) { .cn-start-shell { grid-template-columns: 1fr; } .cn-start-side { display: none; } .cn-start-center { left: 0; } }",
          "@media (prefers-reduced-motion: reduce) { #cerebro-startup, .cn-start-bar, .cn-start-pill { transition: none; animation: none; } }"
        )
      )),
      tags$script(HTML(
        "document.documentElement.classList.add('cerebro-starting');"
      )),
      ## Inline and first: it asks for the page's first view before any other
      ## file is requested (www/first-view.js).
      tags$script(HTML(cerebro_read_file(
        file.path(cerebro_www_dir, "first-view.js")
      ))),
      cerebro_js("page-lifecycle.js", defer = TRUE),
      cerebro_js("startup.js", defer = TRUE),
      cerebro_css("custom.css"),
      cerebro_css("trekker.css"),
      cerebro_css("hla_motifs.css"),
      cerebro_css("coordviews.css"),
      cerebro_js("fill_height.js", defer = TRUE),
      cerebro_js("cv-geom.js", defer = TRUE),
      cerebro_js("cell_views_state.js", defer = TRUE),
      cerebro_js("dataset-context.js", defer = TRUE),
      ## CEREBRO_PANEL_CAP=off: no limit of 2 panels in a browser without a GPU
      ## (cell_points_gpu.js); the tests' headless Chrome draws in software.
      if (identical(tolower(Sys.getenv("CEREBRO_PANEL_CAP")), "off")) {
        tags$script("window.CerebroPanelCapOff = true;")
      },
      cerebro_js("cell_points_gpu.js", defer = TRUE),
      cerebro_js("cell_views_wire.js", defer = TRUE),
      cerebro_js("hla_motifs.js", defer = TRUE),
      cerebro_js("coordviews-config.js", defer = TRUE),
      cerebro_js("viewer-shell.js", defer = TRUE),
      cerebro_js("motion.js", defer = TRUE),
      cerebro_js("control-width.js", defer = TRUE),
      cerebro_js("colour-page.js", defer = TRUE),
      cerebro_js("gene-feedback.js", defer = TRUE),
      cerebro_js("inspector.js", defer = TRUE),
      cerebro_js("selection-actions.js", defer = TRUE),
      cerebro_js("command-palette.js", defer = TRUE),
      cerebro_js("figure-legend.js", defer = TRUE),
      cerebro_js("view-feedback.js", defer = TRUE),
      cerebro_js("cerebro-charts.js", defer = TRUE),
      cerebro_js("selection-table.js", defer = TRUE),
      cerebro_js("multiselect.js", defer = TRUE),
      cerebro_js("gene-selector.js", defer = TRUE),
      cerebro_js("background-model.js", defer = TRUE),
      cerebro_js("cell_views.js", defer = TRUE),
      cerebro_js("settings_drawer.js", defer = TRUE),
      cerebro_js("specialist-view-state.js", defer = TRUE),
      cerebro_js("result-page.js", defer = TRUE)
    ),
    tags$main(
      id = "main-content",
      tabindex = "-1",
      tags$div(
        id = "cerebro-page-loader-announcement",
        class = "sr-only",
        role = "status",
        `aria-live` = "polite",
        `aria-atomic` = "true"
      ),
      ## A page still loading after a moment (viewer-shell.js) shows the shape
      ## of what is coming instead of an empty area: legend chips over a plot,
      ## or a result's rail, figures and table rows (custom.css picks one by
      ## the region the loader is placed in), with one quiet line of status.
      tags$div(
        id = "cerebro-page-loader",
        class = "cerebro-page-loader",
        `aria-hidden` = "true",
        hidden = "hidden",
        tags$div(
          class = "cn-skel-plot-shape",
          tags$div(
            class = "cn-skel-row",
            lapply(c(84, 104, 72), function(width) {
              tags$span(
                class = "cn-skel cn-skel-chip",
                style = sprintf("width:%dpx", width)
              )
            })
          ),
          tags$div(class = "cn-skel cn-skel-plot")
        ),
        tags$div(
          class = "cn-skel-result-shape",
          tags$div(
            class = "cn-skel-row",
            lapply(c(88, 104, 88), function(width) {
              tags$span(
                class = "cn-skel cn-skel-chip",
                style = sprintf("width:%dpx", width)
              )
            })
          ),
          tags$div(
            class = "cn-skel-tiles",
            lapply(1:4, function(i) tags$span(class = "cn-skel cn-skel-tile"))
          ),
          tags$div(
            class = "cn-skel-lines",
            lapply(1:7, function(i) tags$span(class = "cn-skel cn-skel-line"))
          )
        ),
        tags$span(
          class = "cerebro-page-loader-copy",
          tags$span(
            class = "cerebro-page-loader-spinner",
            `aria-hidden` = "true"
          ),
          tags$span(
            id = "cerebro-page-loader-detail",
            "Preparing data and visualisation…"
          )
        )
      ),
      tabItems(
        tab_load_data,
        tab_overview,
        tab_coordinated_views,
        tab_groups,
        tab_marker_genes,
        tab_most_expressed_genes,
        tab_enriched_pathways,
        tab_extra_material,
        tab_immune_repertoire,
        tab_trajectory,
        tab_spatial,
        tab_trekker,
        tab_hla_tcr_motifs,
        tab_gene_expression,
        tab_gene_id_conversion,
        tab_color_management,
        tab_about
      )
    ),
    tags$script(HTML(inactivity))
  )
)

ui$children <- tagList(
  ## The first paint: the app's frame in grey (sidebar, page bar and a plot
  ## card) with the logo and a status line, so the page arrives into its own
  ## shape. Styled inline in the head (custom.css is not loaded yet).
  tags$div(
    id = "cerebro-startup",
    tags$div(
      class = "cn-start-shell",
      `aria-hidden` = "true",
      tags$div(
        class = "cn-start-side",
        lapply(c(60, 82, 70, 76, 64, 80, 58, 72), function(width) {
          tags$span(
            class = "cn-start-bar",
            style = sprintf("width:%d%%", width)
          )
        })
      ),
      tags$div(
        class = "cn-start-main",
        tags$div(
          class = "cn-start-pills",
          lapply(c(132, 148, 120), function(width) {
            tags$span(
              class = "cn-start-pill",
              style = sprintf("width:%dpx", width)
            )
          })
        ),
        tags$div(class = "cn-start-card")
      )
    ),
    tags$div(
      class = "cn-start-center",
      tags$div(
        class = "cn-start-logo",
        `aria-hidden` = "true",
        HTML(paste(
          readLines(
            file.path(
              Cerebro.options[["cerebro_root"]],
              "viewer/www/cerebronexus.svg"
            ),
            warn = FALSE
          ),
          collapse = "\n"
        ))
      ),
      tags$div(
        role = "status",
        `aria-live` = "polite",
        `data-startup-message` = "",
        "Opening workspace\u2026"
      ),
      tags$button(
        type = "button",
        class = "btn btn-default",
        `data-startup-retry` = "",
        hidden = "hidden",
        "Reload"
      )
    )
  ),
  tags$a(
    class = "cerebro-skip-link",
    href = "#main-content",
    "Skip to main content"
  ),
  ui$children
)

source(
  file.path(Cerebro.options[["cerebro_root"]], "viewer/static_ui.R"),
  local = TRUE
)
ui <- viewerStaticUI(ui)
