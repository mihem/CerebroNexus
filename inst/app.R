##----------------------------------------------------------------------------##
## load packages
##----------------------------------------------------------------------------##
library(shiny)
## What only a session uses is attached once the first page is sent
## (viewer/staged_start.R).
source("viewer/staged_start.R", local = TRUE)

source("viewer/external_demos.R", local = TRUE)

##----------------------------------------------------------------------------##
## set options
##----------------------------------------------------------------------------##
custom_welcome_message <- "Explore single-cell and spatial data in CerebroNexus through coordinated, interactive views. Choose a sample data set to begin."
Cerebro.options <- list(
  "mode" = "closed",
  ## Keep the source demo runnable directly from inst/ without requiring an
  ## installed CerebroNexus package. Exported apps receive this value in
  ## cerebro_config.rds when createShinyApp() builds them.
  "cerebro_version" = "8.7.0",
  ## Bundled embedded-backend demos shown in the sidebar switcher (first entry
  ## loads by default). Provenance and full notes live in data-raw/DATASETS.md.
  "crb_file_to_load" = c(
    ## PBMC 10k + paired TCR/BCR + monocle2 B-cell trajectory (data-raw/bundled/pbmc10k.R)
    "PBMC - Full (T+B)" = "extdata/examples/example.crb",
    ## Spatial demos across four platforms (data-raw/bundled/spatial.R)
    "Mouse brain (Visium)" = "extdata/examples/demo_spatial_visium.crb",
    "Mouse hippocampus (Slide-seq v2)" = "extdata/examples/demo_spatial_slideseq.crb",
    "Mouse ileum (MERFISH)" = "extdata/examples/demo_spatial_merfish.crb",
    "Mouse brain (Xenium)" = "extdata/examples/demo_spatial_xenium.crb",
    ## Trekker single-nucleus spatial mapping (data-raw/bundled/trekker.R)
    "Mouse brain (Trekker)" = "extdata/examples/demo_trekker.crb",
    ## Antigen-selected 10x dextramer HLA & TCR (data-raw/bundled/hla_tcr_dextramer.R)
    "HLA & TCR" = "extdata/examples/demo_hla_tcr_dextramer.crb"
  ),
  "crb_pick_smallest_file" = FALSE,
  ## Visium and Xenium load real backgrounds from external image files. The
  ## nested keys match dataset -> spatial data -> Background image dropdown.
  ## Images default to NO flip; the Spatial tab's "Flip vertically/horizontally"
  ## checkboxes let the user align it if a given dataset needs it (for this Visium
  ## H&E that is a vertical flip, matching Seurat's own SpatialPlot).
  "spatial_images" = list(
    "Mouse brain (Visium)" = list(
      "anterior1" = c(
        "Tissue background" = "extdata/examples/demo_spatial_visium_he.png"
      )
    ),
    "Mouse brain (Xenium)" = list(
      "fov" = list(
        "Tissue background" = list(
          path = "extdata/examples/spatial/xenium/dapi.png",
          bounds = c(xmin = 0, xmax = 5448.5, ymin = 0, ymax = 3538.55)
        )
      ),
      "fov_colour" = list(
        "Pink stain" = list(
          path = "extdata/examples/spatial/xenium/pink_stain_90.png",
          bounds = c(xmin = -3538.55, xmax = 0, ymin = 0, ymax = 5448.5)
        ),
        "Fluorescent yellow" = list(
          path = paste0(
            "extdata/examples/spatial/xenium/",
            "fluorescent_yellow_90.png"
          ),
          bounds = c(xmin = -3538.55, xmax = 0, ymin = 0, ymax = 5448.5)
        )
      )
    )
  ),
  ## Default alignment of the Visium H&E overlay, found by eye in the Spatial
  ## tab and captured here so the demo opens pre-aligned. The user can still
  ## adjust or Reset (which returns to these values, not to identity).
  "spatial_image_settings" = list(
    "Mouse brain (Visium)" = list(
      "anterior1" = list(
        "Tissue background" = list(
          offset_x = 600,
          offset_y = -750,
          scale_x = 1.55,
          scale_y = 1.55,
          flip_y = TRUE
        )
      )
    ),
    "Mouse ileum (MERFISH)" = list(
      "fov" = list(
        "Tissue background" = list(rotation = 90)
      )
    ),
    "Mouse brain (Xenium)" = list(
      "fov" = list(
        "Tissue background" = list(offset_y = -10, flip_y = TRUE)
      ),
      "fov_colour" = list(
        "Pink stain" = list(offset_x = 10, flip_x = FALSE, flip_y = TRUE),
        "Fluorescent yellow" = list(
          offset_x = 10,
          flip_x = FALSE,
          flip_y = TRUE
        )
      )
    )
  ),
  ## Plot rotation is independent of per-image alignment above and is resolved
  ## for one exact dataset + spatial entry. To turn an aligned image with its
  ## cells, give the image the same `rotation`; its offsets and flips stay as
  ## found on the unrotated section (they are applied before the rotation).
  "spatial_plot_rotation" = list(
    "Mouse ileum (MERFISH)" = c("fov" = 90)
  ),
  "cerebro_root" = ".",
  "welcome_message" = custom_welcome_message,
  ## One appearance per dataset, shared by every cell scatter page.
  "point_size" = c(
    "PBMC - Full (T+B)" = 5,
    "Mouse brain (Visium)" = 5,
    "Mouse hippocampus (Slide-seq v2)" = 5,
    "Mouse ileum (MERFISH)" = 5,
    "Mouse brain (Xenium)" = 5,
    "Mouse brain (Trekker)" = 5,
    "HLA & TCR" = 5
  ),
  "point_opacity" = c(
    "PBMC - Full (T+B)" = 1,
    "Mouse brain (Visium)" = 1,
    "Mouse hippocampus (Slide-seq v2)" = 1,
    "Mouse ileum (MERFISH)" = 1,
    "Mouse brain (Xenium)" = 1,
    "Mouse brain (Trekker)" = 1,
    "HLA & TCR" = 1
  ),
  "percentage_cells_to_show" = 100,
  "projections_show_hover_info" = TRUE
)
## The CRAN package ships only the PBMC demo. The spatial and HLA & TCR demos are
## used from the user cache when CerebroNexus::downloadDemoData() put them there;
## missing demos are left out (the Trekker demo is only in the source
## repository). A demo whose tissue images are missing is shown without them.
Cerebro.options <- local({
  options <- Cerebro.options
  image_paths <- function(x) {
    unlist(lapply(x, function(entry) {
      if (is.list(entry) && !is.null(entry$path)) {
        entry$path
      } else if (is.list(entry)) {
        image_paths(entry)
      } else {
        entry
      }
    }))
  }
  files <- options[["crb_file_to_load"]]
  if (requireNamespace("CerebroNexus", quietly = TRUE)) {
    for (name in names(files)[!file.exists(files)]) {
      files[[name]] <- CerebroNexus:::.demoDataPath(files[[name]])
    }
  }
  if (!all(file.exists(files))) {
    message(
      "Demo data sets not installed: ",
      paste(names(files)[!file.exists(files)], collapse = ", "),
      ". CerebroNexus::downloadDemoData() adds the spatial and HLA & TCR demos."
    )
    files <- files[file.exists(files)]
  }
  options[["crb_file_to_load"]] <- files
  for (key in c(
    "point_size",
    "point_opacity",
    "spatial_image_settings",
    "spatial_plot_rotation"
  )) {
    keep <- names(options[[key]]) %in% names(files)
    options[[key]] <- options[[key]][keep]
  }
  for (name in names(options[["spatial_images"]])) {
    images <- image_paths(options[["spatial_images"]][[name]])
    if (!name %in% names(files) || !all(file.exists(images))) {
      options[["spatial_images"]][[name]] <- NULL
      options[["spatial_image_settings"]][[name]] <- NULL
    }
  }
  options
})
## core_shim.R sources the HLA core from a checkout's ../R/hla_*.R. The
## installed copy of this app (runApp(system.file("app.R", package = ...))) has
## no R/ sources beside it, so take the core from the package it came with.
if (
  length(list.files("../R", pattern = "^hla_.*[.]R$")) == 0L &&
    requireNamespace("CerebroNexus", quietly = TRUE)
) {
  Cerebro.options <- c(
    Cerebro.options,
    list(".hla_core" = CerebroNexus:::.viewerHLACore())
  )
}
Cerebro.options <- Cerebro.options |>
  viewerAddMillionCellDemo() |>
  viewerAddRenDemo() |>
  viewerAddCosMxDemo() |>
  viewerAddTcellDemo() |>
  viewerAddAllenDemo() |>
  viewerAddEaeDemo() |>
  viewerAddMsDemo() |>
  viewerAddVisiumDemos() |>
  viewerAddXeniumPrimeDemo() |>
  viewerAddLargeDemo(
    Sys.getenv("CEREBRO_SLIDE_TAGS_DEMO_CRB"),
    "CEREBRO_SLIDE_TAGS_DEMO_CRB",
    "Slide-tags melanoma (RNA, spatial and TCR)",
    point_size = 4,
    point_opacity = 0.9
  )

options(shiny.maxRequestSize = 6 * 1024^2)

##----------------------------------------------------------------------------##
## The page now; the packages and the server code once the page is sent
##----------------------------------------------------------------------------##
viewer_app_environment <- environment()
viewer_start <- viewerStagedStart(
  packages = c(
    "shinydashboard",
    "shinyWidgets",
    "shinyjs",
    "DT",
    "plotly",
    "dplyr"
  ),
  load_server = function() {
    source("viewer/shiny_server.R", local = viewer_app_environment)
    get("server", envir = viewer_app_environment, inherits = FALSE)
  }
)
source("viewer/shiny_UI.R", local = TRUE)
source("viewer/transport_compat.R", local = TRUE)
## The page as a file, when an earlier process of this Viewer kept it.
source("viewer/core/kept_document.R", local = TRUE)
viewer_document <- viewerStagedDocument(
  viewer_start,
  viewerUiCacheKey(
    file.path(Cerebro.options[["cerebro_root"]], "viewer"),
    c(
      version = as.character(Cerebro.options[["cerebro_version"]]),
      www_prefix = as.character(cerebro_www_prefix %||% ""),
      transport = viewerDocumentTransport(viewerSockjsCompatEnabled())
    )
  )
)
## A page can ask for the first view of its Projection before its session
## exists, so the kept ones are published before the server code is loaded.
source("viewer/core/shared_resources.R", local = TRUE)
try(viewerFirstViewPublishKept(Cerebro.options), silent = TRUE)

##----------------------------------------------------------------------------##
## Shiny Server cannot carry binary WebSocket frames; wrap them there only
##----------------------------------------------------------------------------##
app_transport <- viewerApplyTransportCompat(
  viewer_start$ui(ui),
  viewer_start$server,
  Cerebro.options[["cerebro_root"]]
)

##----------------------------------------------------------------------------##
## launch app
##----------------------------------------------------------------------------##
shiny::shinyApp(
  ui = app_transport$ui,
  server = app_transport$server,
  uiPattern = viewerDatasetUiPattern(
    names(Cerebro.options[["crb_file_to_load"]])
  ),
  onStart = function() {
    ## With the page as a file nothing asks R for it: prepare at once.
    viewer_start$on_start(if (is.null(viewer_document$directory)) 1 else 0.05)
    viewer_document$on_start()
    ## Viewer Pack files a page may ask for before its session exists get
    ## their headers as soon as the web server runs.
    later::later(viewerSharedResourceHeaders, 0)
  }
)
