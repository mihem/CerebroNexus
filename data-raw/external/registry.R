## Single source of truth for all demos managed by run-demo.R and data-raw/external/.
##
## Each dataset script in `data-raw/external/datasets/` defines three entry points:
##   download_<fn>(data_dir = NULL, overwrite = FALSE)
##   prepare_builder_<fn>(data_dir = NULL, overwrite = FALSE)
##   prepare_viewer_<fn>(data_dir = NULL, backend = <default>, overwrite = FALSE)
## Scripts holding several demos (kukanja, visium) take the demo as the first
## argument (`set`).
##
## `pictures` is only on the demos that have tissue pictures: where run-demo.R
## keeps them by default, "embedded" (inside the CRB) or "external" (files beside
## it). Small ones stay embedded; `--pictures=` overrides it for all.

## One registry entry. The stage functions are looked up when called, so the
## dataset script only has to be sourced before a stage runs.
demo_entry <- function(
  id,
  script,
  fn,
  label,
  category,
  viewer_env,
  backends = "h5",
  pictures = NULL,
  point_size = 1,
  point_opacity = 0.5,
  set = NULL
) {
  stage <- function(prefix) {
    function(...) {
      f <- get(paste0(prefix, fn), mode = "function")
      if (is.null(set)) f(...) else f(set, ...)
    }
  }
  entry <- list(
    id = id,
    script = script,
    label = label,
    category = category,
    backends = backends,
    default_backend = backends[[1L]],
    viewer_env = viewer_env,
    point_size = point_size,
    point_opacity = point_opacity,
    download = stage("download_"),
    builder = stage("prepare_builder_"),
    viewer = stage("prepare_viewer_")
  )
  entry$pictures <- pictures
  entry
}

demo_registry <- function() {
  visium <- function(id, label, pictures) {
    demo_entry(
      id,
      "visium.R",
      "visium",
      label,
      "visium-multi",
      paste0("CEREBRO_VISIUM_", toupper(id), "_DEMO_CRB"),
      backends = c("embedded", "h5"),
      pictures = pictures,
      point_size = 3,
      point_opacity = 0.85,
      set = id
    )
  }
  entries <- list(
    demo_entry(
      "1m",
      "mouse_brain_1m.R",
      "1m",
      "10x E18 mouse brain (1.3M)",
      "single-cell",
      "CEREBRO_1M_DEMO_CRB"
    ),
    demo_entry(
      "ren",
      "covid_ren.R",
      "ren",
      "Ren et al. COVID-19 atlas (1.46M + TCR/BCR)",
      "single-cell",
      "CEREBRO_REN_DEMO_CRB"
    ),
    demo_entry(
      "cosmx",
      "cosmx_nsclc.R",
      "cosmx",
      "CosMx SMI NSCLC (8 sections)",
      "spatial-multi",
      "CEREBRO_COSMX_DEMO_CRB",
      point_opacity = 0.6
    ),
    demo_entry(
      "tcell",
      "tcell_zheng.R",
      "tcell",
      "Zheng et al. pan-cancer T cells (398K + TCR)",
      "single-cell",
      "CEREBRO_TCELL_DEMO_CRB"
    ),
    demo_entry(
      "allen",
      "allen_merfish.R",
      "allen",
      "Allen whole mouse brain MERFISH (59 sections, 3.9M)",
      "spatial-multi",
      "CEREBRO_ALLEN_DEMO_CRB",
      point_opacity = 0.6
    ),
    demo_entry(
      "eae",
      "kukanja_spatial.R",
      "kukanja",
      "Kukanja et al. mouse EAE ISS (44 sections)",
      "spatial-multi",
      "CEREBRO_EAE_DEMO_CRB",
      pictures = "external",
      point_opacity = 0.6,
      set = "eae"
    ),
    demo_entry(
      "ms",
      "kukanja_spatial.R",
      "kukanja",
      "Kukanja et al. human MS Xenium (6 sections)",
      "spatial-multi",
      "CEREBRO_MS_DEMO_CRB",
      pictures = "external",
      point_opacity = 0.6,
      set = "ms"
    ),
    demo_entry(
      "slide-tags-melanoma",
      "slide_tags_melanoma.R",
      "slide_tags",
      "Slide-tags melanoma (RNA, spatial and TCR)",
      "spatial-single",
      "CEREBRO_SLIDE_TAGS_DEMO_CRB",
      point_size = 4,
      point_opacity = 0.9
    ),
    demo_entry(
      "xenium-prime",
      "xenium_prime.R",
      "xenium_prime",
      "Mouse brain (Xenium Prime 5K)",
      "spatial-single",
      "CEREBRO_XENIUM_PRIME_DEMO_CRB",
      pictures = "embedded",
      point_size = 2,
      point_opacity = 0.9
    ),
    visium("dlpfc", "Human DLPFC (12 Visium sections, AnnData)", "external"),
    visium(
      "mouse_brain",
      "Mouse brain sagittal (4 Visium sections, SpatialData)",
      "external"
    ),
    visium(
      "breast",
      "Human breast cancer (2 Visium sections, SpatialExperiment)",
      "embedded"
    ),
    visium("prostate", "Human prostate (2 Visium sections, Seurat)", "embedded")
  )
  stats::setNames(entries, vapply(entries, `[[`, "", "id"))
}
