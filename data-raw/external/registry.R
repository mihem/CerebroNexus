## Single source of truth for all demos managed by run-demo.R and data-raw/external/.
##
## Each dataset script in `data-raw/external/datasets/` defines three entry points:
##   download_<fn>(data_dir = NULL, overwrite = FALSE)
##   prepare_builder_<fn>(data_dir = NULL, overwrite = FALSE)
##   prepare_viewer_<fn>(data_dir = NULL, backend = <default>, overwrite = FALSE)
## (For multi-dataset scripts like kukanja and visium, the dataset id is passed
## as the first argument.)
##
## `pictures` is only on the demos that have tissue pictures: where run-demo.R
## keeps them by default, "embedded" (inside the CRB) or "external" (files beside
## it). Small ones stay embedded; `--pictures=` overrides it for all.

demo_registry <- function() {
  list(
    "1m" = list(
      id = "1m",
      script = "mouse_brain_1m.R",
      label = "10x E18 mouse brain (1.3M)",
      category = "single-cell",
      backends = "h5",
      default_backend = "h5",
      viewer_env = "CEREBRO_1M_DEMO_CRB",
      point_size = 1,
      point_opacity = 0.5,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_1m(data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_1m(data_dir = data_dir, overwrite = overwrite)
      },
      viewer = function(data_dir = NULL, backend = "h5", overwrite = FALSE) {
        prepare_viewer_1m(
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    ren = list(
      id = "ren",
      script = "covid_ren.R",
      label = "Ren et al. COVID-19 atlas (1.46M + TCR/BCR)",
      category = "single-cell",
      backends = "h5",
      default_backend = "h5",
      viewer_env = "CEREBRO_REN_DEMO_CRB",
      point_size = 1,
      point_opacity = 0.5,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_ren(data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_ren(data_dir = data_dir, overwrite = overwrite)
      },
      viewer = function(data_dir = NULL, backend = "h5", overwrite = FALSE) {
        prepare_viewer_ren(
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    cosmx = list(
      id = "cosmx",
      script = "cosmx_nsclc.R",
      label = "CosMx SMI NSCLC (8 sections)",
      category = "spatial-multi",
      backends = "h5",
      default_backend = "h5",
      viewer_env = "CEREBRO_COSMX_DEMO_CRB",
      point_size = 1,
      point_opacity = 0.6,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_cosmx(data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_cosmx(data_dir = data_dir, overwrite = overwrite)
      },
      viewer = function(data_dir = NULL, backend = "h5", overwrite = FALSE) {
        prepare_viewer_cosmx(
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    tcell = list(
      id = "tcell",
      script = "tcell_zheng.R",
      label = "Zheng et al. pan-cancer T cells (398K + TCR)",
      category = "single-cell",
      backends = "h5",
      default_backend = "h5",
      viewer_env = "CEREBRO_TCELL_DEMO_CRB",
      point_size = 1,
      point_opacity = 0.5,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_tcell(data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_tcell(data_dir = data_dir, overwrite = overwrite)
      },
      viewer = function(data_dir = NULL, backend = "h5", overwrite = FALSE) {
        prepare_viewer_tcell(
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    allen = list(
      id = "allen",
      script = "allen_merfish.R",
      label = "Allen whole mouse brain MERFISH (59 sections, 3.9M)",
      category = "spatial-multi",
      backends = "h5",
      default_backend = "h5",
      viewer_env = "CEREBRO_ALLEN_DEMO_CRB",
      point_size = 1,
      point_opacity = 0.6,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_allen(data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_allen(data_dir = data_dir, overwrite = overwrite)
      },
      viewer = function(data_dir = NULL, backend = "h5", overwrite = FALSE) {
        prepare_viewer_allen(
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    eae = list(
      id = "eae",
      script = "kukanja_spatial.R",
      label = "Kukanja et al. mouse EAE ISS (44 sections)",
      category = "spatial-multi",
      backends = "h5",
      default_backend = "h5",
      viewer_env = "CEREBRO_EAE_DEMO_CRB",
      pictures = "external",
      point_size = 1,
      point_opacity = 0.6,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_kukanja("eae", data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_kukanja(
          "eae",
          data_dir = data_dir,
          overwrite = overwrite
        )
      },
      viewer = function(data_dir = NULL, backend = "h5", overwrite = FALSE) {
        prepare_viewer_kukanja(
          "eae",
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    ms = list(
      id = "ms",
      script = "kukanja_spatial.R",
      label = "Kukanja et al. human MS Xenium (6 sections)",
      category = "spatial-multi",
      backends = "h5",
      default_backend = "h5",
      viewer_env = "CEREBRO_MS_DEMO_CRB",
      pictures = "external",
      point_size = 1,
      point_opacity = 0.6,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_kukanja("ms", data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_kukanja(
          "ms",
          data_dir = data_dir,
          overwrite = overwrite
        )
      },
      viewer = function(data_dir = NULL, backend = "h5", overwrite = FALSE) {
        prepare_viewer_kukanja(
          "ms",
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    "xenium-prime" = list(
      id = "xenium-prime",
      script = "xenium_prime.R",
      label = "Mouse brain (Xenium Prime 5K)",
      category = "spatial-single",
      backends = "h5",
      default_backend = "h5",
      viewer_env = "CEREBRO_XENIUM_PRIME_DEMO_CRB",
      pictures = "embedded",
      point_size = 2,
      point_opacity = 0.9,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_xenium_prime(data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_xenium_prime(data_dir = data_dir, overwrite = overwrite)
      },
      viewer = function(data_dir = NULL, backend = "h5", overwrite = FALSE) {
        prepare_viewer_xenium_prime(
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    dlpfc = list(
      id = "dlpfc",
      script = "visium.R",
      label = "Human DLPFC (12 Visium sections, AnnData)",
      category = "visium-multi",
      backends = c("embedded", "h5"),
      default_backend = "embedded",
      viewer_env = "CEREBRO_VISIUM_DLPFC_DEMO_CRB",
      pictures = "external",
      point_size = 3,
      point_opacity = 0.85,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_visium("dlpfc", data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_visium(
          "dlpfc",
          data_dir = data_dir,
          overwrite = overwrite
        )
      },
      viewer = function(
        data_dir = NULL,
        backend = "embedded",
        overwrite = FALSE
      ) {
        prepare_viewer_visium(
          "dlpfc",
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    mouse_brain = list(
      id = "mouse_brain",
      script = "visium.R",
      label = "Mouse brain sagittal (4 Visium sections, SpatialData)",
      category = "visium-multi",
      backends = c("embedded", "h5"),
      default_backend = "embedded",
      viewer_env = "CEREBRO_VISIUM_MOUSE_BRAIN_DEMO_CRB",
      pictures = "external",
      point_size = 3,
      point_opacity = 0.85,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_visium(
          "mouse_brain",
          data_dir = data_dir,
          overwrite = overwrite
        )
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_visium(
          "mouse_brain",
          data_dir = data_dir,
          overwrite = overwrite
        )
      },
      viewer = function(
        data_dir = NULL,
        backend = "embedded",
        overwrite = FALSE
      ) {
        prepare_viewer_visium(
          "mouse_brain",
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    breast = list(
      id = "breast",
      script = "visium.R",
      label = "Human breast cancer (2 Visium sections, SpatialExperiment)",
      category = "visium-multi",
      backends = c("embedded", "h5"),
      default_backend = "embedded",
      viewer_env = "CEREBRO_VISIUM_BREAST_DEMO_CRB",
      pictures = "embedded",
      point_size = 3,
      point_opacity = 0.85,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_visium("breast", data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_visium(
          "breast",
          data_dir = data_dir,
          overwrite = overwrite
        )
      },
      viewer = function(
        data_dir = NULL,
        backend = "embedded",
        overwrite = FALSE
      ) {
        prepare_viewer_visium(
          "breast",
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    ),
    prostate = list(
      id = "prostate",
      script = "visium.R",
      label = "Human prostate (2 Visium sections, Seurat)",
      category = "visium-multi",
      backends = c("embedded", "h5"),
      default_backend = "embedded",
      viewer_env = "CEREBRO_VISIUM_PROSTATE_DEMO_CRB",
      pictures = "embedded",
      point_size = 3,
      point_opacity = 0.85,
      download = function(data_dir = NULL, overwrite = FALSE) {
        download_visium("prostate", data_dir = data_dir, overwrite = overwrite)
      },
      builder = function(data_dir = NULL, overwrite = FALSE) {
        prepare_builder_visium(
          "prostate",
          data_dir = data_dir,
          overwrite = overwrite
        )
      },
      viewer = function(
        data_dir = NULL,
        backend = "embedded",
        overwrite = FALSE
      ) {
        prepare_viewer_visium(
          "prostate",
          data_dir = data_dir,
          backend = backend,
          overwrite = overwrite
        )
      }
    )
  )
}
