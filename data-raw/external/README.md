# `data-raw/external/` — External Large & Multi-Section Demos

Unified scripts to download, prepare official Builder inputs, and build Viewer `.crb` files for all 12 external real datasets driven by [`run-demo.R`](../../run-demo.R).

## Contents

- [CLI options (`run-demo.R`)](#cli-options-run-demor)
- [Data root & directory layout](#data-root--directory-layout)
- [Dataset catalog](#dataset-catalog)

## CLI options (`run-demo.R`)

| Option | Default | Description |
|---|---|---|
| `--data=IDS` | `1m` | Comma-separated dataset IDs (see [Dataset catalog](#dataset-catalog)) |
| `--stage=STAGE` | *(launch app)* | Stop after stage: `source` \| `builder` \| `viewer` |
| `--app=APP` | `viewer` | App to launch: `viewer` \| `builder` |
| `--backend=BACKEND` | per dataset | Viewer backend: `h5` \| `embedded` |
| `--data-dir=PATH` | env / cache | Root data directory (overrides `CEREBRO_DATA_DIR` / `CEREBRO_LARGE_CACHE`) |
| `--force` | `FALSE` | Force rebuild of the requested stage |
| `--prepare-only` | — | Alias for `--stage=viewer` |
| `--list` | — | List all 12 demos and active data root |
| `-h`, `--help` | — | Print usage and exit |

```bash
Rscript run-demo.R --list                                # list demos & data root
Rscript run-demo.R --data=1m                             # prepare & open Viewer
Rscript run-demo.R --data=cosmx,allen,eae,ms             # multi-section spatial demos
Rscript run-demo.R --data=dlpfc --stage=builder          # build Builder input only
Rscript run-demo.R --data=dlpfc --app=builder            # build & open Builder UI
Rscript run-demo.R --data=1m --data-dir=D:/data --force  # custom dir + force rebuild
```

## Data root & directory layout

| Priority | Source | Example |
|---|---|---|
| 1 | `--data-dir=<path>` / `data_dir` arg | `--data-dir=C:/Users/you/Projects/data/large-examples` |
| 2 | `CEREBRO_DATA_DIR` env var | Add to `~/.Renviron` to share across worktrees |
| 3 | `CEREBRO_LARGE_CACHE` env var | Legacy alias (supported for compatibility) |
| 4 | Default R user cache | `tools::R_user_dir("CerebroNexus", "cache")/large-examples` |

Every dataset uses three sibling folders under `<data_dir>/<id>/`:

| Folder | Contents | Notes |
|---|---|---|
| `source/` | Official downloaded files | Verified by size & checksum; never modified |
| `builder/` | Standard ecosystem object | Ready for Builder UI or CLI |
| `viewer/h5/` | `.crb` + `.h5` + companion assets + Viewer Pack | Used by all large datasets (and optional for Visium) |
| `viewer/embedded/` | `.crb` + companion assets + Viewer Pack | Default for Visium demos |

Existing complete outputs are reused automatically; pass `--force` (or `overwrite = TRUE`) to rebuild.

## Dataset catalog

| ID | Category | Script (`datasets/`) | Official `builder/` input | `viewer/` converter | Backends |
|---|---|---|---|---|---|
| `1m` | Single-cell (1.3M) | `mouse_brain_1m.R` | `mouse_brain_1m.h5ad` (Seurat SketchData) | `convertH5adToCerebro()` | `h5` |
| `ren` | Single-cell (1.46M + IR) | `covid_ren.R` | `COVID19_ALL.h5ad` + clinical/TCR/BCR | `convertH5adToCerebro()` | `h5` |
| `tcell` | Single-cell (398K + TCR) | `tcell_zheng.R` | `tcell_zheng.h5ad` (Harmony UMAP + TCR) | `convertH5adToCerebro()` | `h5` |
| `cosmx` | Spatial multi (8 sec) | `cosmx_nsclc.R` | `cosmx_nsclc_seurat.rds` (`ReadNanostring`) | `convertSeuratToCerebro()` | `h5` |
| `allen` | Spatial multi (59 sec) | `allen_merfish.R` | `allen_merfish.h5ad` (3.9M cells) | `convertH5adToCerebro()` | `h5` |
| `eae` | Spatial multi (44 sec) | `kukanja_spatial.R` | Official `.h5ad` (ISS) + DAPI | `convertH5adToCerebro()` | `h5` |
| `ms` | Spatial multi (6 sec) | `kukanja_spatial.R` | Official `.h5ad` (Xenium) + DAPI | `convertH5adToCerebro()` | `h5` |
| `xenium-prime` | Spatial 1-sec (5K + 4-stain) | `xenium_prime.R` | `xenium_prime_seurat.rds` (`LoadXenium`) | `convertSeuratToCerebro()` | `h5` |
| `dlpfc` | Visium multi (12 sec) | `visium.R` | `dlpfc_anndata.h5ad` (`scanpy.read_visium`) | `convertH5adToCerebro()` | `embedded`, `h5` |
| `mouse_brain` | Visium multi (4 sec) | `visium.R` | `mouse_brain_spatialdata.zip` (`spatialdata_io`) | `convertSpatialDataToCerebro()` | `embedded`, `h5` |
| `breast` | Visium multi (2 sec) | `visium.R` | `breast_spe.rds` (`VisiumIO::TENxVisiumList`) | `convertSCEToCerebro()` | `embedded`, `h5` |
| `prostate` | Visium multi (2 sec) | `visium.R` | `prostate_seurat.rds` (`Load10X_Spatial`) | `convertSeuratToCerebro()` | `embedded`, `h5` |

Sources, licences, and attribution notes live in [`attributions/`](attributions/).
