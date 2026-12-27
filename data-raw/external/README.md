# `data-raw/external/` — External Large & Multi-Section Demos

Unified scripts to download official public datasets, preprocess them through standard upstream workflows into Builder-ready objects (`builder/`), and export Viewer `.crb` files (`viewer/`) via CerebroNexus's own converters. Driven by [`run-demo.R`](../../run-demo.R).

## Contents

- [CLI options (`run-demo.R`)](#cli-options-run-demor)
- [Data root & directory layout](#data-root--directory-layout)
- [Exporting a standalone app](#exporting-a-standalone-app)
- [Dataset overview](#dataset-overview)
- [Processing pipeline (`source/` → `builder/` → `viewer/`)](#processing-pipeline-source--builder--viewer)

## CLI options (`run-demo.R`)

| Option | Default | Description |
|---|---|---|
| `--data=IDS` | `1m` | Comma-separated dataset IDs (see [Dataset overview](#dataset-overview)) |
| `--stage=STAGE` | *(launch app)* | Stop after stage: `source` \| `builder` \| `viewer` |
| `--app=APP` | `viewer` | App to launch: `viewer` \| `builder` |
| `--backend=BACKEND` | per dataset | Viewer backend: `h5` \| `embedded` |
| `--pictures=WHERE` | `default` | Tissue pictures of the spatial demos: `default` (each demo's own choice) \| `embedded` (inside the `.crb`) \| `external` (files beside it). See [Pictures](#pictures) |
| `--data-dir=PATH` | *(required)* | Root data directory. Or set `CEREBRO_DATA_DIR`; there is no default location |
| `--export-app=DIR` | — | Prepare the chosen demos' `viewer/`, then write **one standalone Viewer app** into `DIR` (all chosen demos in it) and exit. See [Exporting a standalone app](#exporting-a-standalone-app) |
| `--force` | `FALSE` | Force rebuild of the requested stage. With `--export-app` it only replaces `DIR`; data is never rebuilt |
| `--prepare-only` | — | Alias for `--stage=viewer` |
| `--list` | — | List all registered demos and active data root |
| `-h`, `--help` | — | Print usage and exit |

```bash
Rscript run-demo.R --list                                # list demos & active data root
Rscript run-demo.R --data=1m --data-dir=D:/data/large-examples  # prepare & open Viewer
Rscript run-demo.R --data=cosmx,allen,eae,ms --data-dir=D:/data/large-examples  # multi-section spatial demos
Rscript run-demo.R --data=dlpfc --stage=builder --data-dir=D:/data/large-examples  # build Builder input only
Rscript run-demo.R --data=dlpfc --app=builder --data-dir=D:/data/large-examples  # build & open Builder UI
Rscript run-demo.R --data=1m --data-dir=D:/data --force  # custom dir + force rebuild
```

## Data root & directory layout

| Priority | Source | Example |
|---|---|---|
| 1 | `--data-dir=<path>` / `data_dir` arg | `--data-dir=C:/Users/you/Projects/data/large-examples` |
| 2 | `CEREBRO_DATA_DIR` env var | Add to `~/.Renviron` to share across worktrees |
| 3 | `CEREBRO_LARGE_CACHE` env var | Legacy alias (supported for compatibility) |

A cache from the older `data-raw/large-demo` scripts keeps its downloads in the same `<dataset>/source/` folders, so a file of the same name is not downloaded again. Its `<dataset>/prepared/` folders are not read; delete them.

There is no default location. The data takes up to about 160 GB, so `run-demo.R` stops with an error unless you pass `--data-dir` or set `CEREBRO_DATA_DIR`; nothing is written to your user profile or R cache.

Every dataset uses three sibling folders under `<data_dir>/<folder>/` (for example `visium-breast/`, `visium-prostate/`, `visium-dlpfc/`, `visium-mouse_brain/`, `xenium-prime/`, `cosmx/`, `eae/`, `ms/`):

| Folder | Contents | Notes |
|---|---|---|
| `source/` | Official downloaded files | Verified by size & checksum; never modified |
| `builder/` | Standard ecosystem object | Directly importable in Builder UI or CLI |
| `viewer/h5/` | `.crb` + `.h5` + companion assets + Viewer Pack | Used by all large datasets (optional for Visium) |
| `viewer/embedded/` | `.crb` + companion assets + Viewer Pack | Default for Visium demos |

### Optional R & Python dependencies

- **R demo dependencies**: `VisiumIO`, `scran`, `scater`, `scuttle`, `BiocIO`, and `hdf5r` are used by the SpatialExperiment / Visium / HDF5 demo builders.
- The T-cell Builder stage requires the R package `harmony` for batch correction.
- **Python (`CEREBRO_PYTHON` / WSL)**: `visium-dlpfc` and `visium-mouse_brain` SpatialData/AnnData builders require Python with `scanpy`, `anndata`, `spatialdata-io`, and `geopandas`.

Existing complete outputs are reused automatically; pass `--force` (or `overwrite = TRUE`) to rebuild. Rebuild older Builder inputs with `--data=1m,tcell,cosmx,xenium-prime --stage=builder --force` before regenerating the Viewer files with `--stage=viewer --force` to pick up the revised analyses, morphology and unassigned cells.

## Pictures

Seven demos have tissue pictures. Each keeps them either **inside the `.crb`** (embedded) or **in files beside it** (external); `--pictures` chooses:

| `--pictures=` | Result |
|---|---|
| `default` | each demo's own choice: `breast`, `prostate` and `xenium-prime` (small) embedded; `eae`, `ms`, `dlpfc` and `mouse_brain` external |
| `embedded` | all inside the `.crb` |
| `external` | all in files beside the `.crb` |

```bash
Rscript run-demo.R --data=ms,breast --pictures=external --data-dir=D:/data/large-examples
```

- External: each picture is a file in `<name>.pictures/` beside the `.crb`, with a `pictures.rds` list of their bounds. The `.crb` is smaller (`ms` 74 → 65 MB, `breast` 103 → 91 MB).
- The option also converts demos that are already prepared, in either direction, with no rebuild.
- The Viewer and `--export-app` read `<name>.pictures/` whenever it exists and pass it on as `spatial_images`, so an exported app carries the pictures too (under `spatial-assets/`).

## Exporting a standalone app

```bash
# one demo -> one app folder
Rscript run-demo.R --data=breast --export-app=D:/apps/breast-app --data-dir=D:/data/large-examples

# several demos -> one app with a dataset switcher
Rscript run-demo.R --data=breast,dlpfc,mouse_brain,prostate --export-app=D:/apps/visium-app --data-dir=D:/data/large-examples

# run it, or copy the folder to another machine that has CerebroNexus installed
Rscript -e "shiny::runApp('D:/apps/visium-app')"
```

`DIR` holds `app.R` and the Viewer data (`.crb`, plus `.h5`, pictures and the Viewer Pack where a demo has them); it has no `source/` or `builder/`. The data is copied into `DIR`, so the folder stands alone. `DIR` must be new or empty; `--force` replaces it.

The working data (`source/`, `builder/`, `viewer/`) goes to `--data-dir` as usual and is reused by later exports. Like every run, `--export-app` stops when neither `--data-dir` nor `CEREBRO_DATA_DIR` is given.

## Dataset overview

| ID | Content | Scale | Source & licence |
|---|---|---|---|
| `1m` | Mouse E18 brain, scRNA-seq | 1,306,127 cells, 27,998 genes | 10x Genomics 1M neurons (Cell Ranger 1.3.0) |
| `ren` | Human COVID-19 immune atlas + TCR/BCR | 1,462,702 cells, 503K paired TCR/BCR | Ren et al., *Cell* 2021 (HCA + GEO GSE158055) |
| `tcell` | Pan-cancer T-cell atlas + TCR | 397,810 cells, 316 patients, 21 cancers | Zheng et al., *Science* 2021 (Zenodo 5461803, CC BY 4.0) |
| `cosmx` | Human NSCLC FFPE, CosMx SMI | 793,744 cells, 8 sections, 960 genes | He et al., *Nat Biotechnol* 2022 (NanoString public S3) |
| `allen` | Whole mouse brain MERFISH | 3,938,808 cells, 59 sections, 550 genes | Yao et al., *Nature* 2023 (Allen Brain Cell Atlas, CC BY-NC 4.0) |
| `eae` | Mouse EAE spinal cord, ISS | 592,421 cells in Builder, 270,878 cells across 44 spinal sections in Viewer | Kukanja et al., *Cell* 2024 (Zenodo 8037425, CC BY 4.0) |
| `ms` | Human MS spinal cord, Xenium | 660,801 cells, 6 sections, 266 genes | Kukanja et al., *Cell* 2024 (Zenodo 8037425, CC BY 4.0) |
| `slide-tags-melanoma` | Human melanoma | 2,535 nuclei, 14,807 genes, 1,020 CD8 annotations | [SCP2176 and related sources](attributions/slide_tags.md) |
| `xenium-prime` | Mouse brain coronal, Xenium Prime 5K | 63,173 cells, 5,006 genes, 4-stain OME-TIFF | 10x Genomics (XOA 3.0.0) |
| `dlpfc` | Human DLPFC, Visium + H&E | 47,681 spots, 12 sections (3 donors) | Maynard et al., *Nat Neurosci* 2021 (S3 + HumanPilot) |
| `mouse_brain` | Mouse brain sagittal, Visium + H&E | 12,164 spots, 4 sections | 10x Genomics (Space Ranger 1.1.0, CC BY 4.0) |
| `breast` | Human breast cancer, Visium + H&E | 7,785 spots, 2 sections | 10x Genomics (Space Ranger 1.1.0, CC BY 4.0) |
| `prostate` | Human prostate (cancer & normal), Visium + H&E | 6,914 spots, 2 sections | 10x Genomics (Space Ranger 1.3.0, CC BY 4.0) |

Detailed provenance and licences live in [`attributions/`](attributions/).

## Processing pipeline (`source/` → `builder/` → `viewer/`)

```text
source/  ──(official upstream reader & workflow)──▶  builder/  ──(CerebroNexus converter + buildViewerPack)──▶  viewer/{h5,embedded}/
```

| ID | Script (`datasets/`) | `source/` format | Official `builder/` workflow & output | `viewer/` exporter & backends |
|---|---|---|---|---|
| `1m` | `mouse_brain_1m.R` | 10x `.h5` matrix | 50K Seurat sketch (seed 123, resolution 1) + ProjectUMAP and 15-neighbour voting + CSR copy → `mouse_brain_1m.h5ad` | `convertH5adToCerebro()` (`h5`) |
| `ren` | `covid_ren.R` | `.h5ad.tar.gz` + CSV/XLSX/TSV | Unpacked/linked `COVID19_ALL.h5ad` + clinical & TCR/BCR tables | `readH5adAsSCE(.stream_x)` + `convertSCEToCerebro()` + `addImmuneRepertoire()` (`h5`) |
| `tcell` | `tcell_zheng.R` | 70 `.sce.rds` + meta/TCR tarballs | Merge 70 SCEs by gene symbol (at least 20 cells), batch-specific variable genes and scaling + Harmony UMAP → `tcell_zheng.h5ad` + `tcr.rds` | `convertH5adToCerebro()` + `addImmuneRepertoire()` (`h5`) |
| `cosmx` | `cosmx_nsclc.R` | 8 section `.tar.gz` flat files | `Seurat::ReadNanostring()` + `merge()` + `NormalizeData()` + UMAP → `cosmx_nsclc_seurat.rds` | `exportFromSeurat()` (`h5`) |
| `allen` | `allen_merfish.R` | Log2 `.h5ad` + cell/gene CSVs | Join taxonomy/colors/spatial coords + PCA/UMAP → `allen_merfish.h5ad` | `convertH5adToCerebro()` (`h5`) |
| `eae`, `ms` | `kukanja_spatial.R` | Official `.h5ad.zip` | Unpacked official `.h5ad` | `readH5adAsSCE()` + spinal section selection + `convertSCEToCerebro()` + resampled DAPI `.pictures/` (`h5`) |
| `slide-tags-melanoma` | `slide_tags_melanoma.R` | Broad coordinates, MultiGATE RNA, Table 9 | Barcode-aligned H5AD, Figure 4e maps and enrichment | Linked views with TRB ranks (`h5`) |
| `xenium-prime` | `xenium_prime.R` | 10x `outs.zip` (13.3 GB) | `Seurat::LoadXenium()` + 10x clusters/UMAP → `xenium_prime_seurat.rds` + 4-stain `morphology.png`/`.json` | `convertSeuratToCerebro()` + embedded microscopy (`h5`) |
| `dlpfc` | `visium.R` | 12 sections (`.h5` + spatial) | `scanpy.read_visium()` + scanpy workflow (`visium_official_input.py`) → `dlpfc_anndata.h5ad` | `convertH5adToCerebro()` (`embedded`, `h5`) |
| `mouse_brain` | `visium.R` | 4 sections (`.h5` + spatial) | `spatialdata_io.visium()` + scanpy workflow (`visium_official_input.py`) → `mouse_brain_spatialdata.zip` | `convertSpatialDataToCerebro()` (`embedded`, `h5`) |
| `breast` | `visium.R` | 2 sections (`.h5` + spatial) | `VisiumIO::TENxVisiumList()` + `scuttle`/`scran`/`scater` → `breast_spe.rds` | `convertSCEToCerebro()` (`embedded`, `h5`) |
| `prostate` | `visium.R` | 2 sections (`.h5` + spatial) | `Seurat::Load10X_Spatial()` + `merge()` + Seurat workflow → `prostate_seurat.rds` | `convertSeuratToCerebro()` (`embedded`, `h5`) |

> Python inputs (`dlpfc`, `mouse_brain`) require `scanpy`, `anndata`, `igraph`, `leidenalg`, and `spatialdata-io` (plus `spatialdata` and `geopandas` for `mouse_brain`) in the `python3`/`python` on your PATH; if one is missing, the run stops and names it. To use another Python, set `CEREBRO_PYTHON` (on Windows, `wsl.exe -e /path/to/venv/bin/python` works automatically). `xenium-prime` microscopy decoding requires `RBioFormats` (with Java) and `png`.

### Receptor input checks

Run `Rscript run-demo.R --check-immune --data-dir=PATH` for the [Scirpy fixtures](https://github.com/scverse/scirpy/tree/c4d3d9a3f92a1a746487f3ac386b9828abf452ed/src/scirpy/tests/data). The manifest pins seven files by SHA-256. Separate per-cell record counts under immune-checks/reference are import baselines, not clonotype assignments. This mode does not start the app. Add --force to refresh inputs.
See [source terms and local baseline checks](receptor_groups.md#validation-inputs-and-source-terms).
See [exact receptor groups](receptor_groups.md) for field mapping, Builder, Viewer, export and migration.
