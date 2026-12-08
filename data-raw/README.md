# `data-raw/` — Data Preparation & Demo Pipelines

All reproducible data-preparation scripts for CerebroNexus live here. This directory is excluded from package builds (`.Rbuildignore`).

## Contents

- [Directory structure](#directory-structure)
- [Quick commands](#quick-commands)
- [Command examples](#command-examples)

## Directory structure

| Path | Purpose | Guide |
|---|---|---|
| [`bundled/`](bundled/README.md) | Small demos shipped inside `inst/extdata/examples/` (PBMC, spatial, HLA/TCR, Trekker) | [`bundled/README.md`](bundled/README.md) |
| [`external/`](external/README.md) | Large & multi-section real datasets downloaded on demand by [`run-demo.R`](../run-demo.R) | [`external/README.md`](external/README.md) |
| [`fixtures/`](fixtures/README.md) | Synthetic & real test fixtures for the Builder UI & test suite | [`fixtures/README.md`](fixtures/README.md) |
| [`build_cell_surface_genes.R`](build_cell_surface_genes.R) | Builds internal package lookup table (`R/sysdata.rda`) | — |
| [`DATASETS.md`](DATASETS.md) | Provenance registry (citations, URLs, licences) for shipped examples | [`DATASETS.md`](DATASETS.md) |

## Quick commands

```bash
# List external demos and check the active local data directory
Rscript run-demo.R --list

# Show all run-demo.R options
Rscript run-demo.R --help

# Download -> prepare Builder input -> build Viewer files -> open Viewer
Rscript run-demo.R --data=1m --data-dir=D:/data/large-examples
```

## Command examples

Demo IDs: `1m`, `ren`, `tcell`, `allen`, `cosmx`, `eae`, `ms`, `xenium-prime`, `dlpfc`, `mouse_brain`, `breast`, `prostate`. There is no `all` option; list the IDs you want. You must say where the data goes, with `--data-dir` or the `CEREBRO_DATA_DIR` environment variable; there is no default location, because the full set takes about 160 GB.

```bash
# One dataset, stop after downloading the original files (source/)
Rscript run-demo.R --data=breast --stage=source --data-dir=D:/data/large-examples

# One dataset, stop after the Builder input (source/ + builder/)
Rscript run-demo.R --data=breast --stage=builder --data-dir=D:/data/large-examples

# One dataset, stop after the Viewer files (source/ + builder/ + viewer/), no app
Rscript run-demo.R --data=breast --stage=viewer --backend=embedded --data-dir=D:/data/large-examples

# Prepare, then open the Viewer on the chosen datasets
Rscript run-demo.R --data=breast,dlpfc --data-dir=D:/data/large-examples

# Prepare the Builder input, then open the Builder (no viewer/ is made)
Rscript run-demo.R --data=breast --app=builder --data-dir=D:/data/large-examples

# The four small Visium demos (about 2 GB in total), a good first try
Rscript run-demo.R --data=dlpfc,mouse_brain,breast,prostate --stage=viewer --data-dir=D:/data/large-examples

# Every dataset, up to the Viewer files (about 160 GB; `ren` is the slowest)
Rscript run-demo.R --data=1m,ren,tcell,allen,cosmx,eae,ms,xenium-prime,dlpfc,mouse_brain,breast,prostate --stage=viewer --data-dir=D:/data/large-examples

# The Visium demos default to `embedded`; also make the `h5` version
Rscript run-demo.R --data=dlpfc,mouse_brain,breast,prostate --stage=viewer --backend=h5 --data-dir=D:/data/large-examples

# One standalone Viewer app (a folder you can copy) for several demos
Rscript run-demo.R --data=breast,dlpfc,mouse_brain,prostate --export-app=D:/apps/visium-app --data-dir=D:/data/large-examples

# Rebuild a stage that already exists
Rscript run-demo.R --data=breast --stage=viewer --force --data-dir=D:/data/large-examples
```

Files land in `<data-dir>/<folder>/{source,builder,viewer/{h5,embedded}}`. The folder is the dataset ID, except the four Visium demos, which use `visium-dlpfc`, `visium-mouse_brain`, `visium-breast` and `visium-prostate`. A finished stage is reused; `--force` rebuilds it. `dlpfc` and `mouse_brain` need `CEREBRO_PYTHON` to point at a Python with scanpy and spatialdata-io (see [`external/README.md`](external/README.md)).
