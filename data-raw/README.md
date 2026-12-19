# `data-raw/` — Data Preparation & Demo Pipelines

Reproducible data-preparation scripts. Excluded from package builds (`.Rbuildignore`).

| Path | Purpose |
|---|---|
| [`bundled/`](bundled/README.md) | Small demos shipped in `inst/extdata/examples/` |
| [`external/`](external/README.md) | Large public datasets, run by [`run-demo.R`](../run-demo.R) |
| [`fixtures/`](fixtures/README.md) | Test fixtures for the Builder UI and test suite |
| [`build_cell_surface_genes.R`](build_cell_surface_genes.R) | Builds the internal lookup table `R/sysdata.rda` |
| [`DATASETS.md`](DATASETS.md) | Provenance (citations, URLs, licences) of the shipped examples |

## Large demos: `run-demo.R`

Twelve public datasets (`1m`, `ren`, `tcell`, `allen`, `cosmx`, `eae`, `ms`, `xenium-prime`, `dlpfc`, `mouse_brain`, `breast`, `prostate`), each prepared as `source/` → `builder/` → `viewer/`. All options and the dataset table: [`external/README.md`](external/README.md).

**You must give `--data-dir`** (the full set is about 160 GB, so there is no default).

**Python for `dlpfc` and `mouse_brain`** (3.10 or newer, with `python3` or `python` on your PATH). Install the packages yourself; a missing one stops the run and is named. To use another Python, set `CEREBRO_PYTHON` to it.

```bash
# scanpy stack builds the dlpfc input; spatialdata, spatialdata-io and geopandas build mouse_brain's
pip install anndata scanpy igraph leidenalg spatialdata spatialdata-io geopandas
```

```bash
# Line breaks use \ (bash, zsh). In PowerShell, end the lines with ` instead.

# Try the four small Visium demos (about 2 GB)
Rscript run-demo.R \
  --data=dlpfc,mouse_brain,breast,prostate \
  --stage=viewer \
  --data-dir=D:/data/large-examples

# Prepare, then open the Viewer
Rscript run-demo.R \
  --data=breast \
  --data-dir=D:/data/large-examples

# Export a standalone Viewer app: a folder you can copy
Rscript run-demo.R \
  --data=breast,dlpfc \
  --export-app=D:/apps/visium-app \
  --data-dir=D:/data/large-examples

# Export every dataset into one app (about 160 GB to prepare, about 21 GB for the app)
Rscript run-demo.R \
  --data=1m,ren,tcell,allen,cosmx,eae,ms,xenium-prime,dlpfc,mouse_brain,breast,prostate \
  --export-app=D:/apps/all-demos \
  --data-dir=D:/data/large-examples
```

More examples:

```bash
# List the datasets and the data folder
Rscript run-demo.R --list

# Only download the original files (source/)
Rscript run-demo.R \
  --data=ren \
  --stage=source \
  --data-dir=D:/data/large-examples

# Stop after the Builder input (source/ + builder/)
Rscript run-demo.R \
  --data=breast \
  --stage=builder \
  --data-dir=D:/data/large-examples

# Open the Builder on that input
Rscript run-demo.R \
  --data=breast \
  --app=builder \
  --data-dir=D:/data/large-examples

# Also make the h5 version of the Visium demos (they default to embedded)
Rscript run-demo.R \
  --data=breast \
  --stage=viewer \
  --backend=h5 \
  --data-dir=D:/data/large-examples

# Redo a step that already exists
Rscript run-demo.R \
  --data=breast \
  --stage=viewer \
  --force \
  --data-dir=D:/data/large-examples

# Prepare every dataset, no app (about 160 GB)
Rscript run-demo.R \
  --data=1m,ren,tcell,allen,cosmx,eae,ms,xenium-prime,dlpfc,mouse_brain,breast,prostate \
  --stage=viewer \
  --data-dir=D:/data/large-examples
```

- `--stage=source|builder|viewer` stops after that step; `--app=builder` opens the Builder; `--backend=h5|embedded`; `--force` redoes a step.
- `--pictures=default|embedded|external`: tissue pictures inside the `.crb` or in files beside it. `default` lets each demo choose (the small ones embedded, the rest external). Both show in the Viewer and in exported apps.
- Files go to `<data-dir>/<dataset>/{source,builder,viewer}` (Visium folders are `visium-<id>`). Run the same command with the same `--data-dir` later and what exists is reused.
- Without `--data-dir`, `--export-app` still runs and keeps the working data in `DIR-data` next to the app, with a warning.
- Shortcut: `CEREBRO_DATA_DIR=D:/data/large-examples` in `~/.Renviron` replaces `--data-dir`.
