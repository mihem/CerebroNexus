# `data-raw/` — Data Preparation & Demo Pipelines

All reproducible data-preparation scripts for CerebroNexus live here. This directory is excluded from package builds (`.Rbuildignore`).

## Contents

- [Directory structure](#directory-structure)
- [Large demos with `run-demo.R`](#large-demos-with-run-demor)
  - [Before you start](#before-you-start)
  - [Choose datasets](#choose-datasets)
  - [Common tasks](#common-tasks)
  - [Where the files go, and what is reused](#where-the-files-go-and-what-is-reused)

## Directory structure

| Path | Purpose | Guide |
|---|---|---|
| [`bundled/`](bundled/README.md) | Small demos shipped inside `inst/extdata/examples/` (PBMC, spatial, HLA/TCR, Trekker) | [`bundled/README.md`](bundled/README.md) |
| [`external/`](external/README.md) | Large & multi-section real datasets, downloaded on demand and run by [`run-demo.R`](../run-demo.R) | [`external/README.md`](external/README.md) |
| [`fixtures/`](fixtures/README.md) | Synthetic & real test fixtures for the Builder UI & test suite | [`fixtures/README.md`](fixtures/README.md) |
| [`build_cell_surface_genes.R`](build_cell_surface_genes.R) | Builds the internal package lookup table (`R/sysdata.rda`) | — |
| [`DATASETS.md`](DATASETS.md) | Provenance registry (citations, URLs, licences) for the shipped examples | [`DATASETS.md`](DATASETS.md) |

## Large demos with `run-demo.R`

[`run-demo.R`](../run-demo.R) (repository root) turns twelve public datasets into Builder inputs, Viewer files and, if you want, a standalone Viewer app. Per dataset it goes `source/` (official download) → `builder/` (input for the Builder) → `viewer/` (`.crb` for the Viewer). Every option is listed in [`external/README.md`](external/README.md); this section is the short version.

### Before you start

1. **Say where the data goes, with `--data-dir=<path>` on every command.** The examples below use `D:/data/large-examples`; use any folder with enough space. The full set takes about 160 GB, so there is no default location: without `--data-dir`, `run-demo.R` stops at once and writes nothing.
2. **Python, only for Visium `dlpfc` and `mouse_brain`.** Their Builder inputs come from Python libraries (`scanpy`, `spatialdata-io`), so install Python with them yourself: `pip install anndata scanpy igraph leidenalg spatialdata spatialdata-io geopandas`. `run-demo.R` uses the `python3` or `python` on your PATH, and if a package is missing it stops and names it. The other ten datasets (`breast` and `prostate` use R only) and any `viewer/` folder that already exists do not need Python.
3. Run from a repository checkout with the `pkgload` package installed.

Tired of typing `--data-dir`? Put `CEREBRO_DATA_DIR=D:/data/large-examples` in `~/.Renviron` (the same on Windows, Linux and macOS) and leave the option out; `--data-dir` still wins when both are given. To use a Python other than the one on your PATH, set `CEREBRO_PYTHON` to it (on Windows, `wsl.exe -e /path/to/venv/bin/python` works).

### Choose datasets

Pass IDs to `--data=`, comma-separated. There is no `all` option.

| IDs | What | Disk (all stages) |
|---|---|---|
| `dlpfc`, `mouse_brain`, `breast`, `prostate` | Visium with H&E, 2 to 12 sections | about 2 GB for the four |
| `eae`, `ms` | Spatial spinal cord (ISS, Xenium), 52 and 6 sections | 5 GB, 4 GB |
| `1m`, `tcell`, `allen`, `cosmx`, `xenium-prime` | 1.3M-cell brain, pan-cancer T cells, MERFISH, CosMx, Xenium Prime | 11 to 19 GB each |
| `ren` | COVID-19 atlas, 1.46M cells with TCR/BCR | about 80 GB, the slowest |

Not sure what is there? `Rscript run-demo.R --list` prints the IDs and the data root.

For a first try, use the four small Visium datasets.

### Common tasks

Replace `D:/data/large-examples` with your folder.

| I want to… | Command |
|---|---|
| Try the four small Visium demos, no app | `Rscript run-demo.R --data=dlpfc,mouse_brain,breast,prostate --stage=viewer --data-dir=D:/data/large-examples` |
| Open the Viewer on some demos | `Rscript run-demo.R --data=breast,dlpfc --data-dir=D:/data/large-examples` |
| Open the Builder on a demo's input | `Rscript run-demo.R --data=breast --app=builder --data-dir=D:/data/large-examples` |
| **Export a standalone Viewer app** (a folder you can copy) | `Rscript run-demo.R --data=breast,dlpfc --export-app=D:/apps/visium-app --data-dir=D:/data/large-examples` |
| Only download the original files | `Rscript run-demo.R --data=ren --stage=source --data-dir=D:/data/large-examples` |
| Stop after the Builder input | `Rscript run-demo.R --data=breast --stage=builder --data-dir=D:/data/large-examples` |
| Prepare everything, no app (about 160 GB) | `Rscript run-demo.R --data=1m,ren,tcell,allen,cosmx,eae,ms,xenium-prime,dlpfc,mouse_brain,breast,prostate --stage=viewer --data-dir=D:/data/large-examples` |
| Also make the `h5` version of the Visium demos (they default to `embedded`) | `Rscript run-demo.R --data=breast --stage=viewer --backend=h5 --data-dir=D:/data/large-examples` |
| Redo a stage that already exists | `Rscript run-demo.R --data=breast --stage=viewer --force --data-dir=D:/data/large-examples` |

`--stage` is `source`, `builder` or `viewer`; leave it out to prepare the Viewer files and open the app. `--export-app` cannot be combined with `--stage` or `--app=builder`.

**Standalone app.** `--export-app=DIR` writes one app that holds every dataset you listed (with a dataset switcher). `DIR` must be new or empty (`--force` replaces it). The Viewer files are copied in, so the folder stands alone: start it with `Rscript -e "shiny::runApp('D:/apps/visium-app')"`, or copy it to another machine that has CerebroNexus installed. It has no `source/` or `builder/`. Leave out `--data-dir` (and `CEREBRO_DATA_DIR`) and `--export-app` still runs: it keeps the working data in `DIR-data` next to the app and warns you.

### Where the files go, and what is reused

```text
<data dir>/
├── 1m/                      the dataset ID ...
├── visium-breast/           ... except Visium: visium-dlpfc, visium-mouse_brain, visium-breast, visium-prostate
│   ├── source/              official downloads, never changed
│   ├── builder/             what the Builder opens (.rds, .h5ad, .zip)
│   └── viewer/
│       ├── embedded/        .crb with the matrix inside   (Visium only)
│       └── h5/              .crb + .h5 matrix beside it
```

Run the same command with the same data directory again, months later, and finished work is reused: a `viewer/` that is there is used as it is, a missing one is rebuilt from `builder/`, and a missing `builder/` from `source/`. Files in `source/` that are present and the right size are not downloaded again. Nothing checks which CerebroNexus version made the files; to rebuild them with newer code, run `--stage=viewer --force` for that dataset first. Exporting an app never rebuilds data, even with `--force`.
