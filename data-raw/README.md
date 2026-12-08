# `data-raw/` — Data Preparation & Demo Pipelines

All reproducible data-preparation scripts for CerebroNexus live here. This directory is excluded from package builds (`.Rbuildignore`).

## Contents

- [Directory structure](#directory-structure)
- [Large demos with `run-demo.R`](#large-demos-with-run-demor)
  - [Set up once](#set-up-once)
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

### Set up once

1. **Choose where the data goes** (skip this only if you pass `--data-dir=<path>` in every command). The full set takes about 160 GB, so there is no default location; without one, `run-demo.R` stops at once and writes nothing. Set it once and leave `--data-dir` out of every command below:

   Any one of these works. The `~/.Renviron` line is the same on Windows, Linux and macOS and applies to every R session:

   ```text
   # ~/.Renviron  (all systems; create the file if it does not exist)
   CEREBRO_DATA_DIR=D:/data/large-examples
   ```

   ```powershell
   # Windows PowerShell: for new sessions
   setx CEREBRO_DATA_DIR D:/data/large-examples
   ```

   ```bash
   # Linux / macOS: add to ~/.bashrc or ~/.zshrc, then open a new terminal
   export CEREBRO_DATA_DIR=$HOME/data/large-examples
   ```

   `--data-dir=<path>` on the command line overrides all of them.
2. **Only if you build Visium `dlpfc` or `mouse_brain`:** their Builder inputs come from Python libraries (`scanpy` for `dlpfc`, `spatialdata-io` for `mouse_brain`), so point `CEREBRO_PYTHON` at a Python that has `scanpy`, `anndata`, `igraph`, `leidenalg` and `spatialdata-io` (on Windows, `wsl.exe -e /path/to/venv/bin/python` works). Without it those two stop at the Builder-input step with an error; the other ten datasets (`breast` and `prostate` use R only) and any `viewer/` folder that already exists do not need Python. Details in [`external/README.md`](external/README.md#processing-pipeline-source--builder--viewer).
3. Run from a repository checkout with the `pkgload` package installed.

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

With `CEREBRO_DATA_DIR` set. Add `--data-dir=<path>` to any command if you did not.

| I want to… | Command |
|---|---|
| Try the four small Visium demos, no app | `Rscript run-demo.R --data=dlpfc,mouse_brain,breast,prostate --stage=viewer` |
| Open the Viewer on some demos | `Rscript run-demo.R --data=breast,dlpfc` |
| Open the Builder on a demo's input | `Rscript run-demo.R --data=breast --app=builder` |
| **Export a standalone Viewer app** (a folder you can copy) | `Rscript run-demo.R --data=breast,dlpfc --export-app=D:/apps/visium-app` |
| Only download the original files | `Rscript run-demo.R --data=ren --stage=source` |
| Stop after the Builder input | `Rscript run-demo.R --data=breast --stage=builder` |
| Prepare everything, no app (about 160 GB) | `Rscript run-demo.R --data=1m,ren,tcell,allen,cosmx,eae,ms,xenium-prime,dlpfc,mouse_brain,breast,prostate --stage=viewer` |
| Also make the `h5` version of the Visium demos (they default to `embedded`) | `Rscript run-demo.R --data=breast --stage=viewer --backend=h5` |
| Redo a stage that already exists | `Rscript run-demo.R --data=breast --stage=viewer --force` |

`--stage` is `source`, `builder` or `viewer`; leave it out to prepare the Viewer files and open the app. `--export-app` cannot be combined with `--stage` or `--app=builder`.

**Standalone app.** `--export-app=DIR` writes one app that holds every dataset you listed (with a dataset switcher). `DIR` must be new or empty (`--force` replaces it). The Viewer files are copied in, so the folder stands alone: start it with `Rscript -e "shiny::runApp('D:/apps/visium-app')"`, or copy it to another machine that has CerebroNexus installed. It has no `source/` or `builder/`. If neither `--data-dir` nor `CEREBRO_DATA_DIR` is set, `--export-app` does not stop: it keeps the working data in `DIR-data` next to the app and warns you.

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
