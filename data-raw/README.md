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

**You must give `--data-dir`** (the full set is about 160 GB, so there is no default). Visium `dlpfc` and `mouse_brain` also need Python with `scanpy` and `spatialdata-io` on your PATH; the run stops and names any missing package.

```bash
# Try the four small Visium demos (about 2 GB)
Rscript run-demo.R --data=dlpfc,mouse_brain,breast,prostate --stage=viewer --data-dir=D:/data/large-examples

# Prepare, then open the Viewer
Rscript run-demo.R --data=breast --data-dir=D:/data/large-examples

# Export a standalone Viewer app: a folder you can copy
Rscript run-demo.R --data=breast,dlpfc --export-app=D:/apps/visium-app --data-dir=D:/data/large-examples
```

- `--stage=source|builder|viewer` stops after that step; `--app=builder` opens the Builder; `--backend=h5|embedded`; `--force` redoes a step.
- Files go to `<data-dir>/<dataset>/{source,builder,viewer}` (Visium folders are `visium-<id>`). Run the same command with the same `--data-dir` later and what exists is reused.
- Without `--data-dir`, `--export-app` still runs and keeps the working data in `DIR-data` next to the app, with a warning.
- Shortcut: `CEREBRO_DATA_DIR=D:/data/large-examples` in `~/.Renviron` replaces `--data-dir`.
