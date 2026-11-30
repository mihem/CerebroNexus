# `data-raw/` — Data Preparation & Demo Pipelines

All reproducible data-preparation scripts for CerebroNexus live here. This directory is excluded from package builds (`.Rbuildignore`).

## Contents

- [Directory structure](#directory-structure)
- [Quick commands](#quick-commands)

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
Rscript run-demo.R --data=1m
```
