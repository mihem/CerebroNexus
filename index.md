**CerebroNexus** (**Ce**ll**Re**port**Bro**wser **Nexus**) is a
[Shiny](https://shiny.posit.co/) platform for exploring and sharing
single-cell and spatial transcriptomics data. See the [full
documentation](https://www.mheming.com/CerebroNexus/).

- **Your data as it is:** Seurat, SingleCellExperiment, AnnData, MuData
  or SpatialData
- **Fast on large data sets:** millions of cells stay smooth in the
  browser
- **Linked views:** embeddings and tissue side by side; cells selected
  in one light up in the others
- **Split by:** cut any 2D projection into side-by-side panels by a
  metadata column, with shared axes and colours
- **Spatial:** tissue sections and their pictures, many sections at once
  in a grid
- **Gene expression:** marker genes, pathways and expression across
  cells and groups
- **Immune repertoire and HLA-TCR:** clonotypes, motifs and HLA
  associations
- **Trajectories:** pseudotime along a fitted path
- **Share:** one `.crb` file or a ready-to-host Shiny app

\

[TABLE]

## Contents

- [1. Installation](#id_1-installation)
- [2. Build an app for your own
  data](#id_2-build-an-app-for-your-own-data)
- [3. Run local demo datasets
  (`run-demo.R`)](#id_3-run-local-demo-datasets-run-demor)
- [License](#license)

## 1. Installation

From CRAN:

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"CerebroNexus"``)`

The development version from GitHub:

\
`remotes``::``install_github``(``"mihem/CerebroNexus"``)`

The Builder (below) also needs a few suggested packages:

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Seurat"``, ``"callr"``, ``"processx"``, ``"ps"``)``)`

### Optional packages

Some features use packages that are not installed with CerebroNexus:
SingleCellExperiment, AnnData and HDF5 input, the immune repertoire and
HLA pages, gene set enrichment and marker annotation. A feature that
needs a missing package says which one and how to install it. To install
all of them at once:

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(`\
`  ``"Seurat"``, ``"callr"``, ``"processx"``, ``"ps"``, ``"digest"``, ``"readxl"``, ``"arrow"``,`\
`  ``"ggplot2"``, ``"ggdendro"``, ``"patchwork"``, ``"igraph"``, ``"stringdist"``, ``"msigdbr"``,`\
`  ``"httr"``, ``"future.apply"``, ``"pbapply"``, ``"png"``, ``"jpeg"`\
`)``)`\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(``"BiocManager"``)`\
`BiocManager``::`[`install`](https://bioconductor.github.io/BiocManager/reference/install.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(`\
`  ``"SingleCellExperiment"``, ``"HDF5Array"``, ``"rhdf5"``, ``"anndataR"``,`\
`  ``"scRepertoire"``, ``"GSVA"``, ``"qvalue"`\
`)``)`

## 2. Build an app for your own data

**Without writing code**, open the Builder in your browser:

\
`CerebroNexus``::`[`launchCerebroBuilder`](https://www.mheming.com/CerebroNexus/reference/launchCerebroBuilder.md)`(``)`

Add your data files, choose the groups and content, and build a `.crb`
file or a standalone App. On a spatial slide with several tissues, draw
a shape around the tissue to keep (“Draw subset” in the Spatial
alignment card) and the CRB holds only its cells. See [Build a data set
without writing
code](https://www.mheming.com/CerebroNexus/articles/build_a_data_set_by_pointing.html).

**From a script:**

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`CerebroNexus`](https://www.mheming.com/CerebroNexus/)`)`\
\
`# Seurat, SingleCellExperiment, AnnData (.h5ad / .zarr), MuData (.h5mu)`\
`# or SpatialData`\
[`convertSeuratToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertSeuratToCerebro.md)`(`\
`  seurat_file ``=`` ``"my_seurat.rds"``,`\
`  result_dir ``=`` ``"output"``,`\
`  groups ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"sample"``, ``"cluster"``)`\
`)`\
[`convertSCEToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertSCEToCerebro.md)`(``sce``, ``"output"``, groups ``=`` ``"cluster"``)`\
[`convertH5adToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertH5adToCerebro.md)`(``"my_data.h5ad"``, ``"output"``, groups ``=`` ``"cell_type"``)`\
[`convertSpatialDataToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertSpatialDataToCerebro.md)`(``"my_data.zarr"``, ``"output"``, groups ``=`` ``"cell_type"``)`\
\
[`createShinyApp`](https://www.mheming.com/CerebroNexus/reference/createShinyApp.md)`(`\
`  cerebro_data ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"My dataset"`` ``=`` ``"output/cerebro_my_seurat.crb"``)``,`\
`  result_dir ``=`` ``"my_app"`\
`)`

No Python is needed to read AnnData or SpatialData; see the vignette
[From your analysis to an interactive
Viewer](https://www.mheming.com/CerebroNexus/vignettes/import_your_analysis.Rmd).

## About

CerebroNexus began as a fork of
[cerebroApp](https://github.com/romanhaa/cerebroApp) by Roman Hillje and
has since evolved with substantial new features and active development
by [mihem](https://github.com/mihem) and [Xuesong
Wang](https://github.com/duocang). Automated tests run in a reproducible
Nix environment.

## 3. Run local demo datasets (`run-demo.R`)

From a repository checkout, `run-demo.R` downloads real large and
multi-section datasets, prepares official Builder inputs, generates
Viewer `.crb` files (`source/` → `builder/` → `viewer/`), and launches
the Viewer or Builder:

``` bash
Rscript run-demo.R --list                         # list all 12 demos & active data directory
Rscript run-demo.R --help                         # show all options
Rscript run-demo.R --data=1m --data-dir=D:/data/large-examples  # prepare 1.3M mouse brain and open Viewer
Rscript run-demo.R --data=dlpfc --stage=builder --data-dir=D:/data/large-examples  # prepare Builder input only
Rscript run-demo.R --data=dlpfc --app=builder --data-dir=D:/data/large-examples  # prepare Builder input and open Builder UI
```

The data takes up to about 160 GB and has no default location: pass
`--data-dir`, or set `CEREBRO_DATA_DIR` (or `CEREBRO_LARGE_CACHE`) in
`~/.Renviron` to share downloaded datasets across checkouts. See
`data-raw/external/README.md` in the repository for the full dataset
table and directory layout.

## License

MIT, see
[LICENSE.md](https://www.mheming.com/CerebroNexus/LICENSE.html).
