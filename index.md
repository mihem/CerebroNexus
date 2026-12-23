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

[TABLE]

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
file or a standalone App. See [Build a data set without writing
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

CerebroNexus is developed by [Michael Heming](https://github.com/mihem)
and [Xuesong Wang](https://github.com/duocang). It started as a fork of
[cerebroApp](https://github.com/romanhaa/cerebroApp) by Roman Hillje
([Hillje et al. 2020](https://doi.org/10.1093/bioinformatics/btz877)),
but has since been almost completely rewritten and greatly extended.
Automated tests run in a reproducible Nix environment.

## License

MIT, see
[LICENSE.md](https://www.mheming.com/CerebroNexus/LICENSE.html).
