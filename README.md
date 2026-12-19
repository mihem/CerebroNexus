[![R-CMD-check (upstream)](https://github.com/mihem/CerebroNexus/actions/workflows/R-cmd-check.yaml/badge.svg)](https://github.com/mihem/CerebroNexus/actions/workflows/R-cmd-check.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
![Lifecycle: stable](https://lifecycle.r-lib.org/articles/figures/lifecycle-stable.svg)

<div class="pkgdown-hide">

<img src="man/figures/logo.png" alt="CerebroNexus logo" align="right" width="260">

</div>

**CerebroNexus** (**Ce**ll**Re**port**Bro**wser **Nexus**) is a [Shiny](https://shiny.posit.co/) platform for exploring and sharing single-cell and spatial transcriptomics data. See the [full documentation](https://www.mheming.com/CerebroNexus/).

- **Your data as it is:** Seurat, SingleCellExperiment, AnnData, MuData or SpatialData
- **Fast on large data sets:** millions of cells stay smooth in the browser
- **Linked views:** embeddings and tissue side by side; cells selected in one light up in the others
- **Split by:** cut any 2D projection into side-by-side panels by a metadata column, with shared axes and colours
- **Spatial:** tissue sections and their pictures, many sections at once in a grid
- **Gene expression:** marker genes, pathways and expression across cells and groups
- **Immune repertoire and HLA-TCR:** clonotypes, motifs and HLA associations
- **Trajectories:** pseudotime along a fitted path
- **Share:** one `.crb` file or a ready-to-host Shiny app


<br clear="right">

<table>
  <tr>
    <td width="50%" align="center" valign="middle"><a href="https://osmzhlab.uni-muenster.de/shiny/demo/"><img src="man/figures/featured.png" alt="The CerebroNexus Viewer, spatial data view" width="100%"></a></td>
    <td width="50%" align="center" valign="middle"><a href="https://osmzhlab.uni-muenster.de/shiny/builder/"><img src="man/figures/builder.png" alt="The CerebroNexus Builder" width="100%"></a></td>
  </tr>
  <tr>
    <td align="center" valign="top">
      <a href="https://osmzhlab.uni-muenster.de/shiny/demo/"><b>Try the Viewer →</b></a><br>
      <sub>Explore embeddings, markers and spatial maps.<br>Live demo with public data sets.</sub>
    </td>
    <td align="center" valign="top">
      <a href="https://osmzhlab.uni-muenster.de/shiny/builder/"><b>Try the Builder →</b></a><br>
      <sub>Turn a Seurat, SCE or AnnData object into a CRB file.<br>Live demo with example data.</sub>
    </td>
  </tr>
</table>


## Contents

- [1. Installation](#1-installation)
- [2. Build an app for your own data](#2-build-an-app-for-your-own-data)
- [3. Run local demo datasets (`run-demo.R`)](#3-run-local-demo-datasets-run-demor)
- [License](#license)

## 1. Installation

From CRAN:

```r
install.packages("CerebroNexus")
```

The development version from GitHub:

```r
remotes::install_github("mihem/CerebroNexus")
```

The Builder (below) also needs a few suggested packages:

```r
install.packages(c("Seurat", "callr", "processx", "ps"))
```

### Optional packages

Some features use packages that are not installed with CerebroNexus: SingleCellExperiment, AnnData and HDF5 input, the immune repertoire and HLA pages, gene set enrichment and marker annotation. A feature that needs a missing package says which one and how to install it. To install all of them at once:

```r
install.packages(c(
  "Seurat", "callr", "processx", "ps", "digest", "readxl", "arrow",
  "ggplot2", "ggdendro", "patchwork", "igraph", "stringdist", "msigdbr",
  "httr", "future.apply", "pbapply", "png", "jpeg"
))
install.packages("BiocManager")
BiocManager::install(c(
  "SingleCellExperiment", "HDF5Array", "rhdf5", "anndataR",
  "scRepertoire", "GSVA", "qvalue"
))
```

## 2. Build an app for your own data

**Without writing code**, open the Builder in your browser:

```r
CerebroNexus::launchCerebroBuilder()
```

Add your data files, choose the groups and content, and build a `.crb` file or a
standalone App. On a spatial slide with several tissues, draw a shape around the
tissue to keep ("Keep a region" in the Spatial alignment card) and the CRB holds
only its cells. See [Build a data set without writing code](https://www.mheming.com/CerebroNexus/articles/build_a_data_set_by_pointing.html).

**From a script:**

```r
library(CerebroNexus)

# Seurat, SingleCellExperiment, AnnData (.h5ad / .zarr), MuData (.h5mu)
# or SpatialData
convertSeuratToCerebro(
  seurat_file = "my_seurat.rds",
  result_dir = "output",
  groups = c("sample", "cluster")
)
convertSCEToCerebro(sce, "output", groups = "cluster")
convertH5adToCerebro("my_data.h5ad", "output", groups = "cell_type")
convertSpatialDataToCerebro("my_data.zarr", "output", groups = "cell_type")

createShinyApp(
  cerebro_data = c("My dataset" = "output/cerebro_my_seurat.crb"),
  result_dir = "my_app"
)
```

No Python is needed to read AnnData or SpatialData; see the vignette
[From your analysis to an interactive Viewer](vignettes/import_your_analysis.Rmd).

## About

CerebroNexus began as a fork of [cerebroApp](https://github.com/romanhaa/cerebroApp) by Roman Hillje and has since evolved with substantial new features and active development by [mihem](https://github.com/mihem) and [Xuesong Wang](https://github.com/duocang).
Automated tests run in a reproducible Nix environment.

## 3. Run local demo datasets (`run-demo.R`)

From a repository checkout, `run-demo.R` downloads real large and multi-section datasets, prepares official Builder inputs, generates Viewer `.crb` files (`source/` → `builder/` → `viewer/`), and launches the Viewer or Builder:

```bash
Rscript run-demo.R --list                         # list all 12 demos & active data directory
Rscript run-demo.R --help                         # show all options
Rscript run-demo.R --data=1m --data-dir=D:/data/large-examples  # prepare 1.3M mouse brain and open Viewer
Rscript run-demo.R --data=dlpfc --stage=builder --data-dir=D:/data/large-examples  # prepare Builder input only
Rscript run-demo.R --data=dlpfc --app=builder --data-dir=D:/data/large-examples  # prepare Builder input and open Builder UI
```

The data takes up to about 160 GB and has no default location: pass `--data-dir`, or set `CEREBRO_DATA_DIR` (or `CEREBRO_LARGE_CACHE`) in `~/.Renviron` to share downloaded datasets across checkouts. See `data-raw/external/README.md` in the repository for the full dataset table and directory layout.

## License

MIT, see [LICENSE.md](https://www.mheming.com/CerebroNexus/LICENSE.html). 
