# Convert a SpatialData store to a Cerebro object

Reads the store with
[`readSpatialDataAsSCE`](https://www.mheming.com/CerebroNexus/reference/readSpatialDataAsSCE.md)
and exports it with
[`convertSCEToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertSCEToCerebro.md):
one spatial section per region (with its tissue picture, where the store
has one), expression, cell data and any embeddings, markers and colours
the table carries.

## Usage

``` r
convertSpatialDataToCerebro(
  path,
  result_dir,
  table = NULL,
  spatial_images = "auto",
  assay = "X",
  ...
)
```

## Arguments

- path:

  A SpatialData `.zarr` directory.

- result_dir:

  Directory the `.crb` is written to.

- table, spatial_images:

  See
  [`readSpatialDataAsSCE`](https://www.mheming.com/CerebroNexus/reference/readSpatialDataAsSCE.md).

- assay:

  Which matrix to export; default `"X"`.

- ...:

  Further arguments of
  [`convertSCEToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertSCEToCerebro.md)
  (for example `groups`, `organism`, `expression_matrix_mode`).

## Value

The path of the `.crb`, invisibly.

## See also

[`readSpatialDataAsSCE`](https://www.mheming.com/CerebroNexus/reference/readSpatialDataAsSCE.md)

## Examples

``` r
# \donttest{
if (requireNamespace("SingleCellExperiment", quietly = TRUE) &&
    requireNamespace("arrow", quietly = TRUE)) {
  dir <- tempfile("cerebro-")
  dir.create(dir)
  convertSpatialDataToCerebro(
    system.file("extdata/examples/small_spatialdata.zip", package = "CerebroNexus"),
    result_dir = dir,
    groups = "cell_type",
    verbose = FALSE
  )
  list.files(dir)
  unlink(dir, recursive = TRUE)
}
#> [11:59:35] Start collecting data...
#> [11:59:35] Adding expression data (embedded)...
#> [11:59:35] Overview of Cerebro object:
#> class: Cerebro
#> exporter package version: 8.5.27
#> experiment name: small_spatialdata
#> organism: Human
#> date of analysis: 
#> date of export: 2026-12-23
#> number of cells: 50
#> number of genes: 30
#> grouping variables (1): cell_type
#> cell cycle variables (0): 
#> projections (2): UMAP, spatial
#> trees (0): 
#> most expressed genes: cell_type
#> marker genes:
#> enriched pathways:
#> trajectories:
#> extra material:
#> Immune repertoire:
#> HLA typing: none
#> Spatial data:spatial
#> [11:59:35] Saving Cerebro object to: /tmp/nix-shell-4176-2404840715/RtmpnBra40/cerebro-108e197c0404/cerebro_small_spatialdata.crb
#> [11:59:35] Done!
#> Successfully exported: cerebro_small_spatialdata.crb
# }
```
