# Read an h5ad file as a SingleCellExperiment

Reads the AnnData on-disk format (anndata 0.8 or later) directly from
HDF5 with rhdf5, without Python or zellkonverter, and returns a
`SingleCellExperiment`. From there the object can go to
[`convertSCEToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertSCEToCerebro.md),
or to any other tool that reads SCE.

## Usage

``` r
readH5adAsSCE(
  file,
  use_raw = FALSE,
  modality = NULL,
  gene_names = NULL,
  airr = "auto",
  airr_sample = NULL,
  spatial_images = "auto",
  extra_modalities = NULL,
  verbose = FALSE,
  .root = NULL,
  .stream_x = FALSE,
  .metadata_only = FALSE
)
```

## Arguments

- file:

  Path to a `.h5ad` file, or a `.h5mu` (MuData) file together with
  `modality`. Files written by anndata before 0.7 (compound-dataset
  layout, `raw.X`) are read too.

- use_raw:

  Use `raw/X` (and `raw/var`) as the expression matrix, as scanpy
  workflows often keep the full, unfiltered gene set there. `layers` are
  then not read, because their genes differ.

- modality:

  For a MuData file (`.h5mu`), the modality to read, e.g. `"gex"`.
  Optional when the file has one modality or one obviously
  expression-like name (`rna`, `gex`).

- gene_names:

  Name of a `var` column to use as the gene names, e.g. `"feature_name"`
  (CELLxGENE) or `"gene_symbols"`. By default the `var` index is used,
  except when it is made of Ensembl IDs and such a column exists. The
  original index stays in `rowData` as `var_index`.

- airr:

  Immune receptor data to import: `"auto"` (default) uses the MuData
  modality named `airr`, or `obsm["airr"]` of a plain h5ad, if the file
  has one and imports nothing otherwise. Give a name to use another
  modality (or `obsm` entry); `FALSE` or `NULL` skips receptor data. The
  AIRR modality is never taken for the expression modality.

- airr_sample:

  Column of `obs` that names the sample of each cell, which keys the
  immune repertoire. By default `orig.ident`, `sample`, `Sample` or
  `sample_id` is used if present, else all cells are one sample
  (`"Sample_1"`).

- spatial_images:

  Which Visium tissue images to embed: `"auto"` (default; `hires` when
  present, otherwise `lowres`), a character vector of image labels
  (`"hires"`, `"lowres"`, `"fullres"`), or `FALSE` for none. Needs the
  png package.

- extra_modalities:

  For a MuData file: other modalities to read next to the expression one
  (for example `"prot"` for antibody counts), or `"all"` for every
  modality except the expression and receptor ones. Each becomes an
  alternative experiment of the result, with its own features and the
  cells of the expression modality (cells it lacks get zeros).

- verbose:

  Print what was skipped.

- .root:

  Internal: HDF5 group that holds the data set (used for the modalities
  inside a MuData file). Leave `NULL`.

- .stream_x:

  Internal: do not read an X with more than 2^31 - 1 non-zero values,
  describe it for streaming (see
  [`convertH5adToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertH5adToCerebro.md)).

- .metadata_only:

  Internal: read cells, genes, metadata and embeddings but no matrix
  values; empty matrices stand in for them and what `convertSCEToSeurat`
  needs from them is recorded in `metadata(sce)$.cerebro_deferred_h5ad`
  (used by the Builder for large files). Leave `FALSE`.

## Value

A `SingleCellExperiment` with genes in rows and cells in columns.
Duplicate gene names are made unique with a message; duplicate cell
names are an error.

## Details

The mapping is:

- `X` becomes the assay `"X"`; each entry of `layers` becomes an assay
  of the same name (so `layers["counts"]` is the assay `"counts"`).

- `obs` / `var` become `colData` / `rowData`. Categorical, string,
  boolean and nullable integer/boolean/string columns are all decoded;
  missing values stay `NA`.

- `obsm` entries with at least two numeric columns become `reducedDims`;
  a leading `X_` is dropped and `pca`, `umap` and `tsne` are upper-cased
  (`X_umap` is `"UMAP"`).

- scanpy's `uns["rank_genes_groups"]` results become
  `metadata(sce)$marker_genes`, one table per `groupby` variable; marker
  tables written by
  [`exportToH5ad`](https://www.mheming.com/CerebroNexus/reference/exportToH5ad.md)
  under `uns["cerebro"]["marker_genes"]` are read back as they were.

- immune receptor chains written by scirpy (an awkward array in
  `obsm["airr"]`, or the `airr` modality of a MuData file) become
  `metadata(sce)$immune_repertoire`: a list named by sample, one row per
  cell with `barcode`, `CTgene`, `CTnt`, `CTaa` and `CTstrict`,
  assembled into clones by scRepertoire as on the Seurat route. Only
  productive chains of TCR/BCR loci with a CDR3 (`junction_aa`) count; a
  cell that shows both TCR and BCR chains keeps the type with more
  chains (then more UMIs). Cells are matched to the expression data by
  name.

- trajectories become `metadata(sce)$trajectories`, the structure of
  `object@misc$trajectories`. For every pseudotime column in `obs`
  (`dpt_pseudotime`, `velocity_pseudotime`, `latent_time`, any
  `*_pseudotime`) one trajectory is made per source: scanpy's PAGA
  (`uns["paga"]`) as method `"paga"`, with the groups as nodes at the
  centroid of their cells in the UMAP (t-SNE) and the connectivities of
  at least 0.01 as edges; scVelo's `obsm["velocity_<basis>"]` as method
  `"scvelo"`, the velocity averaged on a grid (25 x 25 at most) and
  drawn as arrows; and, when the file has neither, just the pseudotime
  as method `"pseudotime"`. The `velocity_*` entries of `obsm` are not
  embeddings and are not added to `reducedDims`. Gene-level velocity
  (`layers` `velocity`) and the directed PAGA transitions are not used.

- scanpy's category colours (`uns["<column>_colors"]`) become
  `metadata(sce)$group_colors`, a named vector (level to colour) per
  categorical column, and are applied as the default colours of those
  groups in the Viewer. A column is used only when it has one valid
  colour for each of its levels.

- Visium tissue images in `uns["spatial"][<library_id>]["images"]`
  become `metadata(sce)$spatial_images`, one entry per library, each
  with its image as an embedded PNG and its extent in spot-coordinate
  space: spot coordinates (`obsm["spatial"]`) are full-resolution pixels
  and an image is the full-resolution picture scaled by its
  `tissue_*_scalef`. Pixel rows count downwards while the Viewer draws y
  upwards, so when the file has Visium scale factors the spot
  coordinates are read as `(pxl_col, -pxl_row)` and an image covers
  `[0, width/scale]` by `[-height/scale, 0]`. Spots and image then line
  up without any flip, the right way up, and
  `metadata(sce)$spatial_coordinate_frame` is `"pixels_y_negated"`
  ([`exportToH5ad`](https://www.mheming.com/CerebroNexus/reference/exportToH5ad.md)
  writes the pixel rows back).

Sparse `X` (CSR or CSC) and dense `X` are supported. A CSR matrix is
used as it is, because the CSR of cells x genes is the CSC of genes x
cells. Other `uns`, `obsp`, `varm` and `varp` content is not read.

## See also

[`convertH5adToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertH5adToCerebro.md),
[`convertSCEToCerebro`](https://www.mheming.com/CerebroNexus/reference/convertSCEToCerebro.md)

## Examples

``` r
# \donttest{
if (requireNamespace("rhdf5", quietly = TRUE) &&
    requireNamespace("SingleCellExperiment", quietly = TRUE)) {
  h5ad <- tempfile(fileext = ".h5ad")
  exportToH5ad(
    system.file("extdata/examples/example.crb", package = "CerebroNexus"),
    h5ad
  )
  sce <- readH5adAsSCE(h5ad)
  convertSCEToCerebro(
    sce,
    file.path(tempdir(), "output"),
    assay = "X",
    groups = "sample"
  )
}
#> [INFO] Not exported to h5ad: immune repertoire (no chains found for the cells); trajectory layouts and edges (pseudotime is in obs); enriched pathways; extra material.
#> [12:50:01] Calculating most expressed genes and mean expression for each group...
#> [12:50:01] Processing group: sample
#> [12:50:01] Most expressed genes and mean expression calculation completed.
#> [12:50:01] expression_matrix_mode = "auto": 1,000 cells, so "embedded".
#> [12:50:01] Initializing Cerebro object...
#> [12:50:01] Adding expression data (embedded)...
#> [12:50:01] Collecting available meta data...
#> [12:50:01] Extracting all meta data columns...
#> [12:50:01] Extracting dimensional reductions...
#> [12:50:01] Will export the following dimensional reductions: UMAP
#> [12:50:01] Extracting tables of most expressed genes...
#> [12:50:01] Extracting tables of mean expression...
#> [12:50:01] Extracting marker genes table...
#> [12:50:01] Will export the following trajectories: monocle2_B_cell_maturation_pseudotime
#> [12:50:01] Overview of Cerebro object:
#> class: Cerebro
#> exporter package version: 8.6.0
#> experiment name: SingleCellExperiment
#> organism: Human
#> date of analysis: 
#> date of export: 2026-12-23
#> number of cells: 1,000
#> number of genes: 100
#> grouping variables (1): sample
#> cell cycle variables (0): 
#> projections (1): UMAP
#> trees (0): 
#> most expressed genes: sample
#> marker genes:
#>   - cerebro_seurat (1): cell_type
#> enriched pathways:
#> trajectories:
#>   - pseudotime (1): monocle2_B_cell_maturation_pseudotime
#> extra material:
#> Immune repertoire:
#> HLA typing: none
#> Spatial data:
#> [12:50:01] Saving Cerebro object to: /tmp/nix-shell-4191-1141807697/RtmpPAZwhh/output/cerebro_SingleCellExperiment.crb
#> [12:50:01] Done!
#> Successfully exported: cerebro_SingleCellExperiment.crb
# }
```
