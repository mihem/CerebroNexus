# Get marker genes for specified grouping variables in Seurat object.

This function gets marker genes for one or multiple grouping variables
in the meta data of the provided Seurat object.

## Usage

``` r
getMarkerGenes(
  object,
  assay = "RNA",
  organism = NULL,
  groups = NULL,
  name = "cerebro_seurat",
  only_pos = TRUE,
  min_pct = 0.7,
  thresh_logFC = 0.25,
  thresh_p_val = 0.01,
  test = "wilcox",
  verbose = TRUE,
  ...
)
```

## Arguments

- object:

  Seurat object.

- assay:

  Assay to pull transcripts counts from; defaults to 'RNA'.

- organism:

  `'hg'` (human) or `'mm'` (mouse) to add a column `on_cell_surface`
  that marks marker genes whose protein sits on the cell surface: in the
  cell membrane or with an extracellular domain, and crossing the
  membrane or GPI-anchored (UniProtKB/Swiss-Prot); for mouse also the
  mouse orthologs (MGI) of the human genes. The lists ship with the
  package (no internet access needed); defaults to NULL, which leaves
  the column out.

- groups:

  Grouping variables (columns) in object@meta.data for which marker
  genes should be calculated.

- name:

  Name of list that should be used to store the results in
  `object@misc$marker_genes$<name>`; defaults to 'cerebro_seurat'.

- only_pos:

  Identify only over-expressed genes; defaults to TRUE.

- min_pct:

  Only keep genes that are expressed in at least n% of current group of
  cells, defaults to 0.70 (70%).

- thresh_logFC:

  Only keep genes that show an average logFC of at least n; defaults to
  0.25.

- thresh_p_val:

  Threshold for p-value, defaults to 0.01.

- test:

  Statistical test used, defaults to 'wilcox' (Wilcoxon test).

- verbose:

  Print progress bar; defaults to TRUE.

- ...:

  Further parameters can be passed to control Seurat::FindAllMarkers().

## Value

Seurat object with marker gene results for the specified grouping
variables stored in `object@misc$marker_genes`.

## Examples

``` r
# \donttest{
if (requireNamespace("Seurat", quietly = TRUE)) {
  ## Reading the Seurat object loads SeuratObject, which takes a few seconds.
  pbmc <- readRDS(system.file("extdata/examples/pbmc_seurat.rds",
    package = "CerebroNexus"))
  ## organism = 'hg' (human) or 'mm' (mouse) adds the column on_cell_surface;
  ## organism = NULL leaves it out.
  pbmc <- getMarkerGenes(
    object = pbmc,
    assay = 'RNA',
    organism = NULL,
    groups = c('sample','seurat_clusters'),
    name = 'cerebro_seurat',
    only_pos = TRUE,
    min_pct = 0.7,
    thresh_logFC = 0.25,
    thresh_p_val = 0.01,
    test = 'wilcox',
    verbose = TRUE
  )
}
#> [12:37:06] No information about genes on cell surface because organism is either not specified or not human/mouse.
#> [12:37:06] Get marker genes for 2 groups in `sample`...
#> Calculating cluster pbmc_1
#> For a (much!) faster implementation of the Wilcoxon Rank Sum Test,
#> (default method for FindMarkers) please install the presto package
#> --------------------------------------------
#> install.packages('devtools')
#> devtools::install_github('immunogenomics/presto')
#> --------------------------------------------
#> After installation of presto, Seurat will automatically use the more 
#> efficient implementation (no further action necessary).
#> This message will be shown once per session
#> Calculating cluster pbmc_2
#> [12:37:06] Get marker genes for 2 groups in `seurat_clusters`...
#> Calculating cluster 0
#> Calculating cluster 1
# }
```
