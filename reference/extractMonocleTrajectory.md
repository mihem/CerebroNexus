# Extract trajectory from Monocle and add to Seurat object.

This function takes a Monocle object, extracts a trajectory that was
calculated, and stores it in the specified Seurat object. Trajectory
info (state, pseudotime, projection and tree) will be stored in
`object@misc$trajectories$monocle2` under the specified name.

## Usage

``` r
extractMonocleTrajectory(
  monocle,
  seurat,
  trajectory_name,
  column_state = "State",
  column_pseudotime = "Pseudotime"
)
```

## Arguments

- monocle:

  Monocle object to extract trajectory from.

- seurat:

  Seurat object to transfer trajectory to.

- trajectory_name:

  Name of trajectory.

- column_state:

  Name of meta data column that holds info about the state of a cell;
  defaults to 'State'.

- column_pseudotime:

  Name of meta data column that holds info about the pseudotime of a
  cell; defaults to 'Pseudotime'.

## Value

Returns Seurat object with added trajectory. Trajectory info (state,
pseudotime, projection and tree) will be stored in
`object@misc$trajectories$monocle2`\` under the specified name.

## Examples

``` r
# \donttest{
if (requireNamespace("monocle", quietly = TRUE) &&
    requireNamespace("Seurat", quietly = TRUE) &&
    requireNamespace("SeuratObject", quietly = TRUE) &&
    requireNamespace("igraph", quietly = TRUE)) {
  seurat <- readRDS(
    system.file("extdata/examples/pbmc_seurat.rds", package = "CerebroNexus")
  )
  counts <- SeuratObject::LayerData(seurat, assay = "RNA", layer = "counts")
  cells <- colnames(counts)
  cds <- monocle::newCellDataSet(
    counts,
    phenoData = methods::new("AnnotatedDataFrame", data = seurat@meta.data),
    featureData = methods::new(
      "AnnotatedDataFrame",
      data = data.frame(
        gene_short_name = rownames(counts),
        row.names = rownames(counts)
      )
    )
  )
  ## A toy trajectory in the slots that monocle's reduceDimension and
  ## orderCells fill: the cells lie along a curve through three centres.
  pseudotime <- seq(0, 10, length.out = length(cells))
  cds@reducedDimS <- rbind(pseudotime, sin(pseudotime))
  colnames(cds@reducedDimS) <- cells
  cds@reducedDimK <- rbind(c(0, 5, 10), sin(c(0, 5, 10)))
  colnames(cds@reducedDimK) <- c("Y_1", "Y_2", "Y_3")
  cds@minSpanningTree <- igraph::graph_from_data_frame(
    data.frame(from = c("Y_1", "Y_2"), to = c("Y_2", "Y_3"), weight = 1),
    directed = FALSE
  )
  cds$Pseudotime <- pseudotime
  cds$State <- factor(ifelse(pseudotime < 5, 1, 2))

  seurat <- extractMonocleTrajectory(
    monocle = cds,
    seurat = seurat,
    trajectory_name = "trajectory_1"
  )
  head(seurat@misc$trajectories$monocle2$trajectory_1$meta)
}
#>                     DR_1      DR_2 pseudotime state
#> ATGCCAGAACGACT 0.0000000 0.0000000  0.0000000     1
#> CATGGCCTGTGCAT 0.1265823 0.1262445  0.1265823     1
#> GAACCTGATGAACC 0.2531646 0.2504689  0.2531646     1
#> TGACTGGATTCTCA 0.3797468 0.3706854  0.3797468     1
#> AGTCAGACTGCACA 0.5063291 0.4849702  0.5063291     1
#> TCTGATACACGTGT 0.6329114 0.5914947  0.6329114     1
# }
```
