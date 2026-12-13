# Get enriched pathways based on marker genes from EnrichR.

This function uses the enrichR API to look for enriched pathways in
marker gene sets of all available grouping variables.

## Usage

``` r
getEnrichedPathways(
  object,
  marker_genes_input = "cerebro_seurat",
  databases = c("GO_Biological_Process_2026", "GO_Cellular_Component_2026",
    "GO_Molecular_Function_2026", "KEGG_2026", "Reactome_Pathways_2024",
    "WikiPathways_2024_Human", "MSigDB_Hallmark_2020", "Human_Gene_Atlas",
    "Mouse_Gene_Atlas"),
  adj_p_cutoff = 0.05,
  max_terms = 100,
  URL_API = "https://maayanlab.cloud/Enrichr"
)
```

## Arguments

- object:

  Seurat object with marker genes calculated by
  [`getMarkerGenes`](https://www.mheming.com/CerebroNexus/reference/getMarkerGenes.md).

- marker_genes_input:

  Name of list of marker gene tables that will be used as input. This
  could be the "name" parameter used in
  [`getMarkerGenes`](https://www.mheming.com/CerebroNexus/reference/getMarkerGenes.md).
  Enriched pathways will be calculated for every group level of every
  grouping variable. Defaults to "cerebro_seurat".

- databases:

  Which Enrichr libraries to query. The defaults are the newest GO,
  KEGG, Reactome, WikiPathways and MSigDB Hallmark libraries plus the
  human and mouse gene atlases. WikiPathways is the human library; for
  mouse data, `'WikiPathways_2024_Mouse'` can be given instead. See
  <https://maayanlab.cloud/Enrichr/#libraries> or
  `enrichR::listEnrichrDbs()` for the available libraries.

- adj_p_cutoff:

  Cut-off for adjusted p-value of enriched pathways; defaults to 0.05,

- max_terms:

  Save only first n entries of each database; defaults to 100.

- URL_API:

  URL to send requests to (Enrichr API). Allows to overwrite default URL
  with an alternative taken from the Enrichr website in case the
  original is out-of-service; defaults to
  'https://maayanlab.cloud/Enrichr'.

## Value

Seurat object with Enrichr results for all provided grouping variables,
stored in `object@misc$enriched_pathways$<marker_genes_input>_enrichr`

## Examples

``` r
if (interactive() && requireNamespace("SeuratObject", quietly = TRUE)) {
  pbmc <- readRDS(system.file("extdata/examples/pbmc_seurat.rds",
    package = "CerebroNexus"))
  pbmc <- getEnrichedPathways(
    object = pbmc,
    marker_genes_input = 'cerebro_seurat',
    databases = c('GO_Biological_Process_2026'),
    adj_p_cutoff = 0.01,
    max_terms = 100,
    URL_API = 'https://maayanlab.cloud/Enrichr'
  )
}
```
