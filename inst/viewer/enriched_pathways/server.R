##----------------------------------------------------------------------------##
## Tab: Enriched pathways
##----------------------------------------------------------------------------##
enriched_pathways_page <- cerebroResultPageServer(
  input,
  output,
  session,
  "enriched_pathways",
  methods = getMethodsForEnrichedPathways,
  groups = getGroupsWithEnrichedPathways,
  results = getEnrichedPathways,
  messages = list(
    no_methods = "No pathway-enrichment methods available.",
    not_included = "Pathway-enrichment results are not included in this data set.",
    no_groups = "No enrichment results. Choose another method.",
    no_results = "No enrichment results for this grouping. Choose another method or grouping."
  ),
  statuses = list(
    no_markers_found = "Enrichr needs saved marker genes. Choose another method or grouping.",
    no_pathways_found = "Enrichr found no enriched pathways for this grouping variable. Choose another method or grouping variable.",
    no_gene_sets_enriched = "No gene sets meet the saved GSVA thresholds. Choose another method or grouping."
  ),
  progress = "Processing enriched pathways table...",
  ## Enrichr's old p-value columns stay available but hidden.
  columns_hide = function(results_df) {
    columns <- colnames(results_df)
    if (
      any(grepl("Term", columns)) &&
        any(grepl("Old.P.value", columns)) &&
        any(grepl("Old.Adjusted.P.value", columns))
    ) {
      grep("Old.P.value|Old.Adjusted.P.value", columns)
    } else {
      integer()
    }
  }
)

## Overview above the table: subgroup rail, figures of the shown rows and the
## "Showing" chip (cerebroResultOverview() in utility_functions.R).
output[["enriched_pathways_overview_UI"]] <- renderUI({
  result <- enriched_pathways_page$result()
  req(is.data.frame(result), nrow(result) > 0L)
  grouped <- colnames(result)[[1L]] %in% getGroups()
  show_all <- isTRUE(enriched_pathways_page$show_all())
  subgroup <- if (grouped && !show_all) enriched_pathways_page$subgroup()
  cerebroResultOverview(
    result,
    grouped,
    show_all,
    subgroup,
    cerebroPathwayStats,
    "terms",
    "enriched_pathways_table_select_group_level"
  )
})

cerebroRegisterInfo(input, "enriched_pathways_info", enriched_pathways_info)

enriched_pathways_info <- list(
  title = "Enriched pathways",
  text = HTML(paste0(
    "
    At the moment, CerebroNexus supports two different ways to perform pathway enrichment analysis (Enrichr, GSVA). However, in principle results from any method or tool can be added to the Cerebro object.<br>
    <br>
    <b>Enrichr</b><br>
    Using all marker genes identified for a respective group of cells, gene list enrichment analysis is performed using the Enrichr API, including gene ontology terms, KEGG and Wiki Pathways, BioCarta and many others. Terms are sorted based on the combined score. By default, the genes that overlap between the marker gene list and a term are not shown (for better visibility) but the column can be added using the 'Column visibility' button. For the details on the combined score is calculated, please refer to the <a target='_blank' href='https://maayanlab.cloud/Enrichr/'>Enrichr website</a> and publication.<br>
    <br>
    <b>GSVA</b><br>
    GSVA (Gene Set Variation Analysis) is a method to perform gene set enrichment analysis. Diaz-Mejia and colleagues found GSVA to perform well compared to other tools ('Evaluation of methods to assign cell type labels to cell clusters from single-cell RNA-sequencing data' F1000Research, 2019). Statistics (p-value and adj. p-value) are calculated as done by Diaz-Mejia et al. Columns with the gene lists for each term and the enrichment score are hidden by default but can be made visible through the 'Column visibility' button. More details about GSVA can be found on the <a target='_blank', href='https://bioconductor.org/packages/release/bioc/html/GSVA.html'>GSVA Bioconductor page</a>.
    <h4>Overview</h4>
    Above the table, while it is filtered to one subgroup, a row of buttons lists every subgroup with its number of terms; a click shows that subgroup. Boxes below give the number of terms shown and, where the table has the columns, how many have an adjusted p-value below 0.05, the term with the smallest adjusted p-value (otherwise the highest score) and the number of databases. All figures are read from the rows the table shows. A chip states how many terms are shown, and for which subgroup.
    <h4>Options</h4>
    <b>All subgroups (no pre-filtering)</b><br>
    When active, the subgroup section element will disappear and instead the table will be shown for all subgroups. Subgroups can still be selected through the dedicated column filter, which also allows to select multiple subgroups at once. While using the column filter is more elegant, it can become laggy with very large tables, hence to option to filter the table beforehand. Please note that this feature only works if the first column was recognized as holding assignments to one of the grouping variables, e.g. 'sample' or 'clusters', otherwise your choice here will be ignored and the whole table shown without pre-filtering.<br>",
    cerebroTableOptionsHelp(short_labels = TRUE)
  ))
)
