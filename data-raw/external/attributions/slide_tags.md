# Slide-tags human melanoma (SCP2176)

Run from this checkout with R, rhdf5, jsonlite and the standard H5 demo dependencies.

Replace `PATH` with your local data directory.

```sh
Rscript --vanilla run-demo.R --data=slide-tags-melanoma --data-dir="PATH"
```

The default command prepares missing stages and starts the app. Use --stage=source, --stage=builder or --stage=viewer to stop at a particular stage. To refresh existing outputs run those three stages in order with --force. SHA-256 values in datasets/slide_tags_melanoma.R pin all four downloads. Recheck upstream changes before updating hashes.

## Inputs

* [Broad SCP2176](https://singlecell.broadinstitute.org/single_cell/study/SCP2176/slide-tags-multiomic-snrna-seq-snatac-seq-on-human-melanoma) supplies the full cluster embedding, cell labels and spatial reference via the public cluster endpoints. The .csv endpoints return JSON.
* [MultiGATE RNA](https://github.com/cuhklinlab/MultiGATE/blob/7e846af5c5f5cf6a8f318dd432b68fc0752030d3/docs/source/data_tutorial/slide_tags/HumanMelanoma_RNA.h5ad) supplies processed expression and QC. Keep the sparse X values as supplied (log-normalized, not raw counts). Make duplicate gene symbols unique without dropping features. Require a bijection of all 2,535 barcodes and spatial agreement within 0.000501 per coordinate to allow for Broad rounding. Rotate both axes by 180 degrees for display as in the paper. Original coordinates stay in source/.
* [Russell et al., Nature, Fig. 4e and Supplementary Table 9](https://pmc.ncbi.nlm.nih.gov/articles/PMC10764288/) supply the target sequences, chain calls and compartment labels. Join exactly the 1,020 T_CD8 barcodes. Use the published assignments directly without estimating a tissue boundary. No histology image or ATAC matrix is used.

## Reproduce the selection

The demo embeds five [Linked views presets](../../../vignettes/articles/linked_selections.Rmd). In order, expect 1,020 CD8 nuclei, 60 CD8 nuclei with GZMB > 0 and TOX = 0, 54 of those in Tumour 2, 83 nuclei with the target beta sequence and 30 with the target alpha/beta pair. Intersect the third and fourth presets in Selection Builder to recover 38 nuclei. The first three definitions include cells without a beta call. The TCR pane can only place nuclei with a beta call.

Select Slide-tags melanoma in the dataset menu and open Linked views. Brush the leftmost ranks in the TCR panel and click CASRASNEQFF in the resulting table. Check for 83 selected nuclei across UMAP and spatial coordinates. Switch colour to compartment or mean expression of GZMB. Compare the selected barcodes with the beta column of builder/cd8.csv.

The receptor_group_plan parameter explicitly requests grouping by exact reported TRB amino-acid string. Missing calls stay unassigned. This dataset lacks V/J assignments. The rank plot does not imply a paired receptor or a full repertoire analysis.

The builder writes figure4e.png and figure4e.pdf with all CD8 nuclei as background. In enrichment.csv, the two-sided Fisher test compares target versus other calls in Tumour 2 relative to Tumour 1. Restrict denominators to beta calls (72/403 versus 11/358), then separately to paired calls for CAEWYNQGGKLIF with CASRASNEQFF (28/205 versus 2/153). The reported odds ratios are conditional estimates from R fisher.test. The viewer also exposes the results under extra tables.
