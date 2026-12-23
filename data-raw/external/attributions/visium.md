# Attribution — multi-section Visium demos for the Builder

`run-demo.R --data=dlpfc,mouse_brain,breast,prostate` prepares four public 10x Visium data sets, each with several tissue sections and the H&E photograph of every section, as input files for the Builder. **No data file is part of this repository or of the installed package**: the script downloads the sources into the user cache and writes one Builder input per data set.

| Data set | Builder input | Format |
|---|---|---|
| DLPFC | `dlpfc_anndata.h5ad` | AnnData |
| Mouse brain | `mouse_brain_spatialdata.zip` | SpatialData |
| Breast | `breast_spe.rds` | SpatialExperiment |
| Prostate | `prostate_seurat.rds` | Seurat |

## Sources

| Id | Sections | Source | Licence |
|---|---|---|---|
| `dlpfc` | 12 (151507–151510, 151669–151676; donors Br5292, Br5595, Br8100) | Maynard KR, Collado-Torres L, et al. *Transcriptome-scale spatial gene expression in the human dorsolateral prefrontal cortex.* **Nature Neuroscience** 24:425–436 (2021). <https://doi.org/10.1038/s41593-020-00787-0>. Matrices and high-resolution pictures from `https://spatial-dlpfc.s3.us-east-2.amazonaws.com/` (`h5/`, `images/`); spot positions, scale factors and the manual layer labels from [LieberInstitute/HumanPilot](https://github.com/LieberInstitute/HumanPilot) at commit `044446d6`, folder `10X/` | No separate data licence is stated; the HumanPilot repository is Artistic-2.0. The authors ask to cite the article and `spatialLIBD`. |
| `mouse_brain` | 4 (sagittal anterior and posterior, serial sections 1 and 2) | 10x Genomics, Space Ranger 1.1.0 data sets `V1_Mouse_Brain_Sagittal_{Anterior,Posterior}[_Section_2]` | CC BY 4.0 (stated on the 10x data set pages) |
| `breast` | 2 (block A, sections 1 and 2) | 10x Genomics, Space Ranger 1.1.0 data sets `V1_Breast_Cancer_Block_A_Section_{1,2}` | CC BY 4.0 |
| `prostate` | 2 (adenocarcinoma with invasive carcinoma; normal) | 10x Genomics, Space Ranger 1.3.0 FFPE data sets `Visium_FFPE_Human_Prostate_Cancer`, `Visium_FFPE_Human_Normal_Prostate` | CC BY 4.0 |

10x files come from `https://cf.10xgenomics.com/samples/spatial-exp/<release>/<sample>/`: the filtered feature-barcode matrix (`.h5`) and the `spatial` folder archive (positions, scale factors, pictures). The script checks each file's size and MD5 (those of the files downloaded on 2026-11-20).

## What the demos contain

The Builder inputs keep each section's spots, pixel positions and H&E image in the corresponding format. The Viewer uses the Visium scale factors to align each image with its spots.

The [Visium pipeline](../datasets/visium.R) computes the embeddings and clusters locally. The main Viewer group is the published cortical layer for DLPFC, Leiden cluster for mouse brain, Louvain cluster for breast and Seurat cluster for prostate. The sample group identifies donors for DLPFC, brain regions for mouse brain and sections for breast and prostate.
