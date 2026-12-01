# Builder fixtures

## Contents

- [Rebuild commands](#rebuild-commands)
- [Trekker-style recipe](#trekker-style-recipe)
- [Visium breast cancer recipe (Spatial alignment demo)](#visium-breast-cancer-recipe-spatial-alignment-demo)
- [Xenium mouse brain recipe (Xenium demo)](#xenium-mouse-brain-recipe-xenium-demo)
- [PBMC with TCR and BCR recipe](#pbmc-with-tcr-and-bcr-recipe)
- [Complete Viewer data Seurat](#complete-viewer-data-seurat)

## Rebuild commands

The Builder gallery offers three real inputs (Visium breast cancer crop, Xenium mouse brain, PBMC with TCR & BCR); the synthetic Complete Viewer and Trekker fixtures stay in the catalog for tests:

| Fixture | Output (`inst/builder/fixtures/`) | Type | Rebuild script |
|---|---|---|---|
| Spatial Alignment | `spatial_alignment/visium_breast_cancer.rds` + H&E `.jpg` | Real 10x Visium crop | `data-raw/fixtures/builder_visium.R` |
| Xenium Mouse Brain | `xenium_mouse_brain/xenium_mouse_brain.rds` + DAPI `.png` | Real 10x Xenium | `data-raw/fixtures/builder_real.R` |
| PBMC TCR + BCR | `pbmc_tcr_bcr/pbmc_tcr_bcr.rds` | Real 10x PBMC + VDJ | `data-raw/fixtures/builder_real.R` |
| Complete Viewer | `complete_viewer/complete_viewer_data.rds` + tables & images | Synthetic Seurat (tests) | `data-raw/fixtures/builder_core.R` |
| Trekker Spatial | `trekker_spatial/trekker_4_tissues.qs2` + 4 H&E `.jpg` | Synthetic Seurat (tests) | `data-raw/fixtures/builder_spatial.R` |

From the repository root, rebuild them with:

```sh
Rscript data-raw/fixtures/builder_core.R
Rscript data-raw/fixtures/builder_spatial.R
Rscript data-raw/fixtures/builder_visium.R \
  --matrix PATH/V1_Breast_Cancer_Block_A_Section_1_filtered_feature_bc_matrix.h5 \
  --spatial PATH/V1_Breast_Cancer_Block_A_Section_1_spatial.tar.gz
Rscript data-raw/fixtures/builder_real.R
```

The first script builds `complete_viewer/`. The second builds the Trekker input from an explicit synthetic recipe, fixed seeds and mathematical image generation; it does not read existing fixture binaries, download data or require the vendor Trekker dataset. The third builds `spatial_alignment/` from two published 10x Genomics files that you download first (see below); it never downloads anything itself and takes their paths as arguments. The fourth script builds `xenium_mouse_brain/` and `pbmc_tcr_bcr/` and does download its public 10x inputs (about 270 MB; see the two recipes below). To rebuild into a scratch directory without changing the shipped files:

```sh
Rscript data-raw/fixtures/builder_spatial.R --fixture trekker --output /tmp/builder-fixtures
Rscript data-raw/fixtures/builder_visium.R --matrix ... --spatial ... --output /tmp/builder-fixtures
```

Use a writable path appropriate for your OS; for example `--output "C:/temp/builder-fixtures"` on Windows. Output always contains the corresponding `trekker_spatial/` or `spatial_alignment/` subdirectory. The original Complete Viewer script accepts an optional positional path to its own output directory.

Build dependencies are `Seurat`, `SeuratObject`, `Matrix`, `qs2`, `jpeg` and `future` for the Trekker fixture, plus `rhdf5`, `png` and `jsonlite` for the Visium fixture; the Complete Viewer script additionally uses packages such as `ggplot2` and `writexl`. These packages are included directly or transitively in the development environment. Fixture generation is offline once the dependencies (and, for Visium, the two input files) are present.

The previous Trekker generator source was not retained. The 2026-10-13 recipe replaces that opaque input while preserving its gallery contract; old/new binary equality is not claimed. Two fresh-process builds are checked byte-for-byte within one toolchain. Package versions, numerical libraries and graphics/font backends can change serialization, UMAP output or pixels across environments; the structural and identity assertions remain the portable acceptance criteria. No source timestamps or local file paths are embedded as provenance.

## Trekker-style recipe

The Trekker-style input contains 200 genes, 5,020 cells, eight synthetic cell types, four tissues of 1,250 cells each and 20 spatial outliers. Marker-enriched Poisson counts produce meaningful gene and group displays. PCA, UMAP and clustering are computed with fixed seeds and sequential execution, then the object retains a counts layer, `pca`, `umap`, `SPATIAL`, and one `SlideSeq` section named `slice1`. Its coordinate convention is explicitly `x = -SPATIAL_2`, `y = SPATIAL_1`. Four deterministic H&E-like illustrations are separately selectable images for that section; they are synthetic pictures, not measured tissue or vendor data.

`tests/testthat/test-builder-fixture-rebuild.R` checks two independent rebuilds, dimensions, canonical cell order, image shapes, SlideSeq orientation and marker-expression separation. The existing gallery/alignment tests verify that the committed inputs still load and restore the image preset. Source recipes stay in `data-raw/`; the installed Builder reads only the committed generated artifacts.

## Visium breast cancer recipe (Spatial alignment demo)

Source and licence: 10x Genomics, *Human Breast Cancer (Block A Section 1)*, Visium Spatial Gene Expression, Space Ranger 1.1.0, released under the Creative Commons Attribution 4.0 licence (CC BY 4.0, <https://creativecommons.org/licenses/by/4.0/>). Attribution: "10x Genomics, CC BY 4.0"; the gallery button and the example's catalog description carry it. The fixture is a cropped and reduced derivative of that dataset. Download the two inputs from the 10x Genomics dataset page (<https://www.10xgenomics.com/datasets>, `V1_Breast_Cancer_Block_A_Section_1`) or the scverse mirror (<https://exampledata.scverse.org/scanpy/visium/1.1.0/V1_Breast_Cancer_Block_A_Section_1/>):

- `V1_Breast_Cancer_Block_A_Section_1_filtered_feature_bc_matrix.h5` (28 MB)
- `V1_Breast_Cancer_Block_A_Section_1_spatial.tar.gz` (10 MB; `--spatial` also accepts its extracted directory)

The recipe analyses all 3,798 in-tissue spots of the section with Seurat (log-normalisation, 2,000 variable genes, 30 PCs, Louvain clusters at resolution 0.5 and a uwot UMAP on 20 PCs, fixed seed 20261104, sequential execution), then keeps the 300 most variable genes and the 405 spots whose whole spot circle lies inside a 560 × 440 pixel crop of `tissue_hires_image.png` (columns 1201–1760, rows 881–1320): the right edge of the section with the pink tumour nodule, stroma, fat and the glass beyond the tissue edge. The object keeps the real counts and the normalised data of those genes (normalised against each spot's whole library), the whole-transcriptome `nCount_Spatial`/`nFeature_Spatial`, the clusters (`seurat_clusters`; levels absent from the crop are dropped, a few have a single spot), the `umap` coordinates of the full-section embedding and a `sample` column. The `visium_breast` field of view holds the spot centres in the crop's pixel space (x = column, y = row: the published `pxl_*_in_fullres` positions times `tissue_hires_scalef`, minus the crop origin). The crop is written as a JPEG (quality 0.82). Together the two files are about 240 kB.

The catalog, not the object, applies the alignment preset: the image spans its own pixel extent (0–560 × 0–440) and image rows point down, so the preset is flip y with no rotation, offset or scale, and the example opens exactly aligned. `test-builder-seurat-omnibus.R` checks that preset and that the stain under each spot follows its expression cluster much better than under a flipped or shifted registration. The raw inputs are not committed, so the rebuild check in `test-builder-fixture-rebuild.R` runs only when `CEREBRO_VISIUM_BREAST_DIR` names a directory containing the two files; it then compares two rebuilds byte-for-byte and against the committed counts, spots and coordinates.

Until 2026-11 this example was a synthetic arrow picture; that input and its recipe were removed because no test depended on its picture.

## Xenium mouse brain recipe (Xenium demo)

Source and licence: 10x Genomics, *Fresh Frozen Mouse Brain, Coronal Subset (CTX, HP)*, Xenium In Situ, Xenium Onboard Analysis 1.0.2, 248-gene Mouse Brain panel, released under the Creative Commons Attribution 4.0 licence (CC BY 4.0). Attribution: "10x Genomics, CC BY 4.0"; the gallery button and the example's catalog description carry it. The fixture is a subset of that dataset.

`Rscript data-raw/fixtures/builder_real.R xenium` downloads, from `https://cf.10xgenomics.com/samples/xenium/1.0.2/Xenium_V1_FF_Mouse_Brain_Coronal_Subset_CTX_HP/`, the six files it needs (about 240 MB in total, kept in `data-raw/builder_fixtures_raw/`, which git ignores) instead of the 3.5 GB `_outs.zip`: `cell_feature_matrix.tar.gz` (12 MB), `cells.csv.gz` (1.7 MB), `cells.parquet` (0.8 MB), `experiment.xenium` and `morphology_focus.ome.tif` (222 MB). They are laid out as an `outs` folder and read with `Seurat::LoadXenium(molecule.coordinates = FALSE)`, which is what a Xenium user runs; the transcript file is not needed. The object is cut to the 2,000 cells of the Viewer demo "Mouse brain (Xenium)" (`demo_spatial_xenium.crb`), so the gallery and the Viewer show the same cells, and gets the standard Seurat workflow (log-normalisation, PCA, Louvain clusters at resolution 0.5, UMAP; fixed seed 42). It keeps the counts and data layers, the `pca` and `umap` reductions, the four assays `LoadXenium` makes, and the `fov` field of view with the cell centroids in microns.

The DAPI image is channel 1 of the OME-TIFF, 1,400 × 909 pixels. The OME-TIFF is JPEG2000-compressed and needs `RBioFormats` to read, so the script copies the image `data-raw/build_spatial_demos.R` made from the same file (`inst/extdata/examples/spatial/xenium/dapi.png`) and checks that its aspect ratio matches the size in the OME-XML header: 25,640 × 16,652 pixels of 0.2125 µm, that is 5448.5 × 3538.55 µm. The cell positions are in microns counted from the top left corner, like the image's pixel rows, so the catalog preset (`inst/builder/io.R`) gives the image the extent 0–5448.5 × 0–3538.55 and flips y, and the example opens aligned.

Together the files are about 1.5 MB: `xenium_mouse_brain.rds` (685 kB) and `xenium_mouse_brain_dapi.png` (778 kB).

## PBMC with TCR and BCR recipe (PBMC demo)

Source and licence: 10x Genomics, *10k Human PBMCs, 5' v2, with TCR and BCR (Cell Ranger 5.0.0)*, `sc5p_v2_hs_PBMC_10k`, released under the Creative Commons Attribution 4.0 licence (CC BY 4.0). Attribution: "10x Genomics, CC BY 4.0". It is the data set of the Viewer demo "PBMC - Full (T+B)" (`example.crb`, see `DATASETS.md`).

`Rscript data-raw/fixtures/builder_real.R pbmc` downloads `filtered_feature_bc_matrix.h5` (the three files are about 32 MB, in `data-raw/builder_fixtures_raw/`) and the two contig tables, and builds a Seurat object of the 1,000 cells of `example.crb` with its `sample` and `cell_type` annotation. It gets the standard workflow (log-normalisation, the 2,000 most variable genes, PCA, Louvain clusters at resolution 0.6, UMAP; fixed seed 42). The TCR and BCR of the same cells come from scRepertoire (`loadContigs()`, `combineTCR()`, `combineBCR(threshold = 0.85)`), and their `CTgene`, `CTnt`, `CTaa` and `CTstrict` go into the metadata, the columns `combineExpression()` writes and the Builder reads as an immune repertoire; 928 of the 1,000 cells have a receptor. The file is `pbmc_tcr_bcr.rds` (1.1 MB).

## Real fixtures: files and tags

`xenium_mouse_brain/` and `pbmc_tcr_bcr/` are in `.Rbuildignore` like the Trekker and Visium fixtures: they are in the repository but not in the package. The Builder downloads them on first use from the release tag named in the `tag` column of `R/demoData.R`; a file added after `v7.0.0` carries the tag of the release that added it, which the release workflow creates when that release is merged. `tests/testthat/test-demo-data.R` checks the size and MD5 sum of every registered file against the checked-out copy, so rebuild the files with the script, copy them into `inst/builder/fixtures/` and update the table together. The script writes the same bytes on every run (the Seurat command time stamps are fixed).

The synthetic Complete Viewer and Trekker examples are not in the gallery any more; they stay in the catalog (`gallery_visible = FALSE`), where the tests load them.

## Complete Viewer data Seurat

`complete_viewer_data.rds` follows the same inspection and build path as a
user-uploaded RDS. It contains:

- sparse RNA counts and normalized expression;
- patient, section, FOV, sample, condition, cell-type, cluster, region,
  cell-cycle, and QC metadata;
- PCA, UMAP, and t-SNE reductions;
- gene lists, Marker genes, Most expressed genes, mean expression, enrichment,
  a valid Monocle 2 trajectory, and embedded supplementary tables and plot;
- a six-sample immune repertoire with TRA, TRB, and IGH records plus canonical
  synthetic HLA typing;
- three patients represented by six measured Spatial FOVs with micron
  coordinate systems;
- a valid Trekker payload aligned to a subset of Seurat cell barcodes.

HLA and Trekker coverage here verifies detection, preservation, BuildPlan and
Viewer behavior for embedded payloads. It does not imply a dedicated HLA or
Trekker upload editor.

## Explicit attachments

The marker attachments exercise single-level CSV/TSV mapping and multi-sheet
XLSX mapping. The supplementary attachments exercise CSV plus multi-sheet XLSX
materialization. They are intentionally not embedded in the RDS, so tests must
pass through the same explicit Configure workflow used for local uploads.

The catalog maps histology files to explicit `section_id` and `fov_ids`; file
names are not the authority for that relationship:

- `section_a_1_he.png` and `section_a_1_dapi.png`
- `section_a_2_he.png` and `section_a_2_dapi.png`
- `section_b_1_he.png`, `section_b_1_if.jpg`, and `section_b_1_pas.png`

The remaining B sections and C section are coordinates-only. A photograph is
never a new FOV. The Complete Viewer example does not attach these images automatically;
they are files for exercising the same manual Add image workflow as user data.

`inst/builder/io.R` is the source of truth for the
`complete_viewer_data`, `trekker_spatial`, `spatial_alignment`, `xenium_mouse_brain` and `pbmc_tcr_bcr` records, their expected manifests,
conditional Viewer pages, and sidecar inventories.
