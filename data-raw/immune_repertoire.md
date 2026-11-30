# Immune repertoire demos — design and rebuild notes

Provenance of record (citation, licence, sampling, output size) lives in [`DATASETS.md`](DATASETS.md).
This file is the working guide: what to download, what each step does to the data, and the code that does it.
Every command is meant to be copy-pasted and run from the package root.

## Contents

1. [What ships](#1-what-ships)
2. [What is real](#2-what-is-real)
3. [Rebuild, end to end](#3-rebuild-end-to-end)
   - [3.1 Download the raw files](#31-download-the-raw-files)
   - [3.2 Run the build](#32-run-the-build)
   - [3.3 Step 1 — the full-size `example.crb`](#33-step-1--the-full-size-examplecrb)
   - [3.4 Step 2 — subsetting `example.crb`](#34-step-2--subsetting-examplecrb)
   - [3.5 Step 3 — the receptors of the kept cells](#35-step-3--the-receptors-of-the-kept-cells)
   - [3.6 Step 4 — the per-sample list](#36-step-4--the-per-sample-list)
   - [3.7 Step 5 — verification](#37-step-5--verification)
4. [Why these stay three separate files](#4-why-these-stay-three-separate-files)
5. [Try it](#5-try-it)

---

# 1. What ships

| File | Dropdown label | Cells | Repertoire | shipped? |
|---|---|---|---|---|
| `demo_full_tcr_bcr.crb` | PBMC - Full (T+B) | all (T + B + Mono), 1,000 shipped (1,447 built) | TCR **and** BCR | **yes** |
| `demo_healthy_t.crb` | PBMC - Healthy (T/NK) | T + Mono | TCR only | optional |
| `demo_bcell_rich.crb` | PBMC - B-cell rich | B + 25 % of T | BCR only | optional |

The shipped file also carries the monocle2 pseudotime trajectory (see [`trajectory.md`](trajectory.md)), so one dataset surfaces the Immune Repertoire **and** Trajectory tabs.
The two narrower subsets are built by the same script but not shipped by default; they exist for a multi-sample switcher demo.

# 2. What is real

Everything in these demos is measured, and measured on the same cells:

| | |
|---|---|
| **cells, expression, UMAP, analyses** | 10x Genomics `sc5p_v2_hs_PBMC_10k` (5′ gene expression), processed by `build_pbmc10k_example.R` into `example.crb` |
| **clonotypes** | the TCR / BCR libraries of the **same** experiment, joined to the cells by barcode; `CTgene` / `CTnt` / `CTaa` / `CTstrict` as scRepertoire derives them |

A cell keeps its own receptor. `build_ir_demos.R` restricts the cells to a subset and carries their receptors along; it draws nothing and assigns nothing, and it stops if a receptor row differs from the one `example.crb` stores for that cell.

Two things to know when reading the plots:

- The donor is a single healthy person, so clones are almost all singletons (0.1 % of the shipped CDR3 strings repeat). The clonal-expansion plots show little expansion, because there is little.
- `sample_1`–`sample_3` are a seeded random partition of the cells, so cross-sample features have data; they are not distinct donors.

Earlier versions drew the clonotypes at random from a different donor (`vdj_v1_hs_pbmc3`). That pairing was synthetic and is gone.

For a dataset that also has antigen specificity, see `demo_hla_tcr_dextramer.crb` ([`hla.md`](hla.md)).

---

# 3. Rebuild, end to end

## 3.1 Download the raw files

The raw 10x files are not committed, only the built `.crb`. This block is complete (about 32 MB in total):

```bash
cd "$(git rev-parse --show-toplevel)"
mkdir -p data-raw/pbmc10k_10x
BASE=https://cf.10xgenomics.com/samples/cell-vdj/5.0.0/sc5p_v2_hs_PBMC_10k

for f in filtered_feature_bc_matrix.h5 \
         t_filtered_contig_annotations.csv \
         b_filtered_contig_annotations.csv; do
  curl -fL -o "data-raw/pbmc10k_10x/sc5p_v2_hs_PBMC_10k_$f" "$BASE/sc5p_v2_hs_PBMC_10k_$f"
done
```

Source: 10x Genomics public dataset `sc5p_v2_hs_PBMC_10k` (human PBMC, 5′ gene expression + TCR + BCR, same cells), Cell Ranger 5.0.0.

## 3.2 Run the build

```bash
Rscript data-raw/build_pbmc10k_example.R   # raw files -> full-size example.crb
Rscript data-raw/build_ir_demos.R          # example.crb -> demo_full_tcr_bcr.crb (+ 2 optional subsets)
Rscript data-raw/build_trajectory_demo.R   # adds the monocle2 trajectory (see trajectory.md)
Rscript data-raw/subsample_demos.R         # the in-place cuts that ship
Rscript data-raw/shrink_demos.R
```

Needs `CerebroNexus` installed, plus `Seurat`, `scRepertoire` (≥ 2.0), `rhdf5`, and `GSVA` + `qvalue` for the first script. The first script also queries Enrichr (a web service); set `SKIP_ENRICHR=1` to leave that table out. Paths are overridable for a dry run into a scratch directory:

```bash
RAW_DIR=/data/pbmc10k OUT_EXAMPLE=/tmp/example.crb Rscript data-raw/build_pbmc10k_example.R
SRC_CRB=/tmp/example.crb OUT_FULL=/tmp/full.crb OUT_HEALTHY=/tmp/h.crb OUT_BCELL=/tmp/b.crb \
  Rscript data-raw/build_ir_demos.R
```

## 3.3 Step 1 — the full-size `example.crb`

`build_pbmc10k_example.R` makes every choice explicit; each one is a constant in the script and is stored in `parameters$build_pbmc10k` of the output.

1. **Receptors.** `loadContigs()` + `combineTCR()` / `combineBCR(threshold = 0.85)` (scRepertoire) turn each contig file into one row per cell. `combineBCR` clusters BCR sequences by nucleotide similarity, since B-cell receptors hypermutate and exact matching would split one clone; TCRs do not mutate, so `combineTCR` matches exactly. Cells with both a TCR and a BCR are doublet-like and dropped.
2. **Cell types.** All 10,548 cells are normalised and clustered; each cluster is named after the canonical marker set (T / B / monocyte / NK) with the highest mean module score. NK cells are not kept.
3. **Cells kept** (after QC: ≥ 200 genes, < 10 % mitochondrial): T cells with a TCR in a T-cell cluster (random 500, seed 20261130); all B cells with a BCR in a B-cell cluster (847); monocytes with no contig at all (random 100). A receptor whose lineage disagrees with the cluster (a TCR in a monocyte cluster) drops the cell.
4. **Analysis of the kept cells.** Re-normalised, 1,000 variable genes, PCA, clusters (resolution 0.6), UMAP, percent mitochondrial / ribosomal, most expressed genes (per sample, cluster and cell type), marker genes, Enrichr pathways and GSVA (per cell type). The object keeps the variable genes plus the marker genes used for naming the cells.
5. **Receptors attached** with `addImmuneRepertoire()` per sample, then `exportFromSeurat()`.

The script ends with checks: every T cell has a TCR row, every B cell a BCR row, no monocyte a receptor, no barcode twice.

## 3.4 Step 2 — subsetting `example.crb`

`subset_cerebro()` rebuilds a fresh `Cerebro` restricted to a set of barcodes. Three kinds of slot need different treatment:

```r
bc   <- old$getMetaData()$cell_barcode
keep <- bc %in% keep_barcodes

# per-cell slots: filter by barcode
new$expression  <- old$expression[, keep, drop = FALSE]      # genes x cells
new$meta_data   <- old$meta_data[keep, , drop = FALSE]
new$projections <- lapply(old$projections, function(p) p[keep, , drop = FALSE])

# drop now-empty factor levels, or stale groups linger in the app's dropdowns
for (col in colnames(new$meta_data)) {
  if (is.factor(new$meta_data[[col]])) new$meta_data[[col]] <- droplevels(new$meta_data[[col]])
}

# group-level slots: filter by the groups that SURVIVE in the subset
for (f in c("marker_genes", "most_expressed_genes", "enriched_pathways")) {
  if (!is.null(new[[f]])) new[[f]] <- filter_group_slot(new[[f]], allowed)
}
```

The group-level pass matters and is easy to forget: `marker_genes`, `most_expressed_genes` and `enriched_pathways` are nested lists whose leaves are data frames keyed by a grouping column in their **first** column. Without pruning them, a T + Mono subset would still advertise B-cell marker rows for cells it no longer contains. `filter_group_slot()` recurses, drops rows whose group is gone, and prunes leaves and branches that empty out.

## 3.5 Step 3 — the receptors of the kept cells

```r
own_ir_all <- do.call(rbind, unname(old$immune_repertoire))   # one row per cell that has a receptor

own_ir <- function(meta, chain_regex = NULL) {
  rows <- own_ir_all[own_ir_all$barcode %in% meta$cell_barcode, , drop = FALSE]
  if (!is.null(chain_regex)) rows <- rows[grepl(chain_regex, rows$CTgene), , drop = FALSE]
  rows
}

full_ir    <- own_ir(full$getMetaData())                          # TCR + BCR
healthy_ir <- own_ir(healthy$getMetaData(), "TRA|TRB|TRG|TRD")    # TCR only
bcell_ir   <- own_ir(bcell$getMetaData(),   "IGH|IGK|IGL")        # BCR only
```

The narrower subsets keep only one receptor type, which is why they filter on the chain. Nothing is sampled: a cell has the receptor it was measured with.

## 3.6 Step 4 — the per-sample list

The `immune_repertoire` slot is a **named list, one data frame per sample** — not a single flat table. Giving it more than one sample is what enables the app's cross-sample and Paired Scatter analyses:

```r
split_ir_by_sample <- function(ir_df, meta) {
  if (is.null(ir_df) || nrow(ir_df) == 0) return(list())
  samp <- as.character(meta$sample[match(ir_df$barcode, meta$cell_barcode)])
  samp[is.na(samp)] <- "unknown"
  split(ir_df, factor(samp))
}
full$immune_repertoire <- split_ir_by_sample(full_ir, full$getMetaData())
```

Each data frame carries exactly the five columns the app's `immune_repertoire/data.R` expects — `barcode`, `CTgene`, `CTnt`, `CTaa`, `CTstrict`. Chain type is **inferred from `CTgene`** (`TRA|TRB|TRG|TRD` → TCR, `IGH|IGK|IGL` → BCR), not stored separately.

## 3.7 Step 5 — verification

The script re-reads each written file and fails if a receptor row differs from the one the input data set stores for that cell:

```r
stored <- own_ir_all[match(ir_df$barcode, own_ir_all$barcode), ]
stopifnot(!anyNA(stored$barcode), identical(ir_df$CTstrict, stored$CTstrict))
ct_of <- m$cell_type[match(ir_df$barcode, m$cell_barcode)]
tcr_on_t <- all(grepl("T cell", ct_of[grepl("TRA|TRB",     ir_df$CTgene)]))
bcr_on_b <- all(grepl("B cell", ct_of[grepl("IGH|IGK|IGL", ir_df$CTgene)]))
```

Output (before the in-place cuts):

```
  demo_healthy_t.crb     | ... | cells=600  | types=Monocytes/T cells         | IR=TCR     | TCR-on-T=TRUE BCR-on-B=TRUE
  demo_bcell_rich.crb    | ... | cells=972  | types=B cells/T cells           | IR=BCR     | TCR-on-T=TRUE BCR-on-B=TRUE
  demo_full_tcr_bcr.crb  | ... | cells=1447 | types=B cells/Monocytes/T cells | IR=TCR+BCR | TCR-on-T=TRUE BCR-on-B=TRUE
```

---

# 4. Why these stay three separate files

`demo_full_tcr_bcr.crb` / `demo_healthy_t.crb` / `demo_bcell_rich.crb` are deliberately not merged.
Their whole point is to *differ* — cell composition, UMAP and TCR/BCR content all change when you switch — so the multi-`.crb` switching feature has something to demonstrate.
A single merged file would remove the only demonstration of that feature.

Worth stating because "too many datasets" comes up periodically: the objection is about isolated one-feature datasets, not about this intra-family variation, which exists to exercise dataset switching itself.

(Recorded from the 2026-07-07 trajectory-demo consolidation, whose other outcome — folding the pseudotime trajectory into `demo_full_tcr_bcr.crb` and deleting the standalone `demo_trajectory.crb` — is in [`trajectory.md`](trajectory.md).)

# 5. Try it

```r
library(CerebroNexus)
createShinyApp(
  cerebro_data = c(
    "PBMC - Full (T+B)" = system.file("extdata/examples/demo_full_tcr_bcr.crb",
                                      package = "CerebroNexus")
  )
)
```

The Immune Repertoire tab appears because the `.crb` carries clonotypes; the Trajectory tab appears because the same file carries the monocle2 trajectory.
