# `data-raw/bundled/` — Shipped Package Examples

Scripts that rebuild the small `.crb` demos stored in `inst/extdata/examples/`. Each shipped demo is downsampled in cells and capped at a 100-gene panel (`gene_panel.R`) to keep the repository and package compact.

Provenance, citations, and licences are recorded in [`../DATASETS.md`](../DATASETS.md).

## Contents

- [Scripts](#scripts)
- [Design notes](#design-notes)

## Scripts

| Script | Output / Role | Design notes |
|---|---|---|
| `pbmc10k.R` | `example.crb` (PBMC 10k + TCR/BCR) | [`docs/immune_repertoire.md`](docs/immune_repertoire.md) |
| `immune_repertoire.R` | Multi-sample PBMC TCR/BCR subsets | [`docs/immune_repertoire.md`](docs/immune_repertoire.md) |
| `trajectory.R` | Adds Monocle2 B-cell trajectory to `example.crb` | [`docs/trajectory.md`](docs/trajectory.md) |
| `spatial.R` | Visium, Slide-seq v2, MERFISH, Xenium demos | [`docs/spatial.md`](docs/spatial.md) |
| `spatial_mini.R` | Minimal 500-cell spatial demo (`demo_spatial.crb`) | [`docs/spatial.md`](docs/spatial.md) |
| `trekker.R` | Curio/Takara Trekker demo (`demo_trekker.crb`) | [`docs/trekker.md`](docs/trekker.md) |
| `hla_tcr_dextramer.R` | 10x dextramer HLA & TCR demo (`demo_hla_tcr_dextramer.crb`) | [`docs/hla.md`](docs/hla.md) |
| `hla_tcr_bulk.R` | Bulk TCRβ cohort pipeline (not shipped) | [`docs/hla.md`](docs/hla.md) |
| `hla_tcr_synthetic.R` | Synthetic HLA/TCR fixture pipeline | [`docs/hla.md`](docs/hla.md) |
| `gene_panel.R` | 100-gene panel selection helper (`save_demo_crb()`) | — |
| `subsample.R` / `shrink.R` | Downsample cells & cap genes of shipped `.crb` files | — |

## Design notes

- [HLA & TCR motifs](docs/hla.md)
- [Immune repertoire](docs/immune_repertoire.md)
- [Spatial demos](docs/spatial.md)
- [Trajectory demo](docs/trajectory.md)
- [Trekker demo](docs/trekker.md)
