# Receptor validation inputs

Run run-demo.R --check-immune with --data-dir. In addition to the seven pinned files, existing local demo sources below are checked when present. The Ren check needs data.table. Outputs in immune-checks/reference are local validation artifacts. Regenerate after changing sources. Absence of a local input skips that check.

| Source and terms | Reference unit and limitations |
|---|---|
| [Zheng](tcell.md), CC BY 4.0 | Cell_Name, patient, author clone and second chains. Preserve NA, dash and annotation failures separately. |
| [Ren GSE158055](https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE158055), redistribution not verified | Separate TCR and BCR tables of cell, sample, patient, paired AA fields and author clone. Shared strings across patients are descriptive only. |
| [Slide-tags](slide_tags.md), see each upstream record, no blanket redistribution assumed | beta.txt and paired.txt list exact reportable Table 9 targets. Missing calls are ineligible. No gene calls inferred. |
| Local PBMC and HLA demo inputs, redistribution not verified | Barcode and original CT fields for legacy equality checks. Unique strings across all samples are diagnostics only. |
| [Scirpy fixtures](https://github.com/scverse/scirpy/tree/c4d3d9a3f92a1a746487f3ac386b9828abf452ed/src/scirpy/tests/data), upstream dataset rights unverified | Counts by 10x barcode, AIRR cell_id or BD Cell_Index within each file. No assumption of paired chains, productivity or unique cells across files. |

Keep data local. The software license does not establish a license for third-party datasets. Do not redistribute unverified inputs. The presence of an AA string alone establishes neither cell lineage nor productivity.
