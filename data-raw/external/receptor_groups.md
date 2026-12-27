# Exact receptor groups in Builder and Viewer

The default path for existing scRepertoire projects is unchanged. Builder, Seurat and SCE exports, and the H5AD conversion path recognise retained per-cell TRA/TRB, TRG/TRD, IGH/IGK or IGH/IGL columns. Automatic mode requires uppercase amino-acid-like strings (5–150 characters), preserves reported underscores and stops, and skips ambiguous families, conflicting scope columns, incomplete scope and nucleotide-like strings. A single recognised donor or patient column takes priority over sample scope. Without a recognised scope the result is pooled exact sequence sharing. Verify this choice before interpreting groups. A TRB call takes priority in an alpha/beta dataset. Other families default to the first available chain. Only pairs with complete observations are offered automatically.

Use Off in Builder or set `object@misc$cerebro_receptor_mapping <- FALSE` before Seurat export to disable automatic grouping. Existing CRBs retain their definitions until re-exported. Explicit plans take precedence. Exact groups alone do not enable HLA or V/J motif analysis. Keep the unmodified source for reanalysis.

## Map per-cell columns in Builder

Open Viewer content and expand **Receptor groups (optional)**. Choose the receptor pair, the field semantics, the matching chain columns, donor scope and the initial view. Apply the mapping before building. Keep the mapped metadata in the export. For author IDs use the first field only. To clear a choice select Off and apply.

The available definitions are the mapped single chains and, when both are supplied, their exact pair. Each cell has one value per mapped chain. Non-missing field counts in Builder are preliminary. Canonical filters can reduce the denominator. A build with an empty requested definition fails. For unfiltered contigs, ambiguous chains, gene plus sequence rules or comparisons before export, use the R workflow below. Scope must be chosen explicitly. Use pooled scope only for a single donor or an intentional sequence-sharing analysis.

## Switch without changing the cohort

Select cells in Linked views, then choose another **Receptor definition**. The cohort remains a set of cell identifiers. Cells without an eligible call stay selected in expression and spatial views. The receptor pane counts only eligible selected cells. Open Immune repertoire for the corresponding denominator, comparisons and member export. Share a view as JSON to restore the cohort together with its definition. A missing definition in the target artifact causes a mismatch diagnostic.

## Build from a Seurat input

Run in the checkout after loading the package. This example assumes a single donor and one row per cell, with TRA and TRB columns in the Seurat metadata.

```r
pkgload::load_all()
cells <- object[[]]
cells$cell_id <- rownames(cells)
calls <- receptorRecords(cells[, c("cell_id", "TRA", "TRB")],
                         mapping = c(TRA = "TRA", TRB = "TRB"))
beta <- list(keys = "cell_id", chains = "TRB",
             fields = "reported_aa", scope = character())
paired <- modifyList(beta, list(chains = c("TRA", "TRB")))
previewReceptorGroups(calls, cells, list(beta = beta, paired = paired))
result <- do.call(resolveReceptorGroups, c(list(records = calls, cells = cells), beta))
table(result$record_status)
table(result$assignments$status)
input <- attachReceptorGroups(object, result, cells$cell_id,
                              "TCR", "TRB reported amino acid")
saveRDS(input, "receptor-input.rds")
```

Open the RDS in Builder. Check the mapped keys, eligible cells, excluded rows and scope in the content preview. Include receptor_group and receptor_status metadata. Refresh the source and build again after changing the definition. For direct CRB workflows, pass the Cerebro object instead of Seurat to attachReceptorGroups, then save it and rebuild the Viewer Pack. The Cerebro object is modified in place.

## Choose a defensible definition

- For multiple donors, keep sample in the matching key when needed and pass scope = "donor" using a complete cell metadata column. An empty scope explicitly pools cells. Use sample plus barcode to prevent collisions. A missing or ambiguous cell key fails the join.
- Use receptorRecords(frame, "tenx") with barcode, chain, cdr3 and cdr3_nt. Choose tenx_aa or tenx_nt explicitly. AIRR junction_aa and cdr3_aa have different boundaries. Keep them separate. The corresponding nucleotide fields are junction and cdr3. Standard sequence fields accept uppercase canonical residues or ACGT only. Reported strings deliberately preserve punctuation. Inspect vendor-specific failure messages and mark them missing before grouping.
- For AIRR use receptorRecords(frame, "airr") or receptorRecords(path, "airr", obsm = "airr") for an H5AD awkward array. Plain H5AD metadata and Seurat metadata use the wide layout. The wide map names each locus and its source column. For a scRepertoire list use receptorRecords(samples, "scRepertoire") and retain source_sample in the key when needed.
- Use chains = NULL and a single identifier field for precomputed groups. Keep the author scope. Gene usage and exact sequence matches do not infer ancestry. This workflow does not estimate BCR lineages.
- Each required locus must have one distinct eligible value. Duplicate identical records count once. Missing or ambiguous calls are unassigned. Productive-only analysis excludes unknown calls. Without that filter the status is not inferred. Paired groups require every specified locus. Composite IDs encode lengths to protect punctuation and delimiter characters.

## Interpret and migrate

A project created with attachReceptorGroups has a single fixed definition. A Builder mapping with two chains stores switchable alternatives. Existing single-definition builds still open. Rebuild from source to add alternatives. When an explicit definition is attached it supplies the groups for the shared Immune repertoire page. The legacy Slide-tags preview flag still works in Linked views. Rebuild that demo to register its receptor definitions.

The page offers Clonal projection when coordinates are available, Abundance, Diversity, Homeostasis and Assignments. Clone Sharing needs grouping units. Explicit mappings pool eligible cells for summaries and retain any scope in the group keys. A compartment label does not create independent samples. Native repertoire tables can also support sample comparisons and BCR analyses. The Builder can restrict the analyses shown.

Changing **Receptor definition** in either page preserves the Linked views cohort. **Show Linked views selection only** limits points in Clonal projection while retaining expansion sizes from the full population. A local brush in Clonal projection is independent. Use **Assignments** for the selected counts and group comparisons.

Open Linked views, select cells and switch to Immune repertoire. Sizes refer to all eligible cells. Selected counts refer to the current selection. Shannon entropy uses natural logarithms. Jaccard compares distinct groups in the selection and its disjoint complement. Empty comparisons are undefined. Download cell assignments to recover membership, selected status, definition and denominators. A saved definition is restored only if the target offers an exact match. Legacy files without a definition cannot establish equivalence.

## Validation

With a running Slide-tags Viewer on PORT and the checked reference files under ROOT/immune-checks/reference, run the browser check from the checkout root. The check saves and restores a paired definition and compares exported cell IDs against both independent lists.

```text
python data-raw/external/check_receptor_switch.py ROOT/immune-checks/switch PORT
```

For a same-Pack comparison the timing probe records startup first. Before brushing it adjusts the viewport to obtain a 520 × 530 CSS pixel canvas and aligns fractional origins. This keeps the pointer path relative to the data identical across different toolbar layouts. The comparison checks the full selected ID set after changing definitions in each browser session and across builds.

From the checkout root, provide an existing data directory as ROOT. Use run-demo.R --data=slide-tags-melanoma --stage=builder --data-dir=ROOT first.

```text
Rscript --vanilla run-demo.R --check-immune --data-dir=ROOT
Rscript --vanilla data-raw/external/check_receptor_inputs.R ROOT
Rscript --vanilla data-raw/external/check_receptor_export.R ROOT
python data-raw/external/check_receptor_perf.py ROOT BASELINE_CHECKOUT ren
python data-raw/external/check_receptor_perf.py ROOT BASELINE_CHECKOUT 1m
```

The export check uses the Builder export function on two Seurat inputs with the original normalized matrix, then verifies CRB, full Pack and Linked views membership. The direct Slide-tags demo additionally supplies spatial coordinates.

Performance checks use Windows, Chrome, Playwright, psutil and the same existing data files on both sides. Each pair starts independent R processes and browser contexts. Start includes package load, Shiny launch, default example, dataset switch and arrival of the target canvas description. Switch is a subset of start. Selection measures mouse release to the changed accessible selection count. Peak working set is R only. The first run uses existing OS caches and later runs restart R. A prebuilt Pack has the same size by construction. These checks do not measure disk-cold startup, Pack build time or total browser memory.

For a separate in-process cache probe, append --cache after ren. This records page reload to target canvas and logs cache hits. Use separate checkout roots on the same host. For the new Ren build, run Rscript --vanilla data-raw/external/check_receptor_million.R ROOT after preparing the reference and the existing Ren demo. It copies the external H5 and immune sidecars and verifies them. Allow at least 12 GB of additional disk space. Use mapped instead of ren for the new Pack comparison. The script times the first projection separately from the populated rank panel, checks the exact selected cell set in portable JSON after both switches, and includes switch and download work in the candidate peak. The old and new artifacts have different definitions and panel geometry. These timings describe end-to-end workflows, not isolated code overhead. The baseline for this evaluation is v8.6.0 (4259d17c1). The working branch has no assigned release version.

### Validation inputs and source terms

In addition to the seven pinned files, existing local demo sources below are checked when present. The Ren check needs data.table. Outputs in `immune-checks/reference` are local validation artifacts. Regenerate after changing sources. Absence of a local input skips that check.

| Source and terms | Reference unit and limitations |
|---|---|
| [Zheng](attributions/tcell.md), CC BY 4.0 | Cell_Name, patient, author clone and second chains. Preserve NA, dash and annotation failures separately. |
| [Ren GSE158055](https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE158055), redistribution not verified | Separate TCR and BCR tables of cell, sample, patient, paired AA fields and author clone. Shared strings across patients are descriptive only. |
| [Slide-tags](attributions/slide_tags.md), see each upstream record, no blanket redistribution assumed | beta.txt and paired.txt list exact reportable Table 9 targets. Missing calls are ineligible. No gene calls inferred. |
| Local PBMC and HLA demo inputs, redistribution not verified | Barcode and original CT fields for legacy equality checks. Unique strings across all samples are diagnostics only. |
| [Scirpy fixtures](https://github.com/scverse/scirpy/tree/c4d3d9a3f92a1a746487f3ac386b9828abf452ed/src/scirpy/tests/data), upstream dataset rights unverified | Counts by 10x barcode, AIRR cell_id or BD Cell_Index within each file. No assumption of paired chains, productivity or unique cells across files. |

Keep data local. The software license does not establish a license for third-party datasets. Do not redistribute unverified inputs. The presence of an AA string alone establishes neither cell lineage nor productivity.

### Limits

The upload wizard does not infer a study-specific mapping. Explicitly map the source fields in Builder or in R. The exact-group mode provides the membership table, selected versus remaining comparison and downloads. It does not reconstruct missing receptors, expose every legacy repertoire analysis or switch to definitions absent from the Pack. A label supplied by the user must describe the field and the biological scope accurately. Do not mix independently named clone IDs from unrelated samples. Separate IGK and IGL definitions when analysing heavy/light combinations. Check the original source for vendor-specific missing values and ambiguous calls before mapping. The BD validation uses a documented explicit heavy-chain mapping in check_receptor_inputs.R and is not a general BD importer.

### Same-Pack regression on Windows

Freeze a copy of the pre-change source outside the candidate tree. Both trees must support the same mapped Pack. From the candidate checkout run:

    python data-raw/external/check_receptor_perf.py ROOT BEFORE mapped --same-pack --cache

ROOT is the absolute large-examples directory. BEFORE is the frozen source directory. Use the same R library and Chrome installation throughout. Four paired rounds alternate AB and BA. Each process starts with the default demo, selects the identical Ren file and opens Linked views. Start includes launching R, loading source, the default demo and switching. Switch starts at Enter. Both stop at the visible canvas with the expected point count. Ranking, first JSON download, two definition changes and a reload in the same process have separate timers. Peak R working set precedes reload. No OS file cache is flushed. The script compares the exact second selection across processes and both definition changes. Keep the outputs local because the JSON files contain cell IDs.

Use --assignments instead of --cache to include a visit to Immune repertoire after the two switches. The timer includes navigating to Assignments on unified builds. Older builds open the table directly. The timer stops once the first table cell and the expected eligible count for the Ren fixture are visible. The second peak includes this visit. A compatible baseline for this comparison is 36e7f8787.

Use --brush-only instead of --cache for six consecutive pairs of large and small selections per process. Report the first pair separately. The probe checks counts after each gesture. It does not collect identifiers in this mode. The full same-Pack run checks exported membership.

Use --profile instead of --cache to sample the BEFORE tree separately. Pass the current checkout as BEFORE for a candidate profile. Exclude instrumented runs from timing results. The compact path uses the canonical first frame only when the Pack and primary agree. Small indexed exports verify the entire name buffer against the thin CRB cell-order hash before reading the requested strings. Unavailable or inconsistent resources use the normal metadata path. Imports and expression validation retain their original checks.

### Interactive launch and Linked views

Install the frozen baseline and candidate into separate R libraries. From the candidate source root run the following with absolute paths and the comparison Python environment:

    python data-raw/external/check_viewer_interactive.py ROOT CANDIDATE_LIB BASELINE_LIB 4

Each library directory contains its own CerebroNexus installation. The direct route launches Ren, the home route launches the bundled example with Ren in the selector. Both request Projection. Browser startup is excluded. On the first visible hit-testable panel, an in-page pointer gesture must produce a positive selection count. The first interactive timer runs from R launch to this change. On the home route the target timer measures Enter to the visible Ren canvas and matching point count. For Linked views the timer starts at the tab click. The probe waits for the full rank count and the workspace ready state, then brushes the first panel. The endpoint is the selected count update. The subsequent portable download verifies exact membership across routes and builds. Browser event timing and external automation latency are reported separately. DOM gestures are scripted and do not measure physical input hardware. The test does not flush OS caches.

Only the first file and smaller secondary files are catalogued eagerly by launchCerebro. Secondary files of 16 MiB or more are validated when opened. Their first switch may take longer. The 1 GiB ceiling applies to a temporary GC hint only. The Viewer sends large progressive supplements through a single-use session resource when supported. A stale frame cannot consume the next one. Smaller messages and older clients retain socket delivery, and failed downloads request the regular full bundle.

### Optional local Viewer Pack launch regression (Windows)

Use the installed candidate library for the R command. From this directory,
set `CEREBRO_VIEWER_INDEX_DIR` to a trusted private cache outside the checkout
and keep it set for both commands. Use absolute paths.

    Rscript --vanilla check_viewer_launch.R DATA_ROOT/immune-checks/million/cerebro_COVID19_ALL.crb
    python check_viewer_interactive.py DATA_ROOT CANDIDATE_LIB BASELINE_LIB 4 --downstream

The R check prepares a local index once, compares all metadata and axes with
the source, and counts full reads. The browser check needs Playwright and
Chrome. Use the pre-index build as baseline. Every trial starts R and a fresh
browser context, leaving OS file caches intact. Report pointer selection for
startup and switching, the full rank plus selection for Linked views, and
elapsed time through export and gene responses. The latter includes automation
overhead. Gene checks compare nonzero positions, scaled values, length and
maximum. Keep indexes, raw selections, gene responses and logs private.
Delete the index returned by prepareViewerLaunch() to disable the fast path.
