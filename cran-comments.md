## Resubmission

This is a resubmission of CerebroNexus 8.0.0. Thank you for the review. The
points raised, and what changed:

* **Acronyms in the description.** HLA and TCR are now spelled out: "T cell
  receptors (TCR)" and "human leukocyte antigen (HLA)".
* **`\dontrun{}`.** The example of `extractMonocleTrajectory()` (the only
  `\dontrun{}`) now runs. It builds a small monocle CellDataSet from the
  bundled PBMC data and is wrapped in `\donttest{}` (about 5 s, mostly loading
  monocle and Seurat) and in `if (requireNamespace(...))` for monocle, Seurat
  and igraph. It fills the trajectory slots itself because monocle's own
  `orderCells()` no longer runs with the current igraph.
* **Examples that need packages in Suggests.** All of them are now wrapped in
  `if (requireNamespace("pkgname", quietly = TRUE)) {}`, visible in the help
  page. Before, 16 of them used roxygen's `@examplesIf`, which hides the check
  in `\dontshow{}`.
* **Commented-out example code.** Removed from `addImmuneRepertoire.Rd`. The
  other input forms are described under the `tcr` and `from_metadata`
  arguments. Two other example comments that read like code
  (`createShinyApp.Rd`, `exportToH5ad.Rd`) are now plain sentences.
* **Writing to the home filespace.** No function has a default output path.
  The vignettes now write to `tempdir()`; before, their (not evaluated) code
  wrote to the working directory. Examples and tests write only to
  `tempdir()`. Three things use the user cache directory
  `tools::R_user_dir("CerebroNexus", "cache")`, as the CRAN policy allows,
  each small and kept up to date:
  * `downloadDemoData()`, only when called, and the Builder, when an example
    that is not shipped is opened, store the demo files they download there
    (at most about 6 MB, one fixed version, each file checked by MD5).
  * The Viewer keeps its encoded immune repertoire tables there and deletes
    out-of-date entries when it writes a new one.
  * The Builder records the output folders of its builds in a small text
    file, to clean up after a crash, and drops each folder from it once that
    folder is clean.

  The tests point this directory to `tempdir()`.
* **Changing `.GlobalEnv`.** Nothing in the package assigns objects in the
  user's `.GlobalEnv` any more, and no code sets a seed or writes to
  `.Random.seed`:
  * The HLA motif layout, the immune repertoire help examples and the cell
    subsamples of the Builder previews and of Moran's I used to set a seed
    and put `.Random.seed` back. They no longer use R's random number
    generator: the layout is deterministic (Kamada-Kawai from a circle), the
    subsamples take evenly spaced cells, and the help examples draw from
    their own small generator. The Viewer and the Builder still draw random
    numbers in a few places (for example a random subset of cells to plot),
    with R's generator as usual, so these follow the user's own seed.
  * The demo app and the standalone apps from `createShinyApp()` assigned
    their settings (and the standalone apps their whole Viewer code) in
    `.GlobalEnv` when started with `shiny::runApp()`. They now keep them in
    the app's own environment.
  * The Builder (`launchCerebroBuilder()`, a Shiny app) does its work in
    background R processes that it starts and stops itself (callr). The
    Builder code that runs in those processes keeps its functions and state
    in their own global environment. That is not the user's workspace: the
    user's R session is not touched. We understand this to fall under the
    exception for 'shiny' packages in the CRAN cookbook ("Writing to the
    .GlobalEnv"), and are happy to change it if you see it differently.

## Submission

This is a new submission of CerebroNexus 8.0.0 (see "Resubmission" above).

CerebroNexus is an interactive 'Shiny' application for exploring and sharing
single-cell and spatial transcriptomics data, with coordinated views of gene
expression, immune repertoires, trajectories, spatial images and sequence
motifs of T cell receptors (TCR) linked to human leukocyte antigen (HLA)
alleles.

## Test environments

`R CMD check --as-cran` on the built tarball, with `_R_CHECK_LIMIT_CORES_=true`.

This resubmission, on the tarball submitted here:

* win-builder, R-devel (2026-12-10 r91053 ucrt), Windows Server 2022: 0 errors
  | 0 warnings | 1 note (below)
* Linux (local), R 4.6.1, also with `_R_CHECK_DEPENDS_ONLY_=true` (suggested
  packages not available): 0 errors | 0 warnings | 0 notes

The first submission of 8.0.0, in addition:

* Windows 11 x64 (local), R 4.6.1 (ucrt), Rtools 4.5, including the PDF manual
* Ubuntu (WSL, local), R 4.6.1, also with `_R_CHECK_DEPENDS_ONLY_=true`
* Ubuntu (GitHub Actions), R 4.6.1
* R-hub, R-devel (2026-11-09 r90865): Linux, Windows and macOS arm64

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
* "Possibly misspelled words in DESCRIPTION" (win-builder): HLA and TCR are
  immunology abbreviations, now spelled out in the description, and
  transcriptomics is a standard term. All are spelled correctly.

## Reverse dependencies

None (new package).

## Size and data

* The tarball is about 6 MB, below the 10 MB guideline. About 2.6 MB is R code
  and the Viewer and Builder apps; the rest is example data used by the
  examples, tests and the Builder (the largest are the Viewer's gene ID tables,
  1.3 MB) and small AnnData test fixtures (0.5 MB). Large demo data sets and two
  Builder examples are not shipped: `downloadDemoData()` downloads them on
  request into `tools::R_user_dir()` and checks size and MD5. Test files that
  are skipped as a whole on CRAN are not shipped either.
* The source and license of every shipped data set are recorded in
  `data-raw/DATASETS.md` in the source repository.
* Nothing is written outside `tempdir()` during examples and tests.

## Examples

* Every exported function has a runnable example. Examples that need a
  suggested package check that it is installed; those that take more than a
  few seconds (loading 'SingleCellExperiment' or 'Seurat') are in `\donttest{}`.

## Tests

* Under CRAN settings the slow Builder integration tests and the tests that need
  a browser, Node.js, Chrome, a server or a subprocess are skipped with
  `skip_on_cran()`. Core tests (CRB I/O, conversions, AnnData `.h5ad` and
  `.h5mu` fixtures) run; the tests that need the Zarr store fixtures cannot ship
  them (tarball paths over 100 bytes) and run from a git checkout. The full suite
  runs on GitHub Actions.
