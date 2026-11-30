## Demo files that are too large for the package tarball. They stay in the
## GitHub repository and are downloaded on request into the user cache. Paths
## are relative to the installed package root.
##
## A file is downloaded from the release tag of the installed version
## (v<version>): the release workflow tags every version on master, and that
## tag holds exactly the files, sizes and MD5 sums listed here, because they
## come from the same commit. No tag is written down, so nothing changes when a
## version or a file changes. A version that is not released yet (a pull
## request, a development install) has no tag; it falls back to master, and
## the MD5 check still refuses any file that differs.
.demo_data_url_base <- "https://raw.githubusercontent.com/mihem/CerebroNexus/"
.demo_data_files <- data.frame(
  path = c(
    "extdata/examples/demo_spatial_visium.crb",
    "extdata/examples/demo_spatial_slideseq.crb",
    "extdata/examples/demo_spatial_merfish.crb",
    "extdata/examples/demo_spatial_xenium.crb",
    "extdata/examples/demo_hla_tcr_dextramer.crb",
    "builder/fixtures/trekker_spatial/trekker_4_tissues.qs2",
    "builder/fixtures/trekker_spatial/tissue_01_he.jpg",
    "builder/fixtures/trekker_spatial/tissue_02_he.jpg",
    "builder/fixtures/trekker_spatial/tissue_03_he.jpg",
    "builder/fixtures/trekker_spatial/tissue_04_he.jpg",
    "builder/fixtures/spatial_alignment/visium_breast_cancer.rds",
    "builder/fixtures/spatial_alignment/visium_breast_cancer_he.jpg",
    "builder/fixtures/xenium_mouse_brain/xenium_mouse_brain.rds",
    "builder/fixtures/xenium_mouse_brain/xenium_mouse_brain_dapi.png",
    "builder/fixtures/pbmc_tcr_bcr/pbmc_tcr_bcr.rds"
  ),
  size = c(
    759430,
    471639,
    1091169,
    743245,
    666436,
    1157977,
    178655,
    176908,
    176905,
    176367,
    178744,
    60318,
    684864,
    778349,
    1088664
  ),
  md5 = c(
    "d90af44866611f1ed0a8b6bee69fecaf",
    "c93472444c76588e6a68c3d082f79a02",
    "b0c01e44b6d91e3681819ec1535d1585",
    "48400923c2ae408858f32c65bef13e19",
    "e5e962959b1e0349483aafa88ca48aca",
    "b98ccd6a7941f38c771a523dc6ef1227",
    "77d1c60474eb05c19dd30c8d704d96b8",
    "71f87d64ca80801d1ff7857c5e7b5d81",
    "1a41735961966a8bb004ba4097f328bc",
    "fa778ec553dcda52a4e3ba0b501ed727",
    "15a538b8c70f1192efaaff77e7c359a3",
    "106b73c0eb251101e424ea4f585e37b5",
    "5402482bec98e676d50426b74af7a98c",
    "9239a4c88770ca8286c7aa5ee85b2472",
    "333475a66904eb80b697dd0396695714"
  ),
  stringsAsFactors = FALSE
)

## The demo data sets of the bundled demo app that downloadDemoData() offers.
## The Trekker demo is derived from vendor data that may not be redistributed,
## so it is only part of the source repository.
.demo_datasets <- c(
  "Mouse brain (Visium)" = "extdata/examples/demo_spatial_visium.crb",
  "Mouse hippocampus (Slide-seq v2)" = "extdata/examples/demo_spatial_slideseq.crb",
  "Mouse ileum (MERFISH)" = "extdata/examples/demo_spatial_merfish.crb",
  "Mouse brain (Xenium)" = "extdata/examples/demo_spatial_xenium.crb",
  "HLA & TCR" = "extdata/examples/demo_hla_tcr_dextramer.crb"
)

## The places a demo file is downloaded from, in order: the release tag of the
## installed version, then master (see the top of this file).
.demoDataRefs <- function(
  version = as.character(utils::packageVersion("CerebroNexus"))
) {
  c(paste0("v", version), "master")
}

## The cache keeps the repository layout, so the files of one Builder example
## stay together. It is shared by all versions: a cached file is used only
## while its MD5 sum matches (.demoDataCached()), so a version reuses what an
## earlier one downloaded and downloads only files that changed.
.demoDataCacheRoot <- function() {
  file.path(tools::R_user_dir("CerebroNexus", "cache"), "demo-data")
}

## Where a demo file is: the installed copy when the package has it (a source
## checkout does), else its place in the user cache, which may not exist yet.
.demoDataPath <- function(path) {
  installed <- system.file(path, package = "CerebroNexus")
  if (nzchar(installed)) {
    return(installed)
  }
  file.path(.demoDataCacheRoot(), path)
}

## TRUE when `target` holds the registered file: its size and MD5 sum match.
.demoDataCached <- function(target, file) {
  file.exists(target) &&
    identical(unname(file.size(target)), file$size) &&
    identical(unname(tools::md5sum(target)), file$md5)
}

## The registered demo files in one directory, e.g. a Builder example.
.demoDataFiles <- function(directory) {
  .demo_data_files$path[dirname(.demo_data_files$path) == directory]
}

## Downloads the registered demo files in `paths` that are neither installed
## nor cached with the right size and MD5 sum. Each place of .demoDataRefs()
## is tried in turn; a file is written to a temporary name first and moved into
## place only when its size and MD5 sum match. Returns the local paths.
.demoDataFetch <- function(paths, quiet = FALSE, refs = .demoDataRefs()) {
  unknown <- setdiff(paths, .demo_data_files$path)
  if (length(unknown)) {
    stop("Unknown demo file: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  old <- options(timeout = max(300, getOption("timeout")))
  on.exit(options(old), add = TRUE)
  for (path in paths) {
    target <- .demoDataPath(path)
    file <- .demo_data_files[.demo_data_files$path == path, ]
    if (.demoDataCached(target, file)) {
      next
    }
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    ok <- FALSE
    for (ref in refs) {
      url <- paste0(.demo_data_url_base, ref, "/inst/", path)
      if (!quiet) {
        message(
          "Downloading ",
          basename(path),
          sprintf(" (%.1f MB) from ", file$size / 1024^2),
          url
        )
      }
      temporary <- tempfile(basename(path), tmpdir = dirname(target))
      ok <- tryCatch(
        utils::download.file(url, temporary, mode = "wb", quiet = TRUE) == 0L,
        error = function(error) FALSE,
        warning = function(warning) FALSE
      )
      ok <- isTRUE(ok) &&
        .demoDataCached(temporary, file) &&
        file.rename(temporary, target)
      unlink(temporary)
      if (ok) {
        break
      }
    }
    if (!ok) {
      stop(
        "Could not download the demo file ",
        basename(path),
        " from ",
        paste0(.demo_data_url_base, refs[[1L]], "/inst/", path),
        ". Check the internet connection and try again.",
        call. = FALSE
      )
    }
  }
  vapply(paths, .demoDataPath, character(1), USE.NAMES = FALSE)
}

#' @title
#' Download the larger demo data sets
#'
#' @description
#' The spatial (Visium, Slide-seq, MERFISH, Xenium) and HLA & TCR demo data
#' sets are not included in the package to keep it small.
#' \code{downloadDemoData()} downloads their \code{.crb} files from the
#' CerebroNexus GitHub repository (the release of the installed version) into
#' the user cache, \code{tools::R_user_dir("CerebroNexus", "cache")}, and
#' checks the size and MD5 sum of each file. Files that are already there with
#' the right MD5 sum are not downloaded again, also after an update.
#'
#' The demo app shipped with the package,
#' \code{shiny::runApp(system.file(package = "CerebroNexus"))}, lists the
#' downloaded data sets next to the bundled one. The tissue images of the
#' Visium and Xenium demos are only part of the demo app in the source
#' repository.
#'
#' @param datasets Names of the demo data sets to download; defaults to all of
#' them: "Mouse brain (Visium)", "Mouse hippocampus (Slide-seq v2)",
#' "Mouse ileum (MERFISH)", "Mouse brain (Xenium)" and "HLA & TCR".
#'
#' @return
#' A named character vector with the paths of the downloaded \code{.crb} files,
#' invisibly. It can be passed to \code{launchCerebro(crb_file_to_load = ...)}.
#'
#' @examples
#' if (interactive()) {
#'   files <- downloadDemoData("Mouse brain (Visium)")
#'   launchCerebro(mode = "closed", crb_file_to_load = files)
#' }
#'
#' @export
downloadDemoData <- function(datasets = names(.demo_datasets)) {
  unknown <- setdiff(datasets, names(.demo_datasets))
  if (!is.character(datasets) || !length(datasets) || length(unknown)) {
    stop(
      "'datasets' must name demo data sets from: ",
      paste0('"', names(.demo_datasets), '"', collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  paths <- .demoDataFetch(unname(.demo_datasets[datasets]))
  invisible(stats::setNames(paths, datasets))
}
