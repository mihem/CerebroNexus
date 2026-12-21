## Shared helpers for CerebroNexus demo data scripts (data-raw/external/).
##
## Directory layout under `<data_dir>/<dataset>/`:
##   source/            Official downloaded files (never modified)
##   builder/           Standard input object for Builder UI or CLI
##   viewer/h5/         Viewer .crb + .h5 sidecar (+ optional companion assets)
##   viewer/embedded/   Viewer .crb with embedded expression (+ optional assets)
##
## Data root resolution order:
##   1. Explicit `data_dir` argument
##   2. CEREBRO_DATA_DIR environment variable
##   3. CEREBRO_LARGE_CACHE environment variable (legacy alias)
##
## There is no default location: the downloads are tens to hundreds of GB, so
## the user must say where they go. Without one of the three, this stops.

demo_data_dir <- function(data_dir = NULL) {
  if (is.null(data_dir)) {
    for (var in c("CEREBRO_DATA_DIR", "CEREBRO_LARGE_CACHE")) {
      val <- Sys.getenv(var, "")
      if (nzchar(val)) {
        data_dir <- val
        break
      }
    }
  }
  if (!is.null(data_dir)) {
    if (
      !is.character(data_dir) ||
        length(data_dir) != 1L ||
        is.na(data_dir) ||
        !nzchar(data_dir)
    ) {
      stop("data_dir must be a single non-empty path.", call. = FALSE)
    }
    return(data_dir)
  }
  stop(
    "No data directory is set. The demo data is large (up to about 160 GB), ",
    "so choose where it goes: pass --data-dir=<path> (or data_dir = <path>), ",
    "or set the CEREBRO_DATA_DIR environment variable.",
    call. = FALSE
  )
}

demo_dataset_dir <- function(id, data_dir = NULL) {
  file.path(demo_data_dir(data_dir), id)
}

demo_source_dir <- function(id, data_dir = NULL) {
  file.path(demo_dataset_dir(id, data_dir), "source")
}

demo_builder_dir <- function(id, data_dir = NULL) {
  file.path(demo_dataset_dir(id, data_dir), "builder")
}

demo_viewer_dir <- function(
  id,
  backend = c("h5", "embedded"),
  data_dir = NULL
) {
  file.path(demo_dataset_dir(id, data_dir), "viewer", match.arg(backend))
}

## Viewer files are reused while they exist. Warns when they are older than
## a file of the demo's builder/ (<dataset>/viewer/<backend>/<crb> next to
## <dataset>/builder/): the Builder input was made again after them. Nothing
## is rebuilt here; that can take hours. Returns TRUE when it warned.
demo_warn_stale_viewer <- function(crb_path, label = basename(crb_path)) {
  builder <- file.path(dirname(dirname(dirname(crb_path))), "builder")
  viewer <- c(crb_path, sub("[.]crb$", ".h5", crb_path))
  viewer <- viewer[file.exists(viewer)]
  inputs <- list.files(builder, recursive = TRUE, full.names = TRUE)
  if (!length(viewer) || !length(inputs)) {
    return(invisible(FALSE))
  }
  built <- min(file.mtime(viewer))
  newer <- inputs[file.mtime(inputs) > built]
  if (!length(newer)) {
    return(invisible(FALSE))
  }
  warning(
    label,
    ": the Viewer files were made before the Builder input ",
    basename(newer[[1L]]),
    " and were used as they are. Add --force (with --stage=viewer) to make ",
    "them again from it.",
    call. = FALSE,
    immediate. = TRUE
  )
  invisible(TRUE)
}

demo_check_backend <- function(backend, supported, label) {
  backend <- match.arg(backend, c("h5", "embedded"))
  if (!backend %in% supported) {
    stop(
      label,
      " supports viewer backend ",
      paste(sprintf('"%s"', supported), collapse = " or "),
      ' only, not "',
      backend,
      '".',
      call. = FALSE
    )
  }
  backend
}

demo_stage_ready <- function(paths, overwrite = FALSE) {
  if (isTRUE(overwrite) || !length(paths)) {
    return(FALSE)
  }
  all(vapply(
    paths,
    function(p) {
      if (dir.exists(p)) {
        length(list.files(p, all.files = FALSE)) > 0L
      } else {
        file.exists(p) && isTRUE(file.size(p) > 0)
      }
    },
    logical(1)
  ))
}

demo_require_packages <- function(packages, label) {
  missing <- packages[
    !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
  ]
  if (length(missing)) {
    stop(
      label,
      " requires package(s): ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

demo_file_checksum <- function(path, spec) {
  if (!is.null(spec$sha256)) {
    ## The system tool is faster on large files; tools::sha256sum() (R >= 4.5)
    ## covers systems without one
    tool <- Sys.which("sha256sum")
    args <- shQuote(normalizePath(path, winslash = "/"))
    if (!nzchar(tool)) {
      tool <- Sys.which("shasum")
      args <- c("-a", "256", args)
    }
    if (!nzchar(tool)) {
      tools_ns <- asNamespace("tools")
      if (exists("sha256sum", envir = tools_ns, inherits = FALSE)) {
        sha256 <- get("sha256sum", envir = tools_ns)
        return(list(
          observed = tolower(unname(sha256(path))),
          expected = tolower(spec$sha256)
        ))
      }
      warning(
        "Cannot check the SHA-256 of ",
        basename(path),
        ": no sha256sum or shasum found, and this R has no ",
        "tools::sha256sum().",
        call. = FALSE
      )
      return(NULL)
    }
    output <- system2(tool, args, stdout = TRUE, stderr = TRUE)
    status <- attr(output, "status")
    if (!is.null(status) && status != 0L) {
      stop("Could not checksum ", basename(path), ".", call. = FALSE)
    }
    return(list(
      observed = tolower(strsplit(output[[1L]], "[[:space:]]+")[[1L]][[1L]]),
      expected = tolower(spec$sha256)
    ))
  }
  if (!is.null(spec$md5)) {
    return(list(
      observed = unname(tools::md5sum(path)),
      expected = tolower(spec$md5)
    ))
  }
  NULL
}

demo_validate_file <- function(path, spec, checksum = FALSE) {
  if (!file.exists(path) || dir.exists(path)) {
    return(FALSE)
  }
  size <- unname(file.info(path)$size)
  if (!is.finite(size) || size <= 0) {
    return(FALSE)
  }
  if (!is.null(spec$size) && size != spec$size) {
    return(FALSE)
  }
  if (isTRUE(checksum)) {
    sums <- demo_file_checksum(path, spec)
    if (!is.null(sums) && !identical(sums$observed, sums$expected)) {
      stop("Checksum mismatch for ", basename(path), ".", call. = FALSE)
    }
  }
  TRUE
}

## Downloads `spec$url` to `destination` unless already valid. Resumable via curl.
demo_download_file <- function(spec, destination, overwrite = FALSE) {
  if (!isTRUE(overwrite) && demo_validate_file(destination, spec)) {
    return(destination)
  }
  dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
  partial <- paste0(destination, ".part")
  if (file.exists(destination)) {
    unlink(destination, force = TRUE)
  }
  ## A partial file longer than the whole cannot be resumed; one exactly as
  ## long only needs its check
  held <- if (file.exists(partial)) file.size(partial) else 0
  if (!is.null(spec$size) && held > spec$size) {
    unlink(partial, force = TRUE)
  }
  complete <- !is.null(spec$size) && held == spec$size

  curl <- Sys.which("curl")
  if (complete) {
    message("Checking the downloaded ", basename(destination), " ...")
  } else if (nzchar(curl)) {
    status <- system2(
      curl,
      c(
        "-fL",
        "--retry",
        "8",
        "--retry-delay",
        "5",
        "--continue-at",
        "-",
        "-o",
        shQuote(partial),
        shQuote(spec$url)
      )
    )
    if (!identical(status, 0L)) {
      stop(
        "Download failed for ",
        basename(destination),
        " from ",
        spec$url,
        ". Run again to resume it.",
        call. = FALSE
      )
    }
  } else {
    if (file.exists(partial)) {
      unlink(partial, force = TRUE)
    }
    old_options <- options(timeout = max(getOption("timeout"), 86400))
    on.exit(options(old_options), add = TRUE)
    utils::download.file(spec$url, partial, mode = "wb", method = "libcurl")
  }

  ## A bad file is removed: resuming it again could never repair it
  problem <- tryCatch(
    if (demo_validate_file(partial, spec, checksum = TRUE)) {
      NULL
    } else {
      "is incomplete or has the wrong size"
    },
    error = function(e) conditionMessage(e)
  )
  if (!is.null(problem)) {
    unlink(partial, force = TRUE)
    stop(
      "The download of ",
      basename(destination),
      " ",
      sub("^Checksum mismatch.*$", "does not match its checksum", problem),
      "; it was removed. Run again to download it anew. If that fails ",
      "the same way, the file at ",
      spec$url,
      " may have changed.",
      call. = FALSE
    )
  }
  if (!file.rename(partial, destination)) {
    stop("Could not publish ", basename(destination), ".", call. = FALSE)
  }
  destination
}

## Hard-links `from` to `to` (falls back to copy when cross-device).
demo_place_file <- function(from, to, overwrite = FALSE) {
  if (
    !isTRUE(overwrite) &&
      file.exists(to) &&
      identical(file.size(to), file.size(from))
  ) {
    return(to)
  }
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  unlink(to, force = TRUE)
  if (!suppressWarnings(file.link(from, to)) && !file.copy(from, to)) {
    stop("Could not place ", basename(to), ".", call. = FALSE)
  }
  to
}

## Atomically swaps `stage` into `target`, preserving an existing `target` on failure.
demo_publish_dir <- function(stage, target, label = basename(target)) {
  parent <- dirname(target)
  dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  backup <- NULL
  if (dir.exists(target)) {
    backup <- tempfile(paste0(basename(target), "-previous-"), parent)
    if (!file.rename(target, backup)) {
      stop("Cannot preserve previous ", label, " directory.", call. = FALSE)
    }
  }
  if (!file.rename(stage, target)) {
    if (!is.null(backup)) {
      file.rename(backup, target)
    }
    stop(
      "Cannot publish ",
      label,
      "; previous directory preserved.",
      call. = FALSE
    )
  }
  if (!is.null(backup)) {
    unlink(backup, recursive = TRUE)
  }
  invisible(target)
}

## Validates cell and feature names before writing a Builder input object.
demo_check_builder_names <- function(
  cells,
  features,
  label = "Builder input"
) {
  for (kind in c("cell", "feature")) {
    vals <- if (kind == "cell") cells else features
    blank <- is.na(vals) | !nzchar(vals)
    if (any(blank)) {
      stop(
        label,
        " has ",
        sum(blank),
        " blank ",
        kind,
        " names.",
        call. = FALSE
      )
    }
    if (anyDuplicated(vals)) {
      dups <- unique(vals[duplicated(vals)])
      stop(
        label,
        " has ",
        length(dups),
        " duplicate ",
        kind,
        " names (e.g. ",
        paste(utils::head(dups, 4L), collapse = ", "),
        ").",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

## Standard log1p(counts / colSum * scale) normalisation for sparse dgCMatrix.
demo_log_normalize <- function(counts, scale = 1e4) {
  totals <- Matrix::colSums(counts)
  totals[totals == 0] <- 1
  lengths <- diff(counts@p)
  counts@x <- log1p(counts@x / rep(totals, lengths) * scale)
  counts
}

# Retain the full group rankings without loading millions of repeated gene
# and cluster names on every open. Only use on a newly staged H5 export.
demo_store_summaries <- function(object, path) {
  backend <- object$getExpressionBackend()
  file <- file.path(dirname(path), backend$location)
  genes <- object$getGeneNames()
  for (field in c("most_expressed_genes", "mean_expression")) {
    tables <- object[[field]]
    for (group in names(tables)) {
      tab <- tables[[group]]
      labels <- unique(tab$cluster)
      index <- match(tab$gene, genes)
      stopifnot(
        !anyNA(index),
        identical(tab$cluster, rep(labels, each = length(genes)))
      )
      key <- paste(field, group, sep = "_")
      rhdf5::h5write(index, file, paste0(key, "_gene"), level = 1L)
      rhdf5::h5write(tab[[3L]], file, key, level = 1L)
      object[[field]][[group]] <- structure(
        list(key = key, labels = labels, metric = names(tab)[3L]),
        class = "cerebro_h5_summary"
      )
    }
  }
  digest <- unname(tools::md5sum(file))
  object$setExpressionBackend("h5", backend$location, digest)
  CerebroNexus:::.rememberExpressionSidecar(file, digest)
}

demo_publish_h5 <- function(path, id, object, input, viewer_dir) {
  demo_store_summaries(object, path)
  demo_finish_viewer(path, id, object, input)
  backend <- object$getExpressionBackend()
  demo_publish_dir(dirname(path), viewer_dir, paste(id, "viewer"))
  # The atomic directory rename keeps the verified sidecar unchanged.
  file <- file.path(viewer_dir, backend$location)
  CerebroNexus:::.keepExpressionSidecar(
    CerebroNexus:::.expressionSidecarRecord(file, backend$md5)
  )
  file.path(viewer_dir, basename(path))
}

## Store attribution inside the CRB so exported apps retain it offline.
demo_finish_viewer <- function(
  path,
  id,
  object = CerebroNexus::readCerebro(path),
  input
) {
  credit <- switch(
    id,
    "1m" = c(
      "10x Genomics",
      "1M neurons, Cell Ranger 1.3.0",
      "E18 brain scRNA-seq"
    ),
    allen = c(
      "Yao et al., Nature 624:317 (2023)",
      "Allen Brain Cell Atlas, C57BL6J-638850, 20231215",
      "MERFISH"
    ),
    cosmx = c(
      "He et al., Nature Biotechnology 40:1794 (2022)",
      "NanoString NSCLC FFPE flat files",
      "CosMx SMI"
    ),
    eae = ,
    ms = c(
      "Kukanja et al., Cell 187:1990 (2024)",
      "Zenodo 8037425",
      if (id == "eae") "Mouse spinal cord ISS" else "Human spinal cord Xenium"
    ),
    ren = c(
      "Ren et al., Cell (2021)",
      "GSE158055 and HCA 5f607e50-ba22-4598-b1e9-f3d9d7a35dcc",
      "scRNA-seq and TCR/BCR"
    ),
    tcell = c(
      "Zheng et al., Science (2021)",
      "Zenodo 5461803",
      "Pan-cancer T-cell scRNA-seq and TCR"
    ),
    "xenium-prime" = c(
      "10x Genomics",
      "Xenium_Prime_Mouse_Brain_Coronal_FF, XOA 3.0.0",
      "Xenium Prime 5K"
    ),
    dlpfc = c(
      "Maynard et al., Nature Neuroscience (2021), spatialLIBD",
      "spatial-dlpfc S3 and LieberInstitute/HumanPilot 044446d6",
      "Visium"
    ),
    c(
      "10x Genomics",
      switch(
        id,
        breast = "V1 Breast Cancer Block A, sections 1 and 2",
        mouse_brain = "V1 Mouse Brain Sagittal, anterior and posterior, sections 1 and 2",
        prostate = "FFPE Human Prostate Cancer and Normal Prostate"
      ),
      "Visium"
    )
  )
  license <- switch(
    id,
    allen = "CC BY-NC 4.0 (Allen Institute terms of use)",
    cosmx = "None stated on the dataset page",
    dlpfc = "No separate data licence stated. HumanPilot repository: Artistic-2.0",
    "1m" = ,
    "xenium-prime" = "See 10x Genomics dataset terms",
    "CC BY 4.0"
  )
  object$addExtraTable(
    "data_provenance",
    data.frame(
      field = c(
        "publication",
        "source",
        "technology",
        "input",
        "expression",
        "embedding",
        "license"
      ),
      value = c(
        credit,
        basename(input),
        switch(
          id,
          allen = "Allen log2 expression",
          ren = "Authors' normalized X",
          eae = ,
          ms = "Authors' h5ad X",
          "Normalized expression"
        ),
        paste(object$availableProjections(), collapse = ", "),
        license
      )
    )
  )
  if (length(object$spatial)) {
    names(object$spatial) <- demo_section_names(names(object$spatial))
  }
  CerebroNexus::saveCerebro(object, path, viewer_binary = "never")
  demo_ensure_viewer_pack(path, overwrite = TRUE)
}

demo_section_names <- function(x) sub("^spatial \\[(.*)\\]$", "\\1", x)

## Builds or validates the Viewer Pack next to a prepared .crb file.
demo_ensure_viewer_pack <- function(crb_path, overwrite = FALSE) {
  if (!isTRUE(overwrite)) {
    checked <- CerebroNexus::validateViewerPack(crb_path, full = TRUE)
    if (isTRUE(checked$valid)) {
      chains <- as.character(checked$manifest$hla_chains)
      first_frames <- file.path("hla_tcr", paste0(chains, ".first.v3.qs2"))
      if (
        (!length(chains) ||
          all(first_frames %in% checked$manifest$assets$path)) &&
          !CerebroNexus:::.viewerPackImmuneOutdated(checked$manifest)
      ) {
        return(invisible(checked$path))
      }
    }
  }
  message("Building Viewer Pack for ", basename(crb_path))
  CerebroNexus::buildViewerPack(
    crb_path,
    viewer_binary = "always",
    overwrite = TRUE
  )
}

## The pictures of a viewer CRB kept outside it: files in `<crb stem>.pictures/`
## plus `pictures.rds`, section -> label -> list(path, bounds) with `path`
## relative to that folder. This is the `spatial_images` form that the Viewer
## and createShinyApp() take. `absolute = TRUE` makes the paths absolute.
## Returns NULL when the CRB has no such folder.
demo_pictures_manifest <- function(crb_path, absolute = FALSE) {
  folder <- sub("[.]crb$", ".pictures", crb_path)
  file <- file.path(folder, "pictures.rds")
  if (!file.exists(file)) {
    return(NULL)
  }
  manifest <- readRDS(file)
  attr(manifest, "crb") <- NULL
  if (absolute) {
    manifest <- lapply(manifest, function(section) {
      lapply(section, function(image) {
        image$path <- normalizePath(
          file.path(folder, image$path),
          winslash = "/",
          mustWork = TRUE
        )
        image
      })
    })
  }
  manifest
}

## Moves the pictures embedded in a viewer CRB out into `<crb stem>.pictures/`
## (see demo_pictures_manifest()), so the CRB itself is smaller. Pictures with
## anything beyond the image and its bounds (an alignment) stay embedded. Safe
## to repeat: with nothing left to move, nothing changes. Returns the number of
## pictures moved.
##
## `pictures.rds` notes the size and time of the CRB it was last checked
## against (attribute "crb", which readers of the list never see); while the
## CRB and the listed files are unchanged, the CRB is not read again.
demo_externalize_pictures <- function(crb_path) {
  folder <- sub("[.]crb$", ".pictures", crb_path)
  record <- file.path(folder, "pictures.rds")
  stamp <- function() {
    info <- file.info(crb_path)
    list(size = unname(info$size), mtime = as.numeric(info$mtime))
  }
  save_manifest <- function(manifest, checked) {
    attr(manifest, "crb") <- checked
    saveRDS(manifest, record)
  }
  if (file.exists(record)) {
    known <- readRDS(record)
    listed <- unlist(lapply(known, function(s) vapply(s, `[[`, "", "path")))
    if (
      identical(attr(known, "crb"), stamp()) &&
        all(file.exists(file.path(folder, listed)))
    ) {
      return(0L)
    }
  }
  cerebro <- CerebroNexus::readCerebro(crb_path)
  manifest <- demo_pictures_manifest(crb_path) %||% list()
  plain <- c("histology_image", "histology_image_bounds", "image_label")
  extensions <- c(png = "png", jpeg = "jpg", jpg = "jpg", `svg+xml` = "svg")
  safe <- function(x) gsub("[^A-Za-z0-9_.-]", "_", x)
  updated <- list()
  moved <- 0L
  for (name in cerebro$availableSpatial()) {
    data <- cerebro$getSpatialData(name, hydrate_expression = FALSE)
    for (label in names(data$histology_images)) {
      image <- data$histology_images[[label]]
      uri <- image$histology_image
      if (
        !is.character(uri) ||
          length(setdiff(names(image), plain)) ||
          !startsWith(uri, "data:image/")
      ) {
        next
      }
      head <- substr(uri, 1L, 40L)
      prefix <- regmatches(head, regexpr("^data:image/[a-z+]+;base64,", head))
      extension <- extensions[sub("^data:image/([a-z+]+);.*$", "\\1", prefix)]
      if (!length(prefix) || is.na(extension)) {
        next
      }
      dir.create(folder, recursive = TRUE, showWarnings = FALSE)
      file <- paste0(safe(name), "__", safe(label), ".", extension)
      base64enc::base64decode(
        substr(uri, nchar(prefix) + 1L, nchar(uri)),
        output = file.path(folder, file)
      )
      manifest[[name]][[label]] <- list(
        path = file,
        bounds = image$histology_image_bounds
      )
      data$histology_images[[label]] <- NULL
      updated[[name]] <- data
      moved <- moved + 1L
    }
  }
  ## Keep only pictures of sections this CRB has and of files that exist: a
  ## folder left by an older run must not leak into the manifest
  kept <- manifest[intersect(names(manifest), cerebro$availableSpatial())]
  kept <- lapply(kept, function(section) {
    section[file.exists(file.path(folder, vapply(section, `[[`, "", "path")))]
  })
  kept <- kept[lengths(kept) > 0L]
  stale <- length(manifest) > 0L && !identical(kept, manifest)
  manifest <- kept
  if (!moved && !stale) {
    if (file.exists(record)) {
      save_manifest(manifest, stamp())
    }
    return(0L)
  }
  ## Manifest first: the pictures must never exist only in a CRB being saved
  saveRDS(manifest, record)
  listed <- unlist(lapply(manifest, function(s) vapply(s, `[[`, "", "path")))
  unlink(setdiff(
    list.files(folder, full.names = TRUE),
    file.path(folder, c("pictures.rds", listed))
  ))
  for (name in names(updated)) {
    cerebro$addSpatialData(name, updated[[name]])
  }
  CerebroNexus::saveCerebro(cerebro, crb_path, viewer_binary = "never")
  if (file.exists(record)) {
    save_manifest(manifest, stamp())
  }
  demo_ensure_viewer_pack(crb_path)
  moved
}

## The reverse of demo_externalize_pictures(): puts the pictures of
## `<crb stem>.pictures/` back into the CRB and removes that folder. Does nothing
## without the folder. Returns the number of pictures embedded.
demo_embed_pictures <- function(crb_path) {
  manifest <- demo_pictures_manifest(crb_path, absolute = TRUE)
  if (!length(manifest)) {
    return(0L)
  }
  mime <- c(png = "png", jpg = "jpeg", jpeg = "jpeg", svg = "svg+xml")
  cerebro <- CerebroNexus::readCerebro(crb_path)
  embedded <- 0L
  for (name in names(manifest)) {
    data <- cerebro$getSpatialData(name, hydrate_expression = FALSE)
    for (label in names(manifest[[name]])) {
      image <- manifest[[name]][[label]]
      extension <- tolower(tools::file_ext(image$path))
      data$histology_images[[label]] <- list(
        histology_image = paste0(
          "data:image/",
          mime[[extension]],
          ";base64,",
          base64enc::base64encode(image$path)
        ),
        histology_image_bounds = image$bounds,
        image_label = label
      )
      embedded <- embedded + 1L
    }
    cerebro$addSpatialData(name, data)
  }
  CerebroNexus::saveCerebro(cerebro, crb_path, viewer_binary = "never")
  unlink(sub("[.]crb$", ".pictures", crb_path), recursive = TRUE)
  demo_ensure_viewer_pack(crb_path)
  embedded
}

## Streaming .h5ad writer for matrices an in-memory object cannot hold (more
## than 2^31 - 1 non-zero values) or that are merged from many files. Only X is
## written here, in slices; obs, var, obsm and uns go through the package's
## AnnData writer (R/exportToH5ad.R), so the file opens with anndata as it is.
.demo_h5ad_create_array <- function(file, name, n, type) {
  rhdf5::h5createDataset(
    file,
    name,
    dims = n,
    H5type = type,
    chunk = max(1, min(n, 2^20)),
    level = 1L
  )
}

demo_write_h5ad <- function(
  path,
  x,
  obs_index,
  obs,
  var_index,
  obsm = list(),
  colors = list(),
  block = 2e5,
  value_type = "H5T_IEEE_F32LE"
) {
  demo_require_packages("rhdf5", "h5ad writer")
  demo_check_builder_names(obs_index, var_index, basename(path))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  stage <- paste0(path, ".part")
  unlink(stage)
  on.exit(
    {
      rhdf5::h5closeAll()
      unlink(stage)
    },
    add = TRUE
  )
  rhdf5::h5createFile(stage)
  rhdf5::h5createGroup(stage, "X")

  if (inherits(x, "dgCMatrix")) {
    n <- length(x@x)
    .demo_h5ad_create_array(stage, "X/data", n, value_type)
    .demo_h5ad_create_array(stage, "X/indices", n, "H5T_STD_I32LE")
    .demo_h5ad_create_array(stage, "X/indptr", length(x@p), "H5T_STD_I64LE")
    slice <- 2^24
    for (start in seq(1, max(n, 1), by = slice)) {
      end <- min(start + slice - 1, n)
      if (end < start) {
        next
      }
      count <- end - start + 1
      rhdf5::h5write(
        x@x[start:end],
        stage,
        "X/data",
        start = start,
        count = count
      )
      rhdf5::h5write(
        x@i[start:end],
        stage,
        "X/indices",
        start = start,
        count = count
      )
    }
    rhdf5::h5write(as.numeric(x@p), stage, "X/indptr")
    shape <- c(ncol(x), nrow(x))
  } else if (is.null(x$keep)) {
    # All cells in source order: copy the compressed arrays directly.
    src <- rhdf5::H5Fopen(x$from, flags = "H5F_ACC_RDONLY")
    dest <- rhdf5::H5Fopen(stage)
    tryCatch(
      {
        for (key in c("data", "indices", "indptr")) {
          rhdf5::H5Ocopy(
            src,
            paste0(x$group, "/", key),
            dest,
            paste0("X/", key)
          )
        }
      },
      finally = {
        rhdf5::H5Fclose(dest)
        rhdf5::H5Fclose(src)
      }
    )
    shape <- c(length(obs_index), length(var_index))
  } else {
    listing <- rhdf5::h5ls(x$from, recursive = TRUE, all = TRUE)
    dtype_of <- function(nm) {
      row <- listing[
        paste0(listing$group, "/", listing$name) ==
          paste0("/", x$group, "/", nm),
        ,
        drop = FALSE
      ]
      row$dtype[[1L]]
    }
    ptr <- as.numeric(rhdf5::h5read(
      x$from,
      paste0(x$group, "/indptr"),
      bit64conversion = "double"
    ))
    keep <- x$keep
    stopifnot(!is.unsorted(keep), all(keep >= 1L & keep <= length(ptr) - 1L))
    lens <- diff(ptr)[keep]
    n <- sum(lens)
    .demo_h5ad_create_array(stage, "X/data", n, dtype_of("data"))
    .demo_h5ad_create_array(stage, "X/indices", n, dtype_of("indices"))
    .demo_h5ad_create_array(
      stage,
      "X/indptr",
      length(keep) + 1L,
      "H5T_STD_I64LE"
    )
    written <- 0
    for (first in seq(1L, max(length(keep), 1L), by = block)) {
      rows <- keep[first:min(first + block - 1L, length(keep))]
      span <- c(ptr[[rows[[1L]]]] + 1, ptr[[rows[[length(rows)]] + 1L]])
      if (span[[2L]] < span[[1L]]) {
        next
      }
      count <- span[[2L]] - span[[1L]] + 1
      pos <- sequence(diff(ptr)[rows], from = ptr[rows] - span[[1L]] + 2)
      if (length(pos)) {
        for (arr in c("data", "indices")) {
          vals <- as.vector(rhdf5::h5read(
            x$from,
            paste0(x$group, "/", arr),
            start = span[[1L]],
            count = count
          ))[pos]
          rhdf5::h5write(
            vals,
            stage,
            paste0("X/", arr),
            start = written + 1,
            count = length(pos)
          )
        }
        written <- written + length(pos)
      }
    }
    rhdf5::h5write(c(0, cumsum(lens)), stage, "X/indptr")
    shape <- c(length(keep), length(var_index))
  }

  stopifnot(identical(
    as.integer(shape),
    c(length(obs_index), length(var_index))
  ))
  CerebroNexus:::.h5adPutAttrs(
    stage,
    "X",
    scalars = list(
      `encoding-type` = "csr_matrix",
      `encoding-version` = "0.1.0"
    ),
    arrays = list(shape = as.integer(shape))
  )
  obs <- lapply(as.list(obs), function(x) if (is.character(x)) factor(x) else x)
  CerebroNexus:::.h5adPutDataFrame(stage, "obs", obs_index, obs)
  CerebroNexus:::.h5adPutDataFrame(
    stage,
    "var",
    var_index,
    list(gene_symbols = var_index)
  )
  for (g in c("obsm", "obsp", "uns", "layers", "varm", "varp")) {
    CerebroNexus:::.h5adPutGroup(stage, g, "dict", "0.1.0")
  }
  for (nm in names(obsm)) {
    CerebroNexus:::.h5adPutArray(
      stage,
      paste0("obsm/", nm),
      t(as.matrix(obsm[[nm]]))
    )
  }
  for (nm in names(colors)) {
    lvls <- levels(obs[[nm]])
    cols <- unname(colors[[nm]][lvls])
    cols[is.na(cols)] <- "#BFBFBF"
    CerebroNexus:::.h5adPutStrings(stage, paste0("uns/", nm, "_colors"), cols)
  }
  rhdf5::h5closeAll()
  if (!file.rename(stage, path)) {
    stop("Could not publish ", basename(path), ".", call. = FALSE)
  }
  invisible(path)
}
