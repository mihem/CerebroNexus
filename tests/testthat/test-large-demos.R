## Tests for the unified data-raw/external/ helpers, registry, and h5ad round-trip.

demos_env <- function() {
  root <- testthat::test_path("..", "..", "data-raw", "external")
  helpers <- file.path(root, "helpers.R")
  registry <- file.path(root, "registry.R")
  testthat::skip_if_not(
    file.exists(helpers) && file.exists(registry),
    "data-raw/external not present (expected when checking a built package)"
  )
  env <- new.env(parent = globalenv())
  sys.source(helpers, envir = env)
  sys.source(registry, envir = env)
  env
}

test_that("demo_data_dir respects argument > CEREBRO_DATA_DIR > CEREBRO_LARGE_CACHE and has no default", {
  env <- demos_env()
  withr::local_envvar(c(
    CEREBRO_DATA_DIR = NA,
    CEREBRO_LARGE_CACHE = NA
  ))
  expect_error(env$demo_data_dir(), "No data directory is set")

  withr::local_envvar(c(CEREBRO_LARGE_CACHE = "/tmp/legacy-cache"))
  expect_identical(env$demo_data_dir(), "/tmp/legacy-cache")

  withr::local_envvar(c(CEREBRO_DATA_DIR = "/tmp/new-data-dir"))
  expect_identical(env$demo_data_dir(), "/tmp/new-data-dir")
  expect_identical(env$demo_data_dir("/tmp/explicit"), "/tmp/explicit")

  expect_identical(
    env$demo_source_dir("cosmx", "/tmp/root"),
    file.path("/tmp/root", "cosmx", "source")
  )
  expect_identical(
    env$demo_builder_dir("cosmx", "/tmp/root"),
    file.path("/tmp/root", "cosmx", "builder")
  )
  expect_identical(
    env$demo_viewer_dir("cosmx", "h5", "/tmp/root"),
    file.path("/tmp/root", "cosmx", "viewer", "h5")
  )
  expect_identical(
    env$demo_viewer_dir("dlpfc", "embedded", "/tmp/root"),
    file.path("/tmp/root", "dlpfc", "viewer", "embedded")
  )
})

test_that("demo_check_backend, demo_stage_ready, and demo_publish_dir enforce clean contracts", {
  env <- demos_env()
  expect_identical(env$demo_check_backend("h5", "h5", "1M"), "h5")
  expect_error(
    env$demo_check_backend("embedded", "h5", "1M"),
    'supports viewer backend "h5" only'
  )

  root <- withr::local_tempdir()
  f <- file.path(root, "out.rds")
  expect_false(env$demo_stage_ready(f))
  writeLines("ok", f)
  expect_true(env$demo_stage_ready(f))
  expect_false(env$demo_stage_ready(f, overwrite = TRUE))

  stage <- file.path(root, "stage")
  target <- file.path(root, "target")
  dir.create(stage)
  writeLines("v1", file.path(stage, "file.txt"))
  env$demo_publish_dir(stage, target, "test")
  expect_identical(readLines(file.path(target, "file.txt")), "v1")
  expect_false(dir.exists(stage))

  stage2 <- file.path(root, "stage2")
  dir.create(stage2)
  writeLines("v2", file.path(stage2, "file.txt"))
  env$demo_publish_dir(stage2, target, "test")
  expect_identical(readLines(file.path(target, "file.txt")), "v2")
})

test_that("Viewer files older than their Builder input are flagged, not rebuilt", {
  env <- demos_env()
  root <- withr::local_tempdir()
  builder <- file.path(root, "ds", "builder")
  viewer <- file.path(root, "ds", "viewer", "h5")
  dir.create(builder, recursive = TRUE)
  dir.create(viewer, recursive = TRUE)
  input <- file.path(builder, "ds.h5ad")
  crb <- file.path(viewer, "cerebro_ds.crb")
  h5 <- file.path(viewer, "cerebro_ds.h5")
  file.create(c(input, crb, h5))
  then <- Sys.time() - 3600
  Sys.setFileTime(input, then - 60)
  Sys.setFileTime(c(crb, h5), then)

  expect_no_warning(expect_false(env$demo_warn_stale_viewer(crb, "[ds]")))

  ## the Builder input made again after the Viewer files
  Sys.setFileTime(input, then + 60)
  expect_warning(
    expect_true(env$demo_warn_stale_viewer(crb, "[ds]")),
    "\\[ds\\]: the Viewer files were made before the Builder input ds.h5ad"
  )
  ## the older of the CRB and its H5 counts
  Sys.setFileTime(crb, then + 120)
  expect_warning(env$demo_warn_stale_viewer(crb, "[ds]"), "ds.h5ad")

  ## nothing to compare with: no warning
  unlink(builder, recursive = TRUE)
  expect_no_warning(expect_false(env$demo_warn_stale_viewer(crb, "[ds]")))
})

test_that("a SHA-256 is checked with or without a system tool", {
  env <- demos_env()
  f <- withr::local_tempfile()
  writeBin(charToRaw("abc"), f)
  abc <- "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  good <- list(size = 3, sha256 = toupper(abc))
  bad <- list(size = 3, sha256 = strrep("0", 64))

  if (nzchar(Sys.which("sha256sum")) || nzchar(Sys.which("shasum"))) {
    expect_identical(env$demo_file_checksum(f, good)$observed, abc)
    expect_true(env$demo_validate_file(f, good, checksum = TRUE))
    expect_error(
      env$demo_validate_file(f, bad, checksum = TRUE),
      "Checksum mismatch"
    )
  }

  withr::local_envvar(c(PATH = ""))
  if (exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE)) {
    expect_identical(env$demo_file_checksum(f, good)$observed, abc)
    expect_error(
      env$demo_validate_file(f, bad, checksum = TRUE),
      "Checksum mismatch"
    )
  } else {
    expect_warning(
      expect_null(env$demo_file_checksum(f, good)),
      "Cannot check the SHA-256"
    )
  }
})

test_that("a download that fails its check is removed so the next run starts anew", {
  env <- demos_env()
  root <- withr::local_tempdir()
  remote <- file.path(root, "remote.bin")
  writeBin(as.raw(1:200), remote)
  url <- paste0("file://", normalizePath(remote, winslash = "/"))
  if (!startsWith(url, "file:///")) {
    url <- sub("^file://", "file:///", url)
  }
  gone <- paste0(url, ".missing")
  dest <- file.path(root, "out", "x.bin")
  partial <- paste0(dest, ".part")
  good <- list(url = url, size = 200, md5 = unname(tools::md5sum(remote)))
  bad <- modifyList(good, list(md5 = strrep("0", 32)))

  expect_error(
    suppressMessages(env$demo_download_file(bad, dest)),
    "does not match its checksum; it was removed"
  )
  expect_false(file.exists(partial))
  expect_false(file.exists(dest))

  expect_identical(suppressMessages(env$demo_download_file(good, dest)), dest)
  expect_identical(readBin(dest, "raw", 300), as.raw(1:200))
  expect_false(file.exists(partial))

  ## a kept file is used as it is
  expect_identical(
    env$demo_download_file(modifyList(good, list(url = gone)), dest),
    dest
  )

  ## a partial file longer than the whole is dropped and fetched again
  unlink(dest)
  writeBin(as.raw(rep(9L, 300)), partial)
  expect_identical(suppressMessages(env$demo_download_file(good, dest)), dest)
  expect_identical(readBin(dest, "raw", 300), as.raw(1:200))

  ## a partial file of full length is only checked, never fetched again
  file.rename(dest, partial)
  expect_identical(
    suppressMessages(env$demo_download_file(
      modifyList(good, list(url = gone)),
      dest
    )),
    dest
  )
  expect_false(file.exists(partial))
})

test_that("demo_registry covers all demos and every dataset script parses cleanly", {
  env <- demos_env()
  reg <- env$demo_registry()
  expected_ids <- c(
    "1m",
    "ren",
    "cosmx",
    "tcell",
    "allen",
    "eae",
    "ms",
    "xenium-prime",
    "slide-tags-melanoma",
    "dlpfc",
    "mouse_brain",
    "breast",
    "prostate"
  )
  expect_setequal(names(reg), expected_ids)

  datasets_dir <- testthat::test_path(
    "..",
    "..",
    "data-raw",
    "external",
    "datasets"
  )
  for (id in expected_ids) {
    entry <- reg[[id]]
    script_path <- file.path(datasets_dir, entry$script)
    expect_true(file.exists(script_path), info = id)
    expect_true(is.function(entry$download), info = id)
    expect_true(is.function(entry$builder), info = id)
    expect_true(is.function(entry$viewer), info = id)
    if (entry$category != "visium-multi") {
      expect_identical(entry$backends, "h5", info = id)
    } else {
      expect_setequal(entry$backends, c("embedded", "h5"))
    }
  }

  ## Source every dataset script into a fresh env to verify syntax and symbol wiring
  script_env <- new.env(parent = env)
  for (sc in unique(vapply(reg, function(x) x$script, character(1)))) {
    expect_no_error(sys.source(file.path(datasets_dir, sc), envir = script_env))
  }
})

test_that("demo_write_h5ad produces a valid AnnData readable by convertH5adToCerebro", {
  skip_if_not_installed("rhdf5")
  env <- demos_env()
  root <- withr::local_tempdir()
  h5ad_path <- file.path(root, "mini.h5ad")

  counts <- Matrix::Matrix(
    c(1, 0, 2, 0, 3, 1, 0, 4, 2, 0, 1, 5),
    nrow = 3L,
    ncol = 4L,
    sparse = TRUE,
    dimnames = list(c("G1", "G2", "G3"), c("c1", "c2", "c3", "c4"))
  )
  obs <- data.frame(
    sample = factor(c("S1", "S1", "S2", "S2")),
    cluster = factor(c("A", "B", "A", "B")),
    row.names = colnames(counts)
  )
  umap <- matrix(c(0, 1, 2, 3, 3, 2, 1, 0), nrow = 4L, ncol = 2L)

  env$demo_write_h5ad(
    path = h5ad_path,
    x = counts,
    obs_index = colnames(counts),
    obs = obs,
    var_index = rownames(counts),
    obsm = list(X_umap = umap)
  )
  # Full 10x copy, as used by the 1M Builder.
  source <- h5ad_path
  h5ad_path <- file.path(root, "full.h5ad")
  env$demo_write_h5ad(
    h5ad_path,
    list(from = source, group = "X"),
    colnames(counts),
    obs,
    rownames(counts),
    obsm = list(X_umap = umap)
  )
  expect_true(file.exists(h5ad_path))

  out_dir <- file.path(root, "viewer")
  crb <- CerebroNexus::convertH5adToCerebro(
    h5ad_file = h5ad_path,
    result_dir = out_dir,
    groups = c("sample", "cluster"),
    main_group = "cluster",
    experiment_name = "Mini h5ad test",
    organism = "Homo sapiens",
    expression_matrix_mode = "h5",
    verbose = FALSE
  )
  expect_true(file.exists(crb))
  expect_true(file.exists(sub("[.]crb$", ".h5", crb)))
  obj <- CerebroNexus::readCerebro(crb)
  expect_identical(nrow(obj$meta_data), 4L)
  dest <- file.path(root, "published")
  crb <- env$demo_publish_h5(crb, "1m", obj, h5ad_path, dest)
  # Save without accessing either table first.
  saveCerebro(readCerebro(crb), crb, viewer_binary = "never")
  reopened <- readCerebro(crb)
  expect_identical(reopened$most_expressed_genes, obj$most_expressed_genes)
  expect_identical(reopened$mean_expression, obj$mean_expression)
})

test_that("the Allen viewer keeps every taxonomy level as a group", {
  skip_if_not_installed("rhdf5")
  env <- demos_env()
  sys.source(
    testthat::test_path(
      "..",
      "..",
      "data-raw",
      "external",
      "datasets",
      "allen_merfish.R"
    ),
    envir = env
  )
  env$demo_ensure_viewer_pack <- function(crb_path, overwrite = FALSE) NULL
  root <- withr::local_tempdir()
  n <- 240L
  cells <- sprintf("cell%03d", seq_len(n))
  counts <- Matrix::rsparsematrix(3L, n, 0.5, rand.x = function(k) {
    as.numeric(sample.int(5L, k, replace = TRUE))
  })
  dimnames(counts) <- list(c("G1", "G2", "G3"), cells)
  ## More levels than convertH5adToCerebro() keeps by default (100)
  obs <- data.frame(
    section = rep(c("s1", "s2"), length.out = n),
    class = rep(c("c1", "c2", "c3"), length.out = n),
    subclass = sprintf("sub%03d", seq_len(n) %% 120L),
    supertype = sprintf("super%03d", seq_len(n)),
    neurotransmitter = rep(c("Glut", "GABA"), length.out = n)
  )
  env$demo_write_h5ad(
    file.path(env$demo_builder_dir("allen", root), "allen_merfish.h5ad"),
    counts,
    cells,
    obs,
    rownames(counts),
    obsm = list(
      X_umap = cbind(seq_len(n), seq_len(n)),
      spatial = cbind(seq_len(n), rev(seq_len(n)))
    )
  )
  crb <- env$prepare_viewer_allen(data_dir = root)
  obj <- CerebroNexus::readCerebro(crb)
  expect_true(all(c("subclass", "supertype") %in% obj$getGroups()))
  expect_null(obj$meta_data$nUMI)
  expect_equal(tolower(obj$availableProjections()), "umap")
  expect_equal(obj$availableSpatial(), c("s1", "s2"))
  section <- obj$getSpatialData("s1")
  expect_equal(
    as.matrix(section$expression),
    as.matrix(counts[, obs$section == "s1"])
  )
  expect_true(
    "license" %in% obj$getExtraMaterial()$tables$data_provenance$field
  )
})

test_that("demo_write_h5ad writes the encodings anndata needs, in memory and streamed", {
  skip_if_not_installed("rhdf5")
  env <- demos_env()
  root <- withr::local_tempdir()
  counts <- Matrix::Matrix(
    c(1, 0, 2, 0, 3, 1, 0, 4, 2, 0, 1, 5),
    nrow = 3L,
    ncol = 4L,
    sparse = TRUE,
    dimnames = list(c("G1", "G2", "G3"), c("c1", "c2", "c3", "c4"))
  )
  ## One-level categories and no var columns are what anndata failed on
  obs <- data.frame(
    sample = rep("only", 4L),
    cluster = factor(c("A", "B", "A", "B")),
    score = c(0.5, 1, 1.5, 2)
  )
  in_memory <- file.path(root, "memory.h5ad")
  env$demo_write_h5ad(
    in_memory,
    counts,
    colnames(counts),
    obs,
    rownames(counts),
    colors = list(cluster = c(A = "#000000", B = "#FFFFFF"))
  )
  streamed <- file.path(root, "streamed.h5ad")
  env$demo_write_h5ad(
    streamed,
    list(from = in_memory, group = "X", keep = c(1L, 3L)),
    c("c1", "c3"),
    obs[c(1L, 3L), ],
    rownames(counts)
  )

  for (file in c(in_memory, streamed)) {
    listing <- rhdf5::h5ls(file, all = TRUE)
    at <- function(path) {
      listing[paste0(listing$group, "/", listing$name) == path, ]
    }
    for (frame in c("obs", "var")) {
      attrs <- rhdf5::h5readAttributes(file, frame)
      expect_true("column-order" %in% names(attrs), info = file)
    }
    expect_identical(
      as.character(rhdf5::h5readAttributes(file, "obs")[["column-order"]]),
      c("sample", "cluster", "score")
    )
    expect_identical(at("/obs/sample/categories")$rank, 1L, info = file)
    expect_identical(
      as.vector(rhdf5::h5read(file, "obs/sample/categories")),
      "only"
    )
  }
  expect_identical(
    as.vector(rhdf5::h5read(in_memory, "uns/cluster_colors")),
    c("#000000", "#FFFFFF")
  )
  sce <- CerebroNexus::readH5adAsSCE(streamed)
  expect_identical(colnames(sce), c("c1", "c3"))
  expect_equal(
    as.matrix(SummarizedExperiment::assay(sce, 1L)),
    as.matrix(counts[, c(1L, 3L)]),
    ignore_attr = TRUE
  )

  ## The official reader, when a Python with anndata is at hand
  python <- Sys.which("python3")
  has_anndata <- nzchar(python) &&
    identical(
      suppressWarnings(system2(
        python,
        c("-c", shQuote("import anndata")),
        stdout = FALSE,
        stderr = FALSE
      )),
      0L
    )
  skip_if_not(has_anndata, "python3 with anndata not available")
  for (file in c(in_memory, streamed)) {
    out <- system2(
      python,
      c(
        "-c",
        shQuote(paste0(
          "import anndata,sys; a=anndata.read_h5ad(sys.argv[1]); ",
          "print(a.shape[0], a.shape[1], ','.join(a.obs.columns))"
        )),
        shQuote(file)
      ),
      stdout = TRUE,
      stderr = TRUE
    )
    expect_null(attr(out, "status"), info = paste(out, collapse = "\n"))
  }
})

test_that("1m cells are scaled like the sketch before they are projected", {
  skip_if_not_installed("Seurat")
  env <- demos_env()
  sys.source(
    testthat::test_path(
      "..",
      "..",
      "data-raw",
      "external",
      "datasets",
      "mouse_brain_1m.R"
    ),
    envir = env
  )
  set.seed(1)
  counts <- Matrix::rsparsematrix(300L, 200L, 0.2, rand.x = function(k) {
    as.numeric(stats::rpois(k, 3) + 1)
  })
  dimnames(counts) <- list(paste0("G", 1:300), paste0("c", 1:200))
  obj <- Seurat::CreateSeuratObject(counts = counts)
  obj <- Seurat::NormalizeData(obj, verbose = FALSE)
  obj <- Seurat::FindVariableFeatures(obj, nfeatures = 60L, verbose = FALSE)
  obj <- Seurat::ScaleData(obj, verbose = FALSE)
  obj <- Seurat::RunPCA(obj, npcs = 5L, verbose = FALSE)

  model <- env$.m1_sketch_model(obj)
  ## The sketch's own cells land where its PCA put them
  normalised <- env$demo_log_normalize(counts)[model$features, , drop = FALSE]
  expect_equal(
    unname(env$.m1_project(normalised, model)),
    unname(SeuratObject::Embeddings(obj, "pca")),
    tolerance = 1e-6
  )
})

test_that("the breast Visium viewer is found again on the next run", {
  skip_if_not_installed("SpatialExperiment")
  env <- demos_env()
  sys.source(
    testthat::test_path(
      "..",
      "..",
      "data-raw",
      "external",
      "datasets",
      "visium.R"
    ),
    envir = env
  )
  env$demo_ensure_viewer_pack <- function(crb_path, overwrite = FALSE) NULL
  root <- withr::local_tempdir()
  cells <- paste0("c", 1:4)
  counts <- matrix(
    c(1, 0, 2, 3, 0, 1, 1, 1),
    2L,
    4L,
    dimnames = list(c("g1", "g2"), cells)
  )
  spe <- SpatialExperiment::SpatialExperiment(
    assays = list(counts = counts, logcounts = log1p(counts)),
    colData = S4Vectors::DataFrame(
      sample_id = c("s1", "s1", "s2", "s2"),
      cluster = c("a", "b", "a", "b"),
      row.names = cells
    ),
    spatialCoords = cbind(
      pxl_col_in_fullres = c(200, 400, 300, 600),
      pxl_row_in_fullres = c(100, 300, 200, 500)
    )
  )
  builder <- env$demo_builder_dir(env$.visium_folder_id("breast"), root)
  dir.create(builder, recursive = TRUE)
  saveRDS(spe, file.path(builder, "breast_spe.rds"))

  crb <- env$prepare_viewer_visium("breast", data_dir = root)
  expect_identical(basename(crb), "cerebro_breast_spe.crb")
  expect_true(file.exists(crb))
  ## A second run reuses it instead of converting again
  testthat::local_mocked_bindings(
    convertSCEToCerebro = function(...) stop("converted again"),
    .package = "CerebroNexus"
  )
  expect_identical(env$prepare_viewer_visium("breast", data_dir = root), crb)
})

test_that("demo scripts leave the Viewer Pack to one build at the end", {
  root <- testthat::test_path("..", "..", "data-raw", "external")
  files <- c(
    Sys.glob(file.path(root, "datasets", "*.R")),
    file.path(root, "helpers.R")
  )
  testthat::skip_if_not(length(files) > 1L, "repository-only demo scripts")
  ## Every CerebroNexus::convert*ToCerebro() and saveCerebro() call
  found <- list()
  walk <- function(e, file) {
    if (!is.call(e)) {
      return(invisible())
    }
    head <- e[[1L]]
    if (
      is.call(head) &&
        identical(head[[1L]], as.name("::")) &&
        identical(head[[2L]], as.name("CerebroNexus")) &&
        grepl("^(convert.*ToCerebro|saveCerebro)$", as.character(head[[3L]]))
    ) {
      found[[length(found) + 1L]] <<- list(file = basename(file), call = e)
    }
    parts <- as.list(e)[-1L]
    for (i in seq_along(parts)) {
      ## An empty argument, as in x[, 1], is no expression
      if (!identical(parts[[i]], quote(expr = ))) {
        walk(parts[[i]], file)
      }
    }
  }
  for (file in files) {
    for (e in parse(file, keep.source = FALSE)) {
      walk(e, file)
    }
  }
  expect_gt(length(found), 10L)
  for (hit in found) {
    expect_identical(
      hit$call$viewer_binary,
      "never",
      info = paste(hit$file, deparse(hit$call[[1L]]))
    )
  }
})

test_that("Kukanja Viewer drops brain cells from expression and embeddings together", {
  skip_if_not_installed("SingleCellExperiment")
  env <- demos_env()
  sys.source(
    test_path("../../data-raw/external/datasets/kukanja_spatial.R"),
    env
  )
  spec <- env$.kukanja_specs()$eae
  x <- matrix(1:6, 3)
  sce <- SingleCellExperiment::SingleCellExperiment(
    list(X = Matrix::Matrix(t(x), sparse = TRUE)),
    colData = S4Vectors::DataFrame(
      region = c("L", "B", "T"),
      sample_id = letters[1:3]
    ),
    reducedDims = list(UMAP = x, spatial = x, xy_loc = 2 * x)
  )
  spec$numbers <- NULL
  spec$groups <- spec$groups[c("section", "region")]
  S4Vectors::metadata(sce)$group_colors <- list(sample_id = c(a = "#123456"))
  out <- env$.kukanja_viewer_sce(sce, spec)
  expect_equal(out$section, c("a", "c"))
  expect_equal(SingleCellExperiment::reducedDim(out, "spatial")[, 2], -c(8, 12))
  expect_equal(out$nUMI, c(5, 9))
  expect_equal(out$nGene, c(2, 2))
  expect_equal(
    as.matrix(SummarizedExperiment::assay(out)),
    t(log1p(x[c(1, 3), ] / c(5, 9) * 1e4))
  )
  expect_identical(
    S4Vectors::metadata(out)$group_colors$section,
    c(a = "#123456")
  )
  expect_equal(SingleCellExperiment::reducedDimNames(out), c("umap", "spatial"))
})

test_that("CosMx Viewer preserves the field and mirrors the source pixel rows", {
  skip_if_not_installed("SeuratObject", "5.0.0")
  env <- demos_env()
  sys.source(test_path("../../data-raw/external/datasets/cosmx_nsclc.R"), env)
  cells <- c("Lung5_1_3", "Lung5_2_3")
  obj <- SeuratObject::CreateSeuratObject(Matrix::Matrix(
    1:4,
    2,
    sparse = TRUE,
    dimnames = list(c("a", "b"), cells)
  ))
  obj$sample <- "Lung5"
  obj[["lung"]] <- SeuratObject::CreateFOV(
    data.frame(cell = cells, x = 1:2, y = 3:4),
    type = "centroids",
    assay = "RNA"
  )
  out <- env$.cosmx_viewer_object(obj)
  expect_equal(unname(out$fov), rep("Lung5_F03", 2))
  expect_equal(SeuratObject::GetTissueCoordinates(out[["lung"]])$y, -(3:4))
})

test_that("Slide-tags joins only matching nuclei and uses assayed denominators", {
  env <- demos_env()
  sys.source(
    testthat::test_path(
      "..",
      "..",
      "data-raw",
      "external",
      "datasets",
      "slide_tags_melanoma.R"
    ),
    envir = env
  )
  expect_equal(env$.st_order(c("a", "b"), c("b", "a")), 2:1)
  expect_error(env$.st_order("a", c("a", "a")), "duplicate")
  expect_error(env$.st_order("a", "b"), "mismatch")
  tcr <- data.frame(
    lobe = rep(c("Tumour 1", "Tumour 2"), each = 4),
    alpha = rep(c(env$.st_alpha, NA, "other", "other"), 2),
    beta = c(
      env$.st_beta,
      "other",
      NA,
      "other",
      env$.st_beta,
      env$.st_beta,
      NA,
      "other"
    )
  )
  out <- env$.st_enrichment(tcr)
  expect_equal(out$n1, c(3, 2))
  expect_equal(out$n2, c(3, 2))
  expect_equal(out$hit1, c(1, 1))
  expect_equal(out$hit2, c(2, 1))
})
