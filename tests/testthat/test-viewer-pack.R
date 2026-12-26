viewer_pack_fixture <- function(
  path,
  n = 3L,
  immune = FALSE,
  trajectory = FALSE,
  trajectory_match = FALSE,
  spatial = FALSE,
  groups = FALSE
) {
  object <- Cerebro$new()
  cells <- sprintf("cell-%03d", seq_len(n))
  object$setMetaData(data.frame(
    cell_barcode = cells,
    group = factor(rep(c("A", "B"), length.out = n)),
    score = seq_len(n) / 10,
    nUMI = seq_len(n) * 10,
    nGene = seq_len(n) * 2,
    stringsAsFactors = FALSE
  ))
  if (isTRUE(groups)) {
    object$addGroup("group", c("A", "B"))
  }
  object$addProjection(
    "umap",
    data.frame(
      x = seq_len(n),
      y = -seq_len(n),
      row.names = cells
    )
  )
  if (isTRUE(immune)) {
    object$addImmuneRepertoire(list(
      sample_1 = data.frame(
        barcode = cells,
        CTgene = rep("TRBV1.TRBJ1", n),
        CTaa = rep("CASSQ", n),
        CTnt = rep("TGTGCC", n),
        CTstrict = rep("TRBV1.TRBJ1;CASSQ", n),
        stringsAsFactors = FALSE
      )
    ))
  }
  if (isTRUE(trajectory)) {
    selected <- if (isTRUE(trajectory_match)) cells[-1L] else cells[c(2L, n)]
    selected_index <- match(selected, cells)
    object$addTrajectory(
      "monocle2",
      "subset",
      list(
        meta = data.frame(
          DR_1 = if (isTRUE(trajectory_match)) {
            selected_index
          } else {
            c(1, 2)
          },
          DR_2 = if (isTRUE(trajectory_match)) {
            -selected_index
          } else {
            c(3, 4)
          },
          pseudotime = seq(0, 1, length.out = length(selected)),
          state = rep(c("1", "2"), length.out = length(selected)),
          row.names = selected
        ),
        edges = data.frame(
          source_dim_1 = 1,
          source_dim_2 = 3,
          target_dim_1 = 2,
          target_dim_2 = 4
        )
      )
    )
  }
  if (isTRUE(spatial)) {
    selected <- cells[c(3L, 1L)]
    object$addSpatialData(
      "slice",
      list(
        coordinates = data.frame(
          x = c(30, 10),
          y = c(3, 1),
          row.names = selected
        ),
        expression = matrix(
          numeric(),
          nrow = 0L,
          ncol = length(selected),
          dimnames = list(character(), selected)
        ),
        histology_images = list()
      )
    )
  }
  saveCerebro(object, path, codec = "rds")
  path
}

test_that("packed projections and first frames align shuffled cell identities", {
  root <- tempfile("pack-order-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  crb <- viewer_pack_fixture(file.path(root, "data.crb"))
  object <- readCerebro(crb)
  expected <- object$projections$umap
  object$projections$umap <- expected[3:1, , drop = FALSE]
  saveCerebro(object, crb, codec = "rds")
  pack <- buildViewerPack(crb, viewer_binary = "always")
  expect_true(validateViewerPack(crb)$valid)
  actual <- matrix(
    readBin(
      file.path(pack, "projections/001.bin"),
      numeric(),
      n = 6,
      size = 4,
      endian = "little"
    ),
    ncol = 2,
    byrow = TRUE
  )
  expect_equal(unname(actual), unname(as.matrix(expected)))
  scope <- viewer_runtime_env()
  scope$data_set <- function() NULL
  scope$getProjection <- function(name) object$projections[[name]]
  scope$getMetaData <- function() object$getMetaData()
  expect_identical(
    scope$viewerProjectionFirstFrameCoordinates("umap"),
    expected
  )
  for (ids in list(NULL, c("x", "y", "z"), c("1", "1", "3"))) {
    bad <- as.matrix(expected)
    rownames(bad) <- ids
    object$projections$umap <- bad
    saveCerebro(object, crb, codec = "rds")
    expect_error(
      buildViewerPack(crb, viewer_binary = "always", overwrite = TRUE),
      "cell identities"
    )
    expect_error(
      scope$viewerProjectionFirstFrameCoordinates("umap"),
      "cell identities"
    )
  }
})

test_that("Viewer Pack gating is dataset-level", {
  root <- tempfile("viewer-pack-gating-")
  dir.create(root)
  crb <- viewer_pack_fixture(file.path(root, "dataset.crb"), n = 3L)

  expect_null(buildViewerPack(
    crb,
    viewer_binary = "auto",
    viewer_binary_threshold = 4L
  ))
  expect_false(dir.exists(file.path(root, "dataset.viewer")))
  expect_null(buildViewerPack(
    crb,
    viewer_binary = "never",
    viewer_binary_threshold = 1L
  ))

  pack <- buildViewerPack(
    crb,
    viewer_binary = "auto",
    viewer_binary_threshold = 3L
  )
  expect_identical(
    normalizePath(pack, winslash = "/", mustWork = FALSE),
    normalizePath(
      file.path(root, "dataset.viewer"),
      winslash = "/",
      mustWork = FALSE
    )
  )
  expect_true(validateViewerPack(crb, pack)$valid)

  unlink(pack, recursive = TRUE)
  expect_identical(
    normalizePath(
      buildViewerPack(
        crb,
        viewer_binary = "always",
        viewer_binary_threshold = 999L
      ),
      winslash = "/",
      mustWork = FALSE
    ),
    normalizePath(pack, winslash = "/", mustWork = FALSE)
  )
})

test_that("Viewer Pack stores canonical trajectory row indexes", {
  root <- tempfile("viewer-pack-trajectory-")
  dir.create(root)
  crb <- viewer_pack_fixture(
    file.path(root, "dataset.crb"),
    n = 4L,
    trajectory = TRUE
  )
  buildViewerPack(crb, viewer_binary = "always")
  object <- readCerebro(crb)
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  descriptor <- runtime$viewerPackOpen(crb)

  expect_identical(
    runtime$viewerPackTrajectoryIndex(descriptor, "monocle2", "subset"),
    c(2L, 4L)
  )
  expect_false(exists(
    "common/cell_order.qs2",
    envir = descriptor$cache,
    inherits = FALSE
  ))
  meta <- object$getTrajectory("monocle2", "subset")$meta
  runtime$viewerPackDropTrajectoryNames(descriptor, object)
  compact <- object$getTrajectory("monocle2", "subset")$meta
  expect_false(is.character(attr(compact, "row.names")))
  expect_identical(unname(as.list(compact)), unname(as.list(meta)))

  ## A thin CRB that stores the rows by cell index: the Pack's index is the
  ## same, so the trajectory is used without reading the cell names for it.
  indexed_meta <- function(index) {
    stored <- meta
    attr(stored, "row.names") <- index
    attr(stored, "cerebro_cell_index_rownames") <- TRUE
    stored
  }
  indexed <- readCerebro(crb)
  indexed$trajectories$monocle2$subset$meta <- indexed_meta(c(2L, 4L))
  runtime$viewerPackDropTrajectoryNames(descriptor, indexed)
  expect_identical(indexed$getTrajectory("monocle2", "subset")$meta, compact)
  ## rows the Pack does not have stay as the CRB stores them
  other <- readCerebro(crb)
  other$trajectories$monocle2$subset$meta <- indexed_meta(c(1L, 4L))
  runtime$viewerPackDropTrajectoryNames(descriptor, other)
  expect_identical(
    other$trajectories$monocle2$subset$meta,
    indexed_meta(c(1L, 4L))
  )

  frame <- runtime$viewerPackTrajectoryFrame(
    descriptor,
    "monocle2",
    "subset"
  )
  expect_identical(frame$cells, 2L)
  expect_identical(frame$state_dtype, "uint8")
  geometry <- readBin(
    file.path(descriptor$path, frame$geometry_path),
    what = numeric(),
    n = 4L,
    size = 4L,
    endian = "little"
  )
  expect_equal(geometry, c(1, 3, 2, 4))
  state_codes <- readBin(
    file.path(descriptor$path, frame$state_codes_path),
    what = integer(),
    n = 2L,
    size = 1L,
    signed = FALSE,
    endian = "little"
  )
  expect_identical(state_codes, c(0L, 1L))
  expect_identical(
    runtime$viewerPackTrajectoryEdges(descriptor, "monocle2", "subset"),
    data.frame(
      source_dim_1 = 1,
      source_dim_2 = 3,
      target_dim_1 = 2,
      target_dim_2 = 4
    )
  )
  expect_identical(
    as.character(jsonlite::read_json(
      file.path(descriptor$path, frame$state_dictionary_path),
      simplifyVector = TRUE
    )),
    c("1", "2")
  )
})

test_that("Viewer Pack links exact trajectory geometry to canonical projection", {
  root <- tempfile("viewer-pack-trajectory-canonical-")
  dir.create(root)
  crb <- viewer_pack_fixture(
    file.path(root, "dataset.crb"),
    n = 5L,
    trajectory = TRUE,
    trajectory_match = TRUE
  )
  buildViewerPack(crb, viewer_binary = "always")
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  descriptor <- runtime$viewerPackOpen(crb)
  frame <- runtime$viewerPackTrajectoryFrame(
    descriptor,
    "monocle2",
    "subset"
  )

  expect_identical(frame$geometry_kind, "canonical_projection")
  expect_identical(frame$projection_name, "umap")
  expect_identical(frame$subset_kind, "exclude_uint32")
  expect_false(file.exists(file.path(
    descriptor$path,
    "trajectory/001.geometry.bin"
  )))
  excluded <- readBin(
    file.path(descriptor$path, frame$subset_path),
    what = integer(),
    n = 1L,
    size = 4L,
    endian = "little"
  )
  expect_identical(excluded, 0L)
})

test_that("validated Viewer Pack descriptors are reused with session-local caches", {
  root <- tempfile("viewer-pack-descriptor-cache-")
  dir.create(root)
  crb <- viewer_pack_fixture(file.path(root, "dataset.crb"), n = 4L)
  pack_path <- buildViewerPack(crb, viewer_binary = "always")
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  cache <- new.env(parent = emptyenv())

  first <- runtime$viewerPackOpenCached(crb, cache)
  assign("session-value", TRUE, envir = first$cache)
  second <- runtime$viewerPackOpenCached(crb, cache)

  expect_identical(second$manifest, first$manifest)
  expect_false(identical(second$cache, first$cache))
  expect_false(exists("session-value", envir = second$cache, inherits = FALSE))

  manifest <- file.path(pack_path, "manifest.json")
  writeLines("{invalid", manifest, useBytes = TRUE)
  expect_null(runtime$viewerPackOpenCached(crb, cache))
})

test_that("Viewer Pack assets are hashed once per file version", {
  root <- tempfile("viewer-pack-md5-cache-")
  dir.create(root)
  crb <- viewer_pack_fixture(
    file.path(root, "dataset.crb"),
    n = 4L,
    trajectory = TRUE
  )
  buildViewerPack(crb, viewer_binary = "always")
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  hashed <- 0L
  md5sum <- tools::md5sum
  testthat::local_mocked_bindings(
    md5sum = function(files) {
      hashed <<- hashed + length(files)
      md5sum(files)
    },
    .package = "tools"
  )
  path <- file.path("trajectory", "cell_index.qs2")
  for (session in 1:2) {
    descriptor <- runtime$viewerPackOpen(crb)
    expect_false(is.null(runtime$viewerPackReadAsset(descriptor, path)))
  }
  ## The CRB itself (once per open) and the asset once.
  expect_identical(hashed, 3L)
})

test_that("Viewer Pack stores canonical spatial row indexes", {
  root <- tempfile("viewer-pack-spatial-")
  dir.create(root)
  crb <- viewer_pack_fixture(
    file.path(root, "dataset.crb"),
    n = 4L,
    spatial = TRUE
  )
  buildViewerPack(crb, viewer_binary = "always")
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  descriptor <- runtime$viewerPackOpen(crb)

  expect_identical(
    runtime$viewerPackSpatialIndex(descriptor, "slice"),
    c(3L, 1L)
  )
  ## The Pack's builder recorded the size that suits the section; the Viewer
  ## reads it back when the section has coordinates to size from.
  frames <- descriptor$manifest$spatial_frames
  expect_true("point_size" %in% names(frames))
  expect_true(is.numeric(frames$point_size))

  ## A thin CRB that stores the cells of the section as metadata rows: the
  ## Pack names them, and the object's getter has nothing left to restore.
  object <- readCerebro(crb)
  named <- object$getSpatialData("slice")$coordinates
  indexed <- named
  attr(indexed, "row.names") <- c(3L, 1L)
  attr(indexed, "cerebro_cell_index_rownames") <- TRUE
  object$spatial$slice$coordinates <- indexed
  names_pack <- runtime$viewerPackOpen(crb)
  expect_true(runtime$viewerPackRestoreSpatialNames(
    names_pack,
    object,
    "slice"
  ))
  expect_identical(object$spatial$slice$coordinates, named)
  expect_identical(object$getSpatialData("slice")$coordinates, named)
  ## nothing to name, no such section, no Pack
  expect_false(runtime$viewerPackRestoreSpatialNames(
    names_pack,
    object,
    "slice"
  ))
  expect_false(runtime$viewerPackRestoreSpatialNames(
    names_pack,
    object,
    "none"
  ))
  object$spatial$slice$coordinates <- indexed
  expect_false(runtime$viewerPackRestoreSpatialNames(NULL, object, "slice"))
  expect_identical(object$spatial$slice$coordinates, indexed)
  ## rows the Pack has no cell for are left to the getter, which refuses them
  outside <- indexed
  attr(outside, "row.names") <- c(3L, 9L)
  object$spatial$slice$coordinates <- outside
  expect_false(runtime$viewerPackRestoreSpatialNames(
    names_pack,
    object,
    "slice"
  ))
  expect_error(object$getSpatialData("slice"), "invalid spatial cell index")

  ## The object the sessions of the process are cloned from is named with the
  ## session's, so that a later session reads no cell names for the section.
  prototype <- readCerebro(crb)
  prototype$spatial$slice$coordinates <- indexed
  session_object <- prototype$clone()
  attr(session_object, "cerebro_dataset_path") <- crb
  runtime$.crb_process_cache <- new.env(parent = emptyenv())
  assign(
    normalizePath(crb, winslash = "/", mustWork = FALSE),
    list(object = prototype),
    envir = runtime$.crb_process_cache
  )
  expect_true(runtime$viewerPackRestoreSpatialNames(
    names_pack,
    session_object,
    "slice"
  ))
  expect_identical(session_object$spatial$slice$coordinates, named)
  expect_identical(prototype$spatial$slice$coordinates, named)

  frame <- runtime$viewerPackSpatialFrame(descriptor, "slice")
  expect_identical(frame$cells, 2L)
  expect_identical(frame$dimensions, 2L)
  geometry <- readBin(
    file.path(descriptor$path, frame$geometry_path),
    what = numeric(),
    n = 4L,
    size = 4L,
    endian = "little"
  )
  expect_equal(geometry, c(30, 3, 10, 1))
  expect_false(exists(
    "common/cell_order.qs2",
    envir = descriptor$cache,
    inherits = FALSE
  ))
})

test_that("Viewer Pack stores compact group metric frames", {
  root <- tempfile("viewer-pack-groups-")
  dir.create(root)
  crb <- viewer_pack_fixture(
    file.path(root, "dataset.crb"),
    n = 10000L,
    groups = TRUE
  )
  buildViewerPack(crb, viewer_binary = "always")
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  descriptor <- runtime$viewerPackOpen(crb)

  packed <- runtime$viewerPackGroupMetric(descriptor, "group", "nUMI")
  expect_named(packed, c("group", "nUMI"))
  expect_identical(nrow(packed), 8192L)
  expect_identical(levels(packed$group), c("A", "B"))
  expect_true("groups" %in% descriptor$manifest$modules)
  expect_null(runtime$viewerPackGroupMetric(descriptor, "group", "missing"))
})

test_that("saveCerebro forwards dataset-level Viewer Pack policy", {
  root <- tempfile("viewer-pack-save-")
  dir.create(root)
  object <- Cerebro$new()
  cells <- sprintf("cell-%03d", 1:3)
  object$setMetaData(data.frame(
    cell_barcode = cells,
    group = c("A", "A", "B"),
    stringsAsFactors = FALSE
  ))
  object$addProjection(
    "umap",
    data.frame(x = 1:3, y = 3:1, row.names = cells)
  )
  crb <- file.path(root, "dataset.crb")

  saveCerebro(
    object,
    crb,
    codec = "rds",
    viewer_binary_threshold = 3L
  )

  expect_true(validateViewerPack(crb)$valid)
})

test_that("Viewer Pack manifest validates canonical identity and assets", {
  skip_if_not_installed("igraph")
  skip_if_not_installed("stringdist")
  root <- tempfile("viewer-pack-manifest-")
  dir.create(root)
  crb <- viewer_pack_fixture(
    file.path(root, "dataset.crb"),
    n = 4L,
    immune = TRUE
  )
  pack <- buildViewerPack(crb, viewer_binary = "always")
  manifest <- jsonlite::read_json(
    file.path(pack, "manifest.json"),
    simplifyVector = TRUE
  )

  expect_identical(manifest$schema_version, 1L)
  expect_identical(manifest$n_cells, 4L)
  expect_match(manifest$dataset_fingerprint, "^md5-crb-v1:[0-9a-f]{32}$")
  expect_match(
    manifest$cell_order_fingerprint,
    "^md5-cell-order-v1:[0-9a-f]{32}$"
  )
  expect_true(all(
    c(
      "common",
      "projections",
      "metadata",
      "immune",
      "hla_tcr"
    ) %in%
      manifest$modules
  ))
  expect_identical(manifest$immune_receptors, "TCR")
  expect_identical(
    unlist(manifest$capabilities, use.names = TRUE),
    c(
      marker_genes = FALSE,
      most_expressed_genes = FALSE,
      enriched_pathways = FALSE,
      extra_material = FALSE,
      trajectory = FALSE,
      spatial = FALSE,
      trekker = FALSE
    )
  )
  expect_true(length(manifest$assets) >= 4L)
  expect_true(all(file.exists(file.path(pack, manifest$assets$path))))
  expect_true(all(manifest$assets$bytes > 0))
  expect_true(all(grepl("^[0-9a-f]{32}$", manifest$assets$checksum)))
  expect_true(validateViewerPack(crb, pack, full = TRUE)$valid)
})

test_that("Viewer Pack rejects corruption and preserves the CRB fallback", {
  root <- tempfile("viewer-pack-corrupt-")
  dir.create(root)
  crb <- viewer_pack_fixture(file.path(root, "dataset.crb"), n = 3L)
  pack <- buildViewerPack(crb, viewer_binary = "always")
  manifest <- jsonlite::read_json(
    file.path(pack, "manifest.json"),
    simplifyVector = TRUE
  )
  asset <- file.path(pack, manifest$assets$path[[1L]])
  writeBin(as.raw(1:3), asset)

  checked <- validateViewerPack(crb, pack, full = TRUE)
  expect_false(checked$valid)
  expect_match(checked$reason, "checksum|size")
  expect_null(readViewerPack(crb, pack))

  expect_error(
    buildViewerPack(crb, viewer_binary = "always"),
    "already exists"
  )
  rebuilt <- buildViewerPack(
    crb,
    viewer_binary = "always",
    overwrite = TRUE
  )
  expect_true(validateViewerPack(crb, rebuilt, full = TRUE)$valid)
})

test_that("Viewer Pack HLA first frame reads version 3 by its own path, else version 2", {
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  pack <- function(frames) {
    cache <- list2env(frames)
    list(
      cache = cache,
      manifest = list(assets = data.frame(path = names(frames)))
    )
  }
  v2 <- list(version = 2L, segments = data.frame(a = 1L))
  v3 <- list(version = 3L)
  old <- pack(list("hla_tcr/TRB.first.qs2" = v2))
  expect_identical(runtime$viewerPackHlaFirstFrame(old, "TRB"), v2)
  expect_identical(
    runtime$viewerPackHlaFirstFramePath(old, "TRB"),
    "hla_tcr/TRB.first.qs2"
  )
  new <- pack(list("hla_tcr/TRB.first.v3.qs2" = v3))
  expect_identical(runtime$viewerPackHlaFirstFrame(new, "TRB"), v3)
  ## A version-3 frame under the old path is never taken as version 2.
  expect_null(runtime$viewerPackHlaFirstFrame(
    pack(list("hla_tcr/TRB.first.qs2" = v3)),
    "TRB"
  ))
  expect_null(runtime$viewerPackHlaFirstFramePath(pack(list()), "TRB"))
})

test_that("Viewer Pack runtime loads HLA assets with exact fallback", {
  skip_if_not_installed("igraph")
  skip_if_not_installed("stringdist")
  root <- tempfile("viewer-pack-runtime-")
  dir.create(root)
  crb <- viewer_pack_fixture(
    file.path(root, "dataset.crb"),
    n = 4L,
    immune = TRUE
  )
  pack <- buildViewerPack(crb, viewer_binary = "always")
  object <- readCerebro(crb)
  runtime <- new.env(parent = globalenv())
  sys.source(
    viewer_test_path("core", "viewer_pack.R"),
    envir = runtime
  )

  descriptor <- runtime$viewerPackOpen(crb)
  expect_type(descriptor, "list")
  expect_false(exists(
    ".cell_order_valid",
    envir = descriptor$cache,
    inherits = FALSE
  ))
  expected_annotated <- hla_annotate_ir_metadata(
    object$getImmuneRepertoire(),
    object$getMetaData()
  )
  expected_segments <- hla_parse_ir_segments(expected_annotated, "TRB")
  expected_segments$cell_index <- match(
    as.character(expected_segments$barcode),
    object$getMetaData()$cell_barcode
  )
  expected_segments <- expected_segments[setdiff(
    names(expected_segments),
    c("CTgene", "CTnt", "CTaa", "CTstrict", "clone_vjc")
  )]
  expect_identical(
    runtime$viewerPackHlaSegments(descriptor, "TRB"),
    expected_segments
  )
  first_frame <- runtime$viewerPackHlaFirstFrame(descriptor, "TRB")
  ## Version 3: the segments are in a file of their own, read when needed.
  expect_identical(first_frame$version, 3L)
  ## Under a path of its own: a Viewer of format revision 1 reads
  ## <chain>.first.qs2 as version 2 and would take NULL segments from it.
  paths <- as.character(descriptor$manifest$assets$path)
  expect_true("hla_tcr/TRB.first.v3.qs2" %in% paths)
  expect_false(any(
    c("hla_tcr/TRA.first.qs2", "hla_tcr/TRB.first.qs2") %in% paths
  ))
  expect_identical(
    runtime$viewerPackHlaFirstFramePath(descriptor, "TRB"),
    "hla_tcr/TRB.first.v3.qs2"
  )
  expect_identical(first_frame$filter_groups, "sample")
  expect_identical(first_frame$filter_levels$sample, "sample_1")
  expect_identical(first_frame$initial_samples, "sample_1")
  expect_null(first_frame$segments)
  expect_false(exists(
    "hla_tcr/TRB.first.segments.qs2",
    envir = descriptor$cache,
    inherits = FALSE
  ))
  expect_identical(
    runtime$viewerPackHlaFirstSegments(descriptor, "TRB")$sample,
    rep("sample_1", 4L)
  )
  expect_false(first_frame$by_v)
  expect_identical(first_frame$node_meta_cols, "sample")
  expect_null(first_frame$lineage_col)
  expect_s3_class(first_frame$graph_raw, "igraph")
  expect_identical(first_frame$default_min_nodes, 2L)
  expect_true(
    is.null(first_frame$graph_snapshot) || is.list(first_frame$graph_snapshot)
  )
  if (!is.null(first_frame$graph_snapshot)) {
    expect_identical(first_frame$graph_snapshot$version, 1L)
    expect_type(first_frame$graph_snapshot$vertex_attrs, "list")
    expect_equal(ncol(first_frame$graph_snapshot$edges), 2L)
  }
  expect_false(exists(
    ".cell_order_valid",
    envir = descriptor$cache,
    inherits = FALSE
  ))
  expect_false(exists(
    "common/cell_order.qs2",
    envir = descriptor$cache,
    inherits = FALSE
  ))
  expect_identical(
    runtime$viewerPackCellBarcodes(descriptor),
    sprintf("cell-%03d", 1:4)
  )

  immune <- runtime$viewerPackImmuneIndex(descriptor, "TCR")
  expect_identical(immune$cell_index, 1:4)
  expect_identical(immune$clone, rep("TRBV1.TRBJ1", 4L))
  expect_identical(immune$ctaa, rep("CASSQ", 4L))
  expect_identical(immune$expansion, rep(2L, 4L))

  manifest <- jsonlite::read_json(
    file.path(pack, "manifest.json"),
    simplifyVector = TRUE
  )
  first_path <- manifest$assets$path[
    grepl("hla_tcr/TRB[.]first[.]v3[.]qs2$", manifest$assets$path)
  ]
  expect_length(first_path, 1L)
  writeBin(as.raw(1:3), file.path(pack, first_path))
  expect_null(runtime$viewerPackHlaFirstFrame(
    runtime$viewerPackOpen(crb),
    "TRB"
  ))

  trb <- manifest$assets$path[grepl("hla_tcr/TRB[.]qs2$", manifest$assets$path)]
  writeBin(as.raw(1:3), file.path(pack, trb))
  expect_null(runtime$viewerPackHlaSegments(
    runtime$viewerPackOpen(crb),
    "TRB"
  ))
})

test_that("Viewer Pack runtime fails closed on incompatible identity", {
  root <- tempfile("viewer-pack-identity-")
  dir.create(root)
  crb <- viewer_pack_fixture(file.path(root, "dataset.crb"), n = 3L)
  pack <- buildViewerPack(crb, viewer_binary = "always")
  runtime <- new.env(parent = globalenv())
  sys.source(
    viewer_test_path("core", "viewer_pack.R"),
    envir = runtime
  )
  manifest_path <- file.path(pack, "manifest.json")
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)

  manifest$schema_version <- 999L
  jsonlite::write_json(
    manifest,
    manifest_path,
    auto_unbox = TRUE,
    dataframe = "rows"
  )
  expect_null(runtime$viewerPackOpen(crb))

  manifest$schema_version <- 1L
  manifest$dataset_fingerprint <- "md5-crb-v1:00000000000000000000000000000000"
  jsonlite::write_json(
    manifest,
    manifest_path,
    auto_unbox = TRUE,
    dataframe = "rows"
  )
  expect_null(runtime$viewerPackOpen(crb))
})

test_that("a pack of another schema is invalid and is rebuilt over", {
  root <- tempfile("viewer-pack-schema-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  crb <- viewer_pack_fixture(file.path(root, "dataset.crb"), n = 3L)
  pack <- buildViewerPack(crb, viewer_binary = "always")
  manifest_path <- file.path(pack, "manifest.json")
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE)
  expect_false(any(
    c("projection_identity_version", "violin_summary_version") %in%
      names(manifest)
  ))
  manifest$schema_version <- 0L
  jsonlite::write_json(
    manifest,
    manifest_path,
    auto_unbox = TRUE,
    dataframe = "rows"
  )
  result <- validateViewerPack(crb)
  expect_false(result$valid)
  expect_match(result$reason, "schema")
  expect_null(readViewerPack(crb))
  expect_error(buildViewerPack(crb, viewer_binary = "always"), "already exists")
  buildViewerPack(crb, viewer_binary = "always", overwrite = TRUE)
  expect_true(validateViewerPack(crb)$valid)
})

test_that("Viewer Packs open from the CRB file alone", {
  root <- tempfile("viewer-pack-runtime-")
  dir.create(root)
  crb <- viewer_pack_fixture(file.path(root, "dataset.crb"), n = 4L)
  buildViewerPack(crb, viewer_binary = "always")
  runtime <- new.env(parent = globalenv())
  sys.source(
    viewer_test_path("core", "viewer_pack.R"),
    envir = runtime
  )

  descriptor <- runtime$viewerPackOpen(crb)

  expect_type(descriptor, "list")
  expect_true(isTRUE(descriptor$canonical_order))
  expect_identical(descriptor$cell_count, 4L)
  expect_null(descriptor$cells)
  expect_identical(
    runtime$viewerPackCellBarcodes(descriptor),
    sprintf("cell-%03d", 1:4)
  )
})

test_that("Viewer Pack IR indexes first-frame coordinates without barcodes", {
  root <- tempfile("viewer-pack-ir-first-frame-")
  dir.create(root)
  crb <- viewer_pack_fixture(
    file.path(root, "dataset.crb"),
    n = 4L,
    immune = TRUE
  )
  buildViewerPack(crb, viewer_binary = "always")
  object <- readCerebro(crb)
  coordinates <- unname(object$getProjection("umap"))

  runtime <- new.env(parent = globalenv())
  sys.source(
    viewer_test_path("core", "viewer_pack.R"),
    envir = runtime
  )
  descriptor <- runtime$viewerPackOpen(crb)
  expect_null(descriptor$cells)
  expect_true(exists(
    "viewerPackCellBarcodes",
    envir = runtime,
    inherits = FALSE
  ))

  projection_calls <- 0L
  scope <- new.env(parent = globalenv())
  ## Shared runtime helpers such as viewerMemoOne(); the mocks below win.
  viewer_runtime_env(scope)
  scope$reactive <- function(x) function() eval(substitute(x))
  scope$reactiveVal <- function(...) function(...) NULL
  scope$req <- function(...) invisible(NULL)
  scope$observeEvent <- function(...) invisible(NULL)
  scope$observe <- function(...) invisible(NULL)
  scope$`%||%` <- function(a, b) if (is.null(a)) b else a
  scope$getImmuneRepertoire <- function(...) NULL
  scope$getImmuneRepertoireSummary <- function(...) list(available = TRUE)
  scope$getMetaData <- function(...) stop("barcode hydration was forced")
  scope$availableProjections <- function(...) "umap"
  scope$getProjection <- function(...) {
    projection_calls <<- projection_calls + 1L
    stop("full projection hydration was forced")
  }
  scope$viewerProjectionFirstFrameCoordinates <- function(name) coordinates
  scope$viewerPackCurrent <- function() descriptor
  scope$viewerPackImmuneEncoded <- runtime$viewerPackImmuneEncoded
  scope$data_set <- function() list()
  scope$input <- list()
  scope$session <- list()
  sys.source(
    viewer_test_path("clone_contract.R"),
    envir = scope,
    keep.source = FALSE
  )
  sys.source(
    viewer_test_path("immune_repertoire", "encode.R"),
    envir = scope,
    keep.source = FALSE
  )
  sys.source(
    viewer_test_path("immune_repertoire", "param_spec.R"),
    envir = scope,
    keep.source = FALSE
  )
  sys.source(
    viewer_test_path("immune_repertoire", "data.R"),
    envir = scope,
    keep.source = FALSE
  )

  out <- scope$ir_clonal_umap_data(
    "umap",
    "TCR",
    show_all = FALSE
  )

  expect_identical(projection_calls, 0L)
  expect_equal(out$x, coordinates[, 1L])
  expect_equal(out$y, coordinates[, 2L])
  expect_identical(out$cell_index, 1:4)
  expect_true(all(!is.na(out$expansion)))
  expect_false("barcode" %in% names(out))
  if (exists("viewerPackCellBarcodes", envir = runtime, inherits = FALSE)) {
    expect_identical(
      runtime$viewerPackCellBarcodes(descriptor, out$cell_index),
      sprintf("cell-%03d", 1:4)
    )
  }

  ## While another process encodes the repertoire (a Pack built before the
  ## encoding), the CTgene map is drawn from the Pack's receptor index alike.
  everyone <- scope$ir_clonal_umap_data(
    "umap",
    "TCR",
    show_all = TRUE,
    split_output = TRUE
  )
  scope$viewerPackImmuneIndex <- runtime$viewerPackImmuneIndex
  scope$ir_encoded <- function() {
    shiny::validate(shiny::need(FALSE, "Encoding the immune repertoire."))
  }
  expect_identical(
    scope$ir_clonal_umap_data("umap", "TCR", show_all = FALSE),
    out
  )
  expect_identical(
    scope$ir_clonal_umap_data(
      "umap",
      "TCR",
      show_all = TRUE,
      split_output = TRUE
    ),
    everyone
  )
  ## other clone columns wait for the encoding
  expect_error(
    scope$ir_clonal_umap_data("umap", "TCR", cloneCall = "aa"),
    class = "validation"
  )
})

test_that("packed violin summaries survive serialization without altering statistics", {
  root <- tempfile("pack-violin-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  crb <- viewer_pack_fixture(
    file.path(root, "data.crb"),
    n = 10000L,
    groups = TRUE
  )
  object <- readCerebro(crb)
  object$meta_data$nUMI <- rep(1:10, 1000)
  object$meta_data$nUMI[10000] <- 1e9
  saveCerebro(object, crb, codec = "rds")
  buildViewerPack(crb, viewer_binary = "always")
  scope <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), scope)
  pack <- scope$viewerPackOpen(crb)
  value <- scope$viewerPackGroupMetric(pack, "group", "nUMI")
  expected <- CerebroNexus:::.viewerPackCompactViolinData(
    object$getMetaData(),
    "group",
    "nUMI"
  )
  expect_identical(value, expected)
  expect_null(scope$viewerPackGroupMetric(NULL, "group", "nUMI"))
})

test_that("a Pack without this release's immune encoding is outdated", {
  current <- .viewerPackImmuneEncoder()$IR_ENCODING_VERSION
  expect_false(.viewerPackImmuneOutdated(list(immune_receptors = character())))
  expect_false(.viewerPackImmuneOutdated(list(
    immune_receptors = "TCR",
    immune_encoding = current
  )))
  ## Built before the encoding (no entry), or with another version.
  expect_true(.viewerPackImmuneOutdated(list(immune_receptors = "TCR")))
  expect_true(.viewerPackImmuneOutdated(list(
    immune_receptors = "TCR",
    immune_encoding = current + 1L
  )))
  ## No repertoire, nothing to encode.
  expect_false(.viewerPackImmuneOutdated(list(
    immune_receptors = list(),
    immune_encoding = 0L
  )))
})

test_that("a Viewer Pack beside a thin H5 CRB is checked through its recorded cell hash", {
  skip_if_not_installed("qs2")
  root <- withr::local_tempdir()
  cells <- h5_cells()
  counts <- h5_counts(cells)
  viewer_h5_matrix(counts, file.path(root, "expression.h5"))
  object <- Cerebro$new()
  object$setExpressionBackend("h5", "expression.h5")
  object$meta_data <- data.frame(
    cell_barcode = cells,
    sample = c("a", "a", "b", "b"),
    nUMI = as.double(colSums(counts)),
    nGene = as.double(colSums(counts > 0)),
    stringsAsFactors = FALSE
  )
  object$projections <- list(
    umap = data.frame(
      UMAP_1 = seq_along(cells),
      UMAP_2 = rev(seq_along(cells)),
      row.names = cells
    )
  )
  crb <- file.path(root, "thin.crb")
  saveCerebro(object, crb)
  pack <- buildViewerPack(crb, viewer_binary = "always")
  manifest <- jsonlite::read_json(
    file.path(pack, "manifest.json"),
    simplifyVector = TRUE
  )
  payload <- .readCerebroPayload(crb)

  expect_true(.viewerPackMatchesThinCrb(crb, pack, manifest, payload))
  expect_true(.validateViewerPack(crb, pack, TRUE, payload)$valid)
  expect_true(.bundleViewerPackValid(crb, payload))

  ## An embedded CRB has no recorded hash, so it is read again and still valid.
  embedded <- viewer_pack_fixture(file.path(root, "embedded.crb"), n = 3L)
  embedded_pack <- buildViewerPack(embedded, viewer_binary = "always")
  expect_true(.bundleViewerPackValid(embedded, .readCerebroPayload(embedded)))

  ## A pack whose cell order differs from the CRB's cells is rejected.
  qs2::qs_save(rev(cells), file.path(pack, "common", "cell_order.qs2"))
  expect_false(.viewerPackMatchesThinCrb(crb, pack, manifest, payload))
  expect_false(.bundleViewerPackValid(crb, payload))
})

test_that("a Viewer Pack is built without reading the CRB more than once", {
  root <- tempfile("pack-reads-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  crb <- viewer_pack_fixture(file.path(root, "data.crb"))
  object <- readCerebro(crb)
  reads <- 0L
  read_payload <- .readCerebroPayload
  testthat::local_mocked_bindings(
    .readCerebroPayload = function(file) {
      reads <<- reads + 1L
      read_payload(file)
    }
  )

  ## buildViewerPack() reads the CRB to build the pack and checks the pack
  ## against the object it has read.
  buildViewerPack(crb, viewer_binary = "always")
  expect_identical(reads, 1L)

  ## A writer has the object it serialized and hands it over.
  reads <- 0L
  saveCerebro(object, crb, codec = "rds", viewer_binary = "always")
  expect_identical(reads, 0L)
  payload <- read_payload(crb)
  pack <- .viewerPackPath(crb)
  expect_true(
    .validateViewerPack(crb, pack, full = TRUE, payload = payload)$valid
  )
  expect_identical(reads, 0L)

  ## The public check has nothing but the file.
  expect_true(validateViewerPack(crb)$valid)
  expect_identical(reads, 1L)

  ## A payload is still checked like a file that was read: a pack of other
  ## cells does not pass because the object came from memory.
  other <- viewer_pack_fixture(file.path(root, "other.crb"), n = 5L)
  expect_false(
    .validateViewerPack(
      crb,
      pack,
      full = TRUE,
      payload = read_payload(other)
    )$valid
  )
})

test_that("a pack built from the object in memory agrees with a qs2 CRB read back", {
  skip_if_not_installed("qs2")
  root <- tempfile("pack-qs2-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  object <- readCerebro(viewer_pack_fixture(
    file.path(root, "seed.crb"),
    immune = TRUE,
    groups = TRUE
  ))
  crb <- file.path(root, "data.crb")
  ## The writer builds the pack from `object`; nothing reads the CRB back.
  saveCerebro(object, crb, codec = "qs2", viewer_binary = "always")
  expect_identical(.cerebroPayloadCodec(crb), "qs2")

  ## The file is what a later check sees, after qs2 and a fresh deserialize.
  pack <- .viewerPackPath(crb)
  expect_true(dir.exists(pack))
  expect_true(validateViewerPack(crb)$valid)
  expect_true(validateViewerPack(crb, pack, full = TRUE)$valid)
  expect_true(.bundleViewerPackValid(crb, .readCerebroPayload(crb)))
})

test_that("a CRB replaced with the same size and mtime does not keep its md5", {
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  file <- withr::local_tempfile(fileext = ".crb")
  writeBin(as.raw(rep(1:200, 5L)), file)
  when <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
  Sys.setFileTime(file, when)
  first <- runtime$.viewerCrbMd5(file)
  expect_identical(first, unname(tools::md5sum(file)))
  ## another process (an empty process cache) reads the stored md5 back
  rm(
    list = ls(runtime$.viewer_file_md5_cache),
    envir = runtime$.viewer_file_md5_cache
  )
  expect_identical(runtime$.viewerCrbMd5(file), first)
  ## replaced by other bytes of the same size, with the same mtime (cp -p)
  writeBin(as.raw(rep(201:250, 20L)), file)
  Sys.setFileTime(file, when)
  rm(
    list = ls(runtime$.viewer_file_md5_cache),
    envir = runtime$.viewer_file_md5_cache
  )
  expect_identical(runtime$.viewerCrbMd5(file), unname(tools::md5sum(file)))
  expect_false(identical(runtime$.viewerCrbMd5(file), first))
})

test_that("Viewer Pack reuses unchanged assets incrementally", {
  root <- tempfile("pack-incremental-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  crb <- viewer_pack_fixture(
    file.path(root, "data.crb"),
    n = 6L,
    spatial = TRUE,
    groups = TRUE
  )
  pack <- buildViewerPack(crb, viewer_binary = "always")
  expect_true(validateViewerPack(crb, pack, full = TRUE)$valid)

  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  opened <- runtime$viewerPackOpen(crb)
  expect_false(is.null(opened))

  ## Cell-order fingerprint matches legacy byte stream exactly.
  cells <- sprintf("cell-%03d", 1:6)
  expect_identical(
    runtime$viewerPackCellOrderFingerprint(cells),
    .viewerPackCellOrderFingerprint(cells)
  )

  ## 1) Non-Pack CRB edit (adding an extra material table): full asset reuse!
  proj_file <- file.path(pack, "projections", "001.bin")
  spatial_file <- file.path(pack, "spatial", "001.geometry.bin")
  old_mtime <- as.POSIXct("2025-06-01 00:00:00", tz = "UTC")
  Sys.setFileTime(c(proj_file, spatial_file), old_mtime)
  old_fp <- opened$manifest$dataset_fingerprint

  obj <- readCerebro(crb)
  obj$addExtraMaterial("tables", "summary", data.frame(a = 1:2))
  saveCerebro(obj, crb, codec = "rds")
  ## Stale pack is rejected until rebuilt/rebound.
  expect_null(runtime$viewerPackOpen(crb))

  rebuilt <- buildViewerPack(crb, viewer_binary = "always", overwrite = TRUE)
  expect_true(validateViewerPack(crb, rebuilt, full = TRUE)$valid)
  opened2 <- runtime$viewerPackOpen(crb)
  expect_false(identical(opened2$manifest$dataset_fingerprint, old_fp))
  ## Unchanged asset files were reused in place (mtime preserved via hard link).
  expect_equal(
    as.numeric(file.info(proj_file)$mtime),
    as.numeric(old_mtime),
    tolerance = 2
  )
  expect_equal(
    as.numeric(file.info(spatial_file)$mtime),
    as.numeric(old_mtime),
    tolerance = 2
  )

  ## 2) Partial CRB edit (new metadata column only): projections, trajectory,
  ##    spatial, immune, and common are reused while metadata rebuilds!
  full_crb <- viewer_pack_fixture(
    file.path(root, "full.crb"),
    n = 6L,
    immune = TRUE,
    trajectory = TRUE,
    spatial = TRUE,
    groups = TRUE
  )
  full_pack <- buildViewerPack(full_crb, viewer_binary = "always")
  expect_true(validateViewerPack(full_crb, full_pack, full = TRUE)$valid)
  f_proj <- file.path(full_pack, "projections", "001.bin")
  f_meta <- file.path(full_pack, "metadata", "001.codes.bin")
  f_grp <- file.path(full_pack, "groups", "001.qs2")
  f_traj <- file.path(full_pack, "trajectory", "cell_index.qs2")
  f_spat <- file.path(full_pack, "spatial", "001.geometry.bin")
  f_imm <- file.path(full_pack, "immune", "encoded.qs2")
  f_hla <- file.path(full_pack, "hla_tcr", "TRB.qs2")
  tracked <- c(f_proj, f_meta, f_grp, f_traj, f_spat, f_imm)
  if (file.exists(f_hla)) {
    tracked <- c(tracked, f_hla)
  }
  Sys.setFileTime(tracked, old_mtime)

  ## 2a) Add a metadata column -> metadata rebuilds; projections, trajectory,
  ##     spatial, immune keep their original mtime (reused).
  fobj <- readCerebro(full_crb)
  fobj$meta_data$new_score <- seq_len(nrow(fobj$meta_data)) * 2
  saveCerebro(fobj, full_crb, codec = "rds")
  buildViewerPack(full_crb, viewer_binary = "always", overwrite = TRUE)
  expect_true(validateViewerPack(full_crb, full_pack, full = TRUE)$valid)
  opened_m <- runtime$viewerPackOpen(full_crb)
  expect_true("new_score" %in% opened_m$manifest$metadata_names)
  for (p in c(f_proj, f_traj, f_spat, f_imm)) {
    expect_equal(
      as.numeric(file.info(p)$mtime),
      as.numeric(old_mtime),
      tolerance = 2,
      info = basename(p)
    )
  }

  ## 2b) Add a new projection -> projections rebuild; metadata, groups, spatial,
  ##     immune, and hla_tcr keep their original mtime (reused).
  Sys.setFileTime(tracked, old_mtime)
  fobj$addProjection(
    "tsne",
    data.frame(
      tSNE_1 = seq_len(nrow(fobj$meta_data)),
      tSNE_2 = rev(seq_len(nrow(fobj$meta_data))),
      row.names = fobj$meta_data$cell_barcode
    )
  )
  saveCerebro(fobj, full_crb, codec = "rds")
  buildViewerPack(full_crb, viewer_binary = "always", overwrite = TRUE)
  expect_true(validateViewerPack(full_crb, full_pack, full = TRUE)$valid)
  opened_p <- runtime$viewerPackOpen(full_crb)
  expect_true("tsne" %in% opened_p$manifest$projection_names)
  expect_true(is.numeric(opened_p$manifest$projection_counts$tsne))
  reused_after_proj <- c(f_meta, f_grp, f_spat, f_imm)
  if (file.exists(f_hla)) {
    reused_after_proj <- c(reused_after_proj, f_hla)
  }
  for (p in reused_after_proj) {
    expect_equal(
      as.numeric(file.info(p)$mtime),
      as.numeric(old_mtime),
      tolerance = 2,
      info = basename(p)
    )
  }
})

test_that("Viewer Pack reuses unchanged sub-items and rebuilds when package version changes", {
  root <- tempfile("viewer-pack-granular-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  crb <- viewer_pack_fixture(
    file.path(root, "granular.crb"),
    n = 6L,
    immune = TRUE,
    trajectory = TRUE,
    spatial = TRUE,
    groups = TRUE
  )
  ## Add a second spatial section so per-section reuse can be verified
  obj <- readCerebro(crb)
  slice2 <- obj$getSpatialData("slice")
  slice2$coordinates[, 1] <- slice2$coordinates[, 1] + 100
  obj$addSpatialData("slice2", slice2)
  saveCerebro(obj, crb, codec = "rds")

  pack <- buildViewerPack(crb, viewer_binary = "always")
  runtime <- new.env(parent = globalenv())
  sys.source(viewer_test_path("core", "viewer_pack.R"), envir = runtime)
  opened <- runtime$viewerPackOpen(crb)
  expect_false(is.null(opened))

  ## 1) Sub-domain granular reuse: adding 1 metadata col reuses existing
  ##    metadata columns AND existing group metric violins!
  old_mtime <- Sys.time() - 3600
  f_proj1 <- file.path(pack, "projections", "001.bin")
  f_meta1 <- file.path(pack, "metadata", "001.codes.bin")
  f_grp1 <- file.path(pack, "groups", "001.qs2")
  f_spat1 <- file.path(pack, "spatial", "001.geometry.bin")
  f_spat2 <- file.path(pack, "spatial", "002.geometry.bin")
  Sys.setFileTime(c(f_proj1, f_meta1, f_grp1, f_spat1, f_spat2), old_mtime)

  obj$meta_data$extra_numeric <- seq_len(nrow(obj$meta_data)) * 3.5
  saveCerebro(obj, crb, codec = "rds")
  buildViewerPack(crb, viewer_binary = "always", overwrite = TRUE)
  expect_true(validateViewerPack(crb, pack, full = TRUE)$valid)
  expect_equal(
    as.numeric(file.info(f_meta1)$mtime),
    as.numeric(old_mtime),
    tolerance = 2
  )
  expect_equal(
    as.numeric(file.info(f_grp1)$mtime),
    as.numeric(old_mtime),
    tolerance = 2
  )

  ## 2b) Adding a second projection reuses unchanged projection 001.bin
  Sys.setFileTime(c(f_proj1, f_meta1, f_grp1, f_spat1, f_spat2), old_mtime)
  obj$addProjection(
    "pca",
    data.frame(
      PC_1 = seq_len(nrow(obj$meta_data)) * 0.5,
      PC_2 = seq_len(nrow(obj$meta_data)) * -0.5,
      row.names = obj$meta_data$cell_barcode
    )
  )
  saveCerebro(obj, crb, codec = "rds")
  buildViewerPack(crb, viewer_binary = "always", overwrite = TRUE)
  expect_true(validateViewerPack(crb, pack, full = TRUE)$valid)
  expect_equal(
    as.numeric(file.info(f_proj1)$mtime),
    as.numeric(old_mtime),
    tolerance = 2
  )

  ## 2c) Editing slice2 reuses unchanged slice (001.geometry.bin)
  Sys.setFileTime(c(f_spat1, f_spat2), old_mtime)
  slice2$coordinates[, 2] <- slice2$coordinates[, 2] + 50
  obj$addSpatialData("slice2", slice2)
  saveCerebro(obj, crb, codec = "rds")
  buildViewerPack(crb, viewer_binary = "always", overwrite = TRUE)
  expect_true(validateViewerPack(crb, pack, full = TRUE)$valid)
  expect_equal(
    as.numeric(file.info(f_spat1)$mtime),
    as.numeric(old_mtime),
    tolerance = 2
  )
  expect_gt(as.numeric(file.info(f_spat2)$mtime), as.numeric(old_mtime) + 10)
  ## The reused section keeps its point size, the rebuilt one gets its own.
  spatial_frames <- jsonlite::read_json(
    file.path(pack, "manifest.json"),
    simplifyVector = TRUE
  )$spatial_frames
  expect_setequal(spatial_frames$name, c("slice", "slice2"))
  expect_true(all(is.finite(spatial_frames$point_size)))

  ## 3) A Pack built by a different package version is rebuilt from scratch
  ##    instead of reusing old assets.
  manifest_path <- file.path(pack, "manifest.json")
  manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
  manifest$package_version <- "0.0.0"
  jsonlite::write_json(
    manifest,
    manifest_path,
    auto_unbox = TRUE,
    pretty = TRUE
  )
  Sys.setFileTime(c(f_proj1, f_grp1), old_mtime)
  buildViewerPack(crb, viewer_binary = "always", overwrite = TRUE)
  expect_true(validateViewerPack(crb, pack, full = TRUE)$valid)
  expect_gt(as.numeric(file.info(f_proj1)$mtime), as.numeric(old_mtime) + 10)
  expect_gt(as.numeric(file.info(f_grp1)$mtime), as.numeric(old_mtime) + 10)
  rebuilt_manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE)
  expect_identical(
    as.character(rebuilt_manifest$package_version),
    as.character(utils::packageVersion("CerebroNexus"))
  )
})

test_that("the Pack records the point size that suits each section", {
  grid <- function(n_side, step = 1) {
    cells <- expand.grid(x = seq_len(n_side) * step, y = seq_len(n_side) * step)
    as.matrix(cells)
  }
  size <- function(m, ...) .viewerPackSpatialPointSize(m, ...)

  # Dense cells in a small panel get a small size, sparse ones the full 4.
  dense <- grid(300)
  sparse <- grid(10)
  expect_lte(size(dense), 1.5)
  expect_gte(size(dense), 1)
  expect_identical(size(sparse), 4)

  # A bigger panel, or fewer cells in the same panel, grow it.
  expect_gt(
    size(dense, panel = c(1200, 1000)),
    size(dense, panel = c(300, 250))
  )
  expect_gt(size(grid(100)), size(grid(300)))

  # The number is the same however the coordinates are scaled.
  expect_identical(size(dense * 1000), size(dense))

  # Always from 1 to 4; NA without usable coordinates.
  expect_true(size(grid(2)) <= 4 && size(grid(2)) >= 1)
  expect_true(is.na(size(matrix(numeric(), ncol = 2L))))
  expect_true(is.na(size(cbind(c(1, 1, 1), c(2, 3, 4)))))
  expect_true(is.na(size(cbind(c(NA, NaN), c(1, 2)))))
})

test_that("the Viewer reads a section's recommended point size from the Pack", {
  scope <- viewer_runtime_env()
  sys.source(viewer_test_path("core", "viewer_pack.R"), scope)
  pack <- function(frames) list(manifest = list(spatial_frames = frames))
  frames <- data.frame(
    name = c("a", "b", "c"),
    cells = c(3L, 3L, 3L),
    dimensions = 2L,
    geometry_path = "spatial/001.geometry.bin",
    point_size = c(1.6, NA, 40),
    stringsAsFactors = FALSE
  )
  expect_identical(scope$viewerPackSpatialPointSize(pack(frames), "a"), 1.6)
  # Not a number, or out of range, or an unknown section: none.
  expect_null(scope$viewerPackSpatialPointSize(pack(frames), "b"))
  expect_null(scope$viewerPackSpatialPointSize(pack(frames), "c"))
  expect_null(scope$viewerPackSpatialPointSize(pack(frames), "z"))
  # A Pack written before the column existed has none.
  expect_null(scope$viewerPackSpatialPointSize(
    pack(frames[setdiff(names(frames), "point_size")]),
    "a"
  ))
  expect_null(scope$viewerPackSpatialPointSize(NULL, "a"))
})

test_that("a full validation right after building can reuse the build's check", {
  root <- tempfile("viewer-pack-revalidate-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  crb <- viewer_pack_fixture(file.path(root, "dataset.crb"), n = 5L)
  pack <- buildViewerPack(crb, viewer_binary = "always")
  assets <- file.path(
    pack,
    .validateViewerPack(crb, pack, full = FALSE)$manifest$assets$path
  )
  hashed <- character()
  md5sum <- tools::md5sum
  testthat::local_mocked_bindings(
    md5sum = function(files) {
      hashed <<- c(hashed, files)
      md5sum(files)
    },
    .package = "tools"
  )
  assets_hashed <- function() {
    any(normalizePath(hashed) %in% normalizePath(assets))
  }
  crb_cache_used <- logical()
  viewer_pack_md5 <- .viewerPackMd5
  testthat::local_mocked_bindings(
    .viewerPackMd5 = function(path, use_crb_cache = FALSE) {
      if (identical(normalizePath(path), normalizePath(crb))) {
        crb_cache_used <<- c(crb_cache_used, isTRUE(use_crb_cache))
      }
      viewer_pack_md5(path, use_crb_cache = use_crb_cache)
    }
  )

  ## Unchanged pack and CRB: no asset is hashed again, and the CRB's MD5 comes
  ## from the cache the build filled.
  reused <- .validateViewerPack(crb, pack, full = TRUE, reuse = TRUE)
  expect_true(reused$valid)
  expect_identical(reused$path, pack)
  expect_false(assets_hashed())
  expect_identical(crb_cache_used, TRUE)

  ## Without asking, the check runs in full and hashes the CRB itself.
  expect_true(.validateViewerPack(crb, pack, full = TRUE)$valid)
  expect_true(assets_hashed())
  expect_identical(crb_cache_used, c(TRUE, FALSE))

  ## A file whose time changed is checked in full again, and still passes.
  hashed <- character()
  Sys.setFileTime(assets[[1L]], Sys.time() + 60)
  expect_true(.validateViewerPack(crb, pack, full = TRUE, reuse = TRUE)$valid)
  expect_true(assets_hashed())

  ## A changed asset is caught as before.
  cat("x", file = assets[[1L]], append = TRUE)
  expect_false(.validateViewerPack(crb, pack, full = TRUE, reuse = TRUE)$valid)
})
