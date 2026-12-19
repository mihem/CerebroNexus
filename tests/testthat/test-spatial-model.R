## Golden, negative, parity, and E2E contract tests for the Unified Spatial
## Data Model (R/spatial_model.R & R/spatial_model_adapters.R).

test_that("R/spatial_model.R is the single source of truth and exposes core API", {
  expect_true(is.function(validateSpatialModel))
  expect_true(is.function(spatialModelFingerprint))
  expect_true(is.function(spatialModelObservationId))
  expect_false(file.exists(
    testthat::test_path("..", "..", "inst", "viewer", "core", "spatial_model.R")
  ))
})

test_that("Golden 1: standard spatial Seurat -> IR -> view mask -> hard cut -> columnar round-trip", {
  skip_if_not_installed("Seurat")
  skip_if_not_installed("SeuratObject")
  counts <- Matrix::Matrix(
    stats::rpois(10L * 20L, lambda = 2),
    nrow = 10L,
    ncol = 20L,
    sparse = TRUE,
    dimnames = list(paste0("G", 1:10), paste0("C", 1:20))
  )
  so <- SeuratObject::CreateSeuratObject(counts = counts)
  so$score <- seq(0.05, 1.0, length.out = 20L)
  emb <- cbind(SPATIAL_1 = rep(c(10, 90), each = 10L), SPATIAL_2 = rep(1:10, 2L))
  rownames(emb) <- colnames(so)
  so[["SPATIAL"]] <- SeuratObject::CreateDimReducObject(
    embeddings = emb,
    key = "SPATIAL_",
    assay = "RNA"
  )

  m <- spatialModelFromSeurat(so, section_id = "SPATIAL", dataset_id = "golden_seurat")
  v <- validateSpatialModel(m)
  expect_true(v$valid, info = paste(v$errors, collapse = "; "))
  expect_identical(nrow(m$observations), 20L)

  ## Attach a derived artifact to verify view-mask vs hard-cut semantics
  m$derived_artifacts$svg <- list(
    id = "svg",
    kind = "spatial_features",
    section_id = "SPATIAL",
    status = "valid",
    depends_on = list(
      observation_fingerprint = m$cell_fingerprint$value,
      coord_system = m$sections$SPATIAL$canonical_coord_system,
      algorithm_version = "test_1.0"
    ),
    payload = data.frame(gene = "G1", stat = 0.8)
  )

  ## View mask: non-destructive, marks artifact stale_for_view_mask
  vm <- spatialModelViewMask(m, list(score = list(min = 0.5)))
  expect_lt(vm$n_kept, vm$n_total)
  expect_identical(vm$artifact_status$svg, "stale_for_view_mask")
  expect_identical(m$derived_artifacts$svg$status, "valid")
  expect_identical(nrow(m$observations), 20L)

  ## Hard subset: new revision, updated fingerprint with previous + reason,
  ## and invalidates dependent derived artifacts
  poly <- list(list(x = c(0, 50, 50, 0), y = c(0, 0, 20, 20)))
  cut <- spatialModelHardSubset(m, "SPATIAL", poly)
  expect_true(validateSpatialModel(cut)$valid)
  expect_identical(cut$revision, 2L)
  expect_identical(nrow(cut$observations), 10L)
  expect_false(identical(cut$cell_fingerprint$value, m$cell_fingerprint$value))
  expect_identical(cut$cell_fingerprint$previous, m$cell_fingerprint$value)
  expect_identical(cut$cell_fingerprint$change_reason, "region_subset:SPATIAL")
  expect_identical(cut$derived_artifacts$svg$status, "invalidated")

  ## Columnar write & selective read round-trip
  out_dir <- tempfile("sm0-golden1-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  spatialModelWrite(cut, out_dir)
  re <- spatialModelRead(out_dir, hydrate_observations = FALSE)
  expect_false("score" %in% colnames(re$observations))
  sub_cols <- spatialModelReadColumns(re, c("observation_id", "score"), cut$observations$observation_id[1:3])
  expect_identical(nrow(sub_cols), 3L)
  expect_equal(sub_cols$score, cut$observations$score[1:3], tolerance = 1e-12)

  re_full <- spatialModelRead(out_dir, hydrate_observations = TRUE)
  expect_true(validateSpatialModel(re_full)$valid)
  expect_identical(re_full$observations$observation_id, cut$observations$observation_id)
  expect_equal(re_full$sections$SPATIAL$coordinates$x, cut$sections$SPATIAL$coordinates$x, tolerance = 1e-6)
  expect_equal(re_full$sections$SPATIAL$coordinates$y, cut$sections$SPATIAL$coordinates$y, tolerance = 1e-6)
})

test_that("Golden 2: raw Trekker multi-file output -> IR -> hard cut prunes attachments & invalidates artifacts", {
  tmp <- tempfile("trekker-raw-")
  dir.create(file.path(tmp, "cell_bc_plots"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  bcs <- paste0("BC", sprintf("%02d", 1:10), "-1")
  utils::write.csv(
    data.frame(
      X = bcs,
      SPATIAL_1 = c(rep(100, 5), rep(900, 5)),
      SPATIAL_2 = rep(seq(10, 50, by = 10), 2)
    ),
    file.path(tmp, "Demo_Location_ConfPositionedNuclei.csv"),
    row.names = FALSE
  )
  ## Include 3 extra non-ConfPositioned nuclei in coords_<sample>.txt to verify drop audit
  utils::write.table(
    data.frame(
      cell_bc = c(sub("-1$", "", bcs), "EXTRA1", "EXTRA2", "EXTRA3"),
      proportion_SB_UMI_top_cluster = seq(0.4, 0.99, length.out = 13),
      proportion_SB_UMI_noise = seq(0.2, 0.01, length.out = 13)
    ),
    file.path(tmp, "coords_Demo.txt"),
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )
  utils::write.table(
    data.frame(gene = c("Snap25", "Plp1"), moransi = c(0.62, 0.58)),
    file.path(tmp, "Demo_variable_features_spatial_moransi.txt"),
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )
  utils::write.csv(
    data.frame(metric = "n_nuclei", value = 10),
    file.path(tmp, "Demo_summary_metrics.csv"),
    row.names = FALSE
  )
  ## Two sidecar evidence JPEGs: one on left half (BC01), one on right half (BC08)
  writeBin(as.raw(c(0xff, 0xd8, 0xff, 0xd9)), file.path(tmp, "cell_bc_plots", "BC01.jpeg"))
  writeBin(as.raw(c(0xff, 0xd8, 0xff, 0xd9)), file.path(tmp, "cell_bc_plots", "BC08.jpeg"))

  m <- spatialModelFromTrekkerDir(tmp, "Demo")
  v <- validateSpatialModel(m)
  expect_true(v$valid, info = paste(v$errors, collapse = "; "))
  expect_identical(m$provenance$ingestion$dropped_counts$non_conf_positioned_in_coords_txt, 3L)
  expect_identical(m$measurements$position_confidence$direction, "higher_is_better")
  expect_identical(m$measurements$position_confidence$filter_contract, "view_mask_only")
  expect_identical(nrow(m$cell_attachments), 2L)
  expect_true(all(m$cell_attachments$storage == "sidecar"))

  ## Hard cut keeping only left half (x < 500): BC01 stays, BC08 attachment pruned!
  cut <- spatialModelHardSubset(m, "Demo", list(list(x = c(0, 500, 500, 0), y = c(0, 0, 100, 100))))
  expect_true(validateSpatialModel(cut)$valid)
  expect_identical(nrow(cut$observations), 5L)
  expect_identical(nrow(cut$cell_attachments), 1L)
  expect_identical(cut$cell_attachments$observation_id, "Demo::BC01-1")
  expect_identical(cut$derived_artifacts$moran_i$status, "invalidated")
  expect_identical(cut$derived_artifacts$trekker_qc$status, "invalidated")
})

test_that("Golden 3: demo_trekker.crb projects cleanly into the unified spatial model", {
  demo_crb <- system.file("extdata/examples/demo_trekker.crb", package = "CerebroNexus")
  if (!nzchar(demo_crb) || !file.exists(demo_crb)) {
    demo_crb <- testthat::test_path("..", "..", "inst", "extdata", "examples", "demo_trekker.crb")
  }
  skip_if_not(file.exists(demo_crb))
  crb <- readCerebro(demo_crb)
  m1 <- crb$getSpatialModel()
  m2 <- crb$getSpatialModel()
  v <- validateSpatialModel(m1)
  expect_true(v$valid, info = paste(v$errors, collapse = "; "))
  expect_identical(m1$cell_fingerprint$value, m2$cell_fingerprint$value)
})

test_that("Negative cases: coordinate conflict, duplicate barcode, dangling attachment, unmapped evidence, unknown required extension", {
  ## Build a minimal valid base model
  obs_ids <- spatialModelObservationId("s1", c("A", "B"))
  sec <- list(
    s1 = list(
      id = "s1",
      canonical_coord_system = "cs1",
      coordinates = data.frame(observation_id = obs_ids, x = c(1, 2), y = c(3, 4), stringsAsFactors = FALSE),
      alternate_coords = list()
    )
  )
  base <- list(
    schema_version = CEREBRO_SPATIAL_MODEL_VERSION,
    dataset_id = "neg_test",
    revision = 1L,
    provenance = list(ingestion = list(source_type = "unit_test"), transforms = list()),
    cell_fingerprint = spatialModelFingerprint(obs_ids, spatialModelCoordHash(sec)),
    observations = data.frame(
      observation_id = obs_ids,
      section_id = c("s1", "s1"),
      local_id = c("A", "B"),
      raw_barcode = c("A", "B"),
      entity_type = c("cell", "cell"),
      stringsAsFactors = FALSE
    ),
    coord_systems = list(cs1 = spatialModelCoordSystem("cs1")),
    sections = sec,
    measurements = list(),
    derived_artifacts = list(),
    cell_attachments = data.frame(
      attachment_id = character(),
      observation_id = character(),
      section_id = character(),
      media_type = character(),
      storage = character(),
      stringsAsFactors = FALSE
    ),
    extensions = list()
  )
  expect_true(validateSpatialModel(base)$valid)

  ## 1. Coordinate conflict within same coord_system
  m_conf <- base
  m_conf$sections$s1$alternate_coords$cs1 <- data.frame(
    observation_id = obs_ids,
    x = c(1, 999),
    y = c(3, 4),
    stringsAsFactors = FALSE
  )
  r_conf <- validateSpatialModel(m_conf)
  expect_false(r_conf$valid)
  expect_true(any(grepl("\\[coordinate_conflict\\]", r_conf$errors)))

  ## 2. Duplicate barcode in same section
  m_dup <- base
  m_dup$observations$raw_barcode <- c("A", "A")
  r_dup <- validateSpatialModel(m_dup)
  expect_false(r_dup$valid)
  expect_true(any(grepl("\\[duplicate_barcode\\]", r_dup$errors)))

  ## 3. Dangling attachment
  m_att <- base
  m_att$cell_attachments <- data.frame(
    attachment_id = "att1",
    observation_id = "s1::GHOST",
    section_id = "s1",
    media_type = "image/jpeg",
    storage = "sidecar",
    stringsAsFactors = FALSE
  )
  r_att <- validateSpatialModel(m_att)
  expect_false(r_att$valid)
  expect_true(any(grepl("\\[dangling_attachment\\]", r_att$errors)))

  ## 4. Unknown required extension fails; unknown optional extension warns only
  m_ext_req <- base
  m_ext_req$extensions$future <- list(namespace = "vendor.future.modal", schema_version = "1.0.0", required = TRUE)
  r_ext_req <- validateSpatialModel(m_ext_req)
  expect_false(r_ext_req$valid)
  expect_true(any(grepl("\\[unknown_required_extension\\]", r_ext_req$errors)))

  m_ext_opt <- base
  m_ext_opt$extensions$future <- list(namespace = "vendor.future.modal", schema_version = "1.0.0", required = FALSE)
  r_ext_opt <- validateSpatialModel(m_ext_opt)
  expect_true(r_ext_opt$valid)
  expect_true(any(grepl("\\[unknown_optional_extension\\]", r_ext_opt$warnings)))

  ## 5. Unmapped Trekker evidence fails under strict_evidence = TRUE
  tmp <- tempfile("trekker-bad-ev-")
  dir.create(file.path(tmp, "cell_bc_plots"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::write.csv(
    data.frame(X = "BC01-1", SPATIAL_1 = 10, SPATIAL_2 = 20),
    file.path(tmp, "Bad_Location_ConfPositionedNuclei.csv"),
    row.names = FALSE
  )
  writeBin(as.raw(c(0xff, 0xd8)), file.path(tmp, "cell_bc_plots", "UNKNOWN_BC.jpeg"))
  expect_error(
    spatialModelFromTrekkerDir(tmp, "Bad", strict_evidence = TRUE),
    "Unmapped Trekker evidence"
  )
})

test_that("Local smoke test: real official Trekker output directory ingests into with both coord systems", {
  data_dir <- Sys.getenv("CEREBRO_DATA_DIR", "")
  skip_if(!nzchar(data_dir), "CEREBRO_DATA_DIR not configured")
  real_dir <- file.path(data_dir, "trekker", "source", "Mouse_Brain_TrekkerU_C_Sept2025", "output")
  skip_if_not(dir.exists(real_dir))
  m <- spatialModelFromTrekkerDir(real_dir, "Mouse_Brain_TrekkerU_C", read_rds = TRUE)
  v <- validateSpatialModel(m)
  expect_true(v$valid, info = paste(v$errors, collapse = "; "))
  expect_identical(nrow(m$observations), 7420L)
  expect_true(all(c("trekker_location_csv_canonical", "trekker_seurat_spatial_y_mirrored") %in% names(m$coord_systems)))
  expect_true("position_confidence" %in% names(m$measurements))
  expect_true(all(c("sb_total", "sb_umi_total", "bead_cluster_count") %in% names(m$measurements)))
  expect_true("moran_i" %in% names(m$derived_artifacts))
  expect_true("cluster_markers" %in% names(m$derived_artifacts))
  expect_true(is.data.frame(m$source_manifest) && nrow(m$source_manifest) >= 20L)
  expect_true(any(m$source_manifest$role == "vendor_report" & !m$source_manifest$parsed))
  expect_true(any(m$source_manifest$role == "intermediate_artifact" & !m$source_manifest$parsed))
  expect_true("RNA" %in% names(m$assays))
  expect_false(is.null(m$derived_artifacts$moran_i$depends_on$expression_hash))
  ## Updating expression hash invalidates BOTH moran_i and cluster_markers
  m_expr <- spatialModelUpdateExpressionHash(m, "new_expr_hash_test")
  expect_identical(m_expr$derived_artifacts$moran_i$status, "invalidated")
  expect_identical(m_expr$derived_artifacts$cluster_markers$status, "invalidated")
  ## Verify alternate y-mirrored coordinates match -y of canonical
  canon <- m$sections$Mouse_Brain_TrekkerU_C$coordinates
  alt <- m$sections$Mouse_Brain_TrekkerU_C$alternate_coords$trekker_seurat_spatial_y_mirrored
  expect_equal(alt$x, canon$x, tolerance = 1e-6)
  expect_equal(alt$y, -canon$y, tolerance = 1e-6)
})

test_that("Unified spatial metadata flows Seurat -> Cerebro -> getSpatialCapabilities -> Viewer bundle without crb$trekker", {
  skip_if_not_installed("Seurat")
  skip_if_not_installed("SeuratObject")
  counts <- Matrix::Matrix(
    stats::rpois(12L * 24L, lambda = 2),
    nrow = 12L,
    ncol = 24L,
    sparse = TRUE,
    dimnames = list(paste0("G", 1:12), paste0("C", 1:24))
  )
  so <- SeuratObject::CreateSeuratObject(counts = counts)
  so <- Seurat::NormalizeData(so, verbose = FALSE)
  so$cell_type <- factor(rep(c("ExN", "InN"), each = 12L))
  so$position_confidence <- seq(0.2, 0.99, length.out = 24L)
  emb <- cbind(SPATIAL_1 = seq_len(24L) * 10, SPATIAL_2 = rep(c(10, 20), 12L))
  rownames(emb) <- colnames(so)
  so[["SPATIAL"]] <- SeuratObject::CreateDimReducObject(
    embeddings = emb,
    key = "SPATIAL_",
    assay = "RNA"
  )
  so[["umap"]] <- SeuratObject::CreateDimReducObject(
    embeddings = emb / 10,
    key = "UMAP_",
    assay = "RNA"
  )
  so@misc$spatial_model <- list(
    SPATIAL = list(
      coord_system = spatialModelCoordSystem("trekker_location_csv_canonical", unit = "um"),
      measurements = list(
        position_confidence = spatialModelMeasurementDescriptor(
          id = "position_confidence",
          column = "position_confidence",
          dtype = "double",
          range = c(0, 1),
          direction = "higher_is_better",
          capabilities = c("color", "filter", "uncertainty"),
          filter_contract = "view_mask_only",
          label = "Position confidence"
        )
      ),
      derived_artifacts = list(
        moran_i = list(
          id = "moran_i",
          kind = "spatial_features",
          section_id = "SPATIAL",
          status = "valid",
          depends_on = list(observation_fingerprint = "fp0"),
          payload = data.frame(gene = c("G1", "G2"), moransi = c(0.7, 0.5))
        )
      ),
      cell_attachments = data.frame(
        attachment_id = "ev1",
        observation_id = "SPATIAL::C1",
        section_id = "SPATIAL",
        media_type = "image/jpeg",
        storage = "sidecar",
        path = "cell_bc_plots/C1.jpeg",
        md5 = "00000000000000000000000000000000",
        stringsAsFactors = FALSE
      )
    )
  )

  out_crb <- tempfile(fileext = ".crb")
  on.exit(unlink(out_crb), add = TRUE)
  exportFromSeurat(
    object = so,
    file = out_crb,
    assay = "RNA",
    experiment_name = "Unified spatial E2E",
    organism = "mm",
    groups = "cell_type",
    nUMI = "nCount_RNA",
    nGene = "nFeature_RNA",
    verbose = FALSE
  )
  crb <- readCerebro(out_crb)
  expect_null(crb$getTrekker())
  expect_true("SPATIAL" %in% crb$availableSpatial())
  caps <- crb$getSpatialCapabilities()
  expect_identical(caps$uncertainty_filters, "position_confidence")
  expect_true("moran_i" %in% names(caps$derived_artifacts))
  expect_true(isTRUE(caps$has_attachments))

  ## Verify coordinated_views capability bridge picks it up with zero crb$trekker
  env <- new.env(parent = globalenv())
  cv_cfg <- system.file("viewer", "coordinated_views", "config.R", package = "CerebroNexus")
  cv_bnd <- system.file("viewer", "coordinated_views", "bundle.R", package = "CerebroNexus")
  if (!nzchar(cv_cfg) || !file.exists(cv_cfg)) {
    cv_cfg <- testthat::test_path("..", "..", "inst", "viewer", "coordinated_views", "config.R")
    cv_bnd <- testthat::test_path("..", "..", "inst", "viewer", "coordinated_views", "bundle.R")
  }
  sys.source(cv_cfg, envir = env)
  sys.source(cv_bnd, envir = env)
  md <- crb$getMetaData()
  sp_caps <- env$cv_build_spatial_capabilities(crb, md$cell_barcode, md)
  expect_true("position_confidence" %in% names(sp_caps$fields))
  expect_identical(length(sp_caps$bundle$conf), 24L)
  expect_identical(sp_caps$bundle$source, "unified_spatial")
  expect_identical(nrow(sp_caps$bundle$moran), 2L)
})

test_that("Expression hash changes invalidate expression-dependent derived artifacts; validator checks dtype and range", {
  obs_ids <- spatialModelObservationId("s1", c("A", "B"))
  sec <- list(
    s1 = list(
      id = "s1",
      canonical_coord_system = "cs1",
      coordinates = data.frame(observation_id = obs_ids, x = c(1, 2), y = c(3, 4), stringsAsFactors = FALSE),
      alternate_coords = list()
    )
  )
  fp <- spatialModelFingerprint(obs_ids, spatialModelCoordHash(sec), expression_hash = "expr_v1")
  m <- list(
    schema_version = CEREBRO_SPATIAL_MODEL_VERSION,
    dataset_id = "expr_invalidation_test",
    revision = 1L,
    provenance = list(ingestion = list(source_type = "unit_test"), transforms = list()),
    cell_fingerprint = fp,
    observations = data.frame(
      observation_id = obs_ids,
      section_id = c("s1", "s1"),
      local_id = c("A", "B"),
      raw_barcode = c("A", "B"),
      entity_type = c("cell", "cell"),
      conf = c(0.2, 0.9),
      stringsAsFactors = FALSE
    ),
    coord_systems = list(cs1 = spatialModelCoordSystem("cs1")),
    sections = sec,
    measurements = list(
      conf = spatialModelMeasurementDescriptor("conf", "conf", dtype = "double", range = c(0, 1))
    ),
    derived_artifacts = list(
      spark_svg = list(
        id = "spark_svg",
        kind = "spatial_features",
        section_id = "s1",
        status = "valid",
        depends_on = list(observation_fingerprint = fp$value, expression_hash = "expr_v1"),
        payload = data.frame(gene = "G1", stat = 0.9)
      )
    ),
    cell_attachments = data.frame(
      attachment_id = character(),
      observation_id = character(),
      section_id = character(),
      media_type = character(),
      storage = character(),
      stringsAsFactors = FALSE
    ),
    extensions = list()
  )
  expect_true(validateSpatialModel(m)$valid)

  ## Expression hash changes while IDs and coords stay identical -> artifact invalidated
  m2 <- spatialModelUpdateExpressionHash(m, "expr_v2")
  expect_false(identical(m2$cell_fingerprint$value, m$cell_fingerprint$value))
  expect_identical(m2$cell_fingerprint$previous, m$cell_fingerprint$value)
  expect_identical(m2$derived_artifacts$spark_svg$status, "invalidated")

  ## Dtype mismatch caught by validator
  m_dtype <- m
  m_dtype$observations$conf <- c("low", "high")
  r_dtype <- validateSpatialModel(m_dtype)
  expect_false(r_dtype$valid)
  expect_true(any(grepl("\\[measurement_dtype_mismatch\\]", r_dtype$errors)))

  ## Range violation caught by validator
  m_rng <- m
  m_rng$observations$conf <- c(0.2, 1.5)
  r_rng <- validateSpatialModel(m_rng)
  expect_false(r_rng$valid)
  expect_true(any(grepl("\\[measurement_range_violation\\]", r_rng$errors)))
})

test_that("Local smoke test: real Visium Prostate Seurat ingests into unified spatial model and hard-subsets cleanly", {
  data_dir <- Sys.getenv("CEREBRO_DATA_DIR", "")
  skip_if(!nzchar(data_dir), "CEREBRO_DATA_DIR not configured")
  visium_rds <- file.path(data_dir, "visium-prostate", "builder", "prostate_seurat.rds")
  skip_if_not(file.exists(visium_rds))
  skip_if_not_installed("SeuratObject")
  so <- readRDS(visium_rds)
  m <- spatialModelFromSeurat(so, entity_type = "spot", dataset_id = "visium_prostate")
  v <- validateSpatialModel(m)
  expect_true(v$valid, info = paste(v$errors, collapse = "; "))
  expect_gt(nrow(m$observations), 1000L)
  sec_id <- names(m$sections)[1L]
  coords <- m$sections[[sec_id]]$coordinates
  xr <- range(coords$x)
  yr <- range(coords$y)
  poly <- list(list(x = c(xr[1], mean(xr), mean(xr), xr[1]), y = c(yr[1], yr[1], yr[2], yr[2])))
  cut <- spatialModelHardSubset(m, sec_id, poly)
  expect_true(validateSpatialModel(cut)$valid)
  expect_lt(nrow(cut$observations), nrow(m$observations))
  expect_gt(nrow(cut$observations), 0L)
})

test_that("Multi-platform spatialModelFromFile() & crb$getSpatialModel(): SpatialExperiment, Xenium Prime, and unified CRB", {
  data_dir <- Sys.getenv("CEREBRO_DATA_DIR", "")

  ## 1. Real Visium Breast SpatialExperiment (multi-section)
  spe_path <- if (nzchar(data_dir)) file.path(data_dir, "visium-breast", "builder", "breast_spe.rds") else ""
  if (nzchar(spe_path) && file.exists(spe_path) && requireNamespace("SpatialExperiment", quietly = TRUE)) {
    m_spe <- spatialModelFromFile(spe_path, dataset_id = "visium_breast_spe")
    v_spe <- validateSpatialModel(m_spe)
    expect_true(v_spe$valid, info = paste(v_spe$errors, collapse = "; "))
    expect_gte(length(m_spe$sections), 2L)
    expect_true(all(m_spe$observations$entity_type == "spot"))
  }

  ## 2. Real Xenium Prime Seurat (single-cell in-situ)
  xen_path <- if (nzchar(data_dir)) file.path(data_dir, "xenium-prime", "builder", "xenium_prime_seurat.rds") else ""
  if (nzchar(xen_path) && file.exists(xen_path) && requireNamespace("SeuratObject", quietly = TRUE)) {
    m_xen <- spatialModelFromFile(xen_path, dataset_id = "xenium_prime")
    v_xen <- validateSpatialModel(m_xen)
    expect_true(v_xen$valid, info = paste(v_xen$errors, collapse = "; "))
    expect_gt(nrow(m_xen$observations), 10000L)
  }

  ## 3. Unified Trekker CRB via crb$getSpatialModel()
  uni_crb <- if (nzchar(data_dir)) file.path(data_dir, "trekker", "viewer", "h5", "cerebro_trekker_mouse_brain.crb") else ""
  if (nzchar(uni_crb) && file.exists(uni_crb)) {
    crb <- readCerebro(uni_crb)
    m_crb <- crb$getSpatialModel()
    v_crb <- validateSpatialModel(m_crb)
    expect_true(v_crb$valid, info = paste(v_crb$errors, collapse = "; "))
    expect_identical(nrow(m_crb$observations), 7420L)
  }

  ## 4. Legacy demo_trekker.crb via crb$getSpatialModel()
  demo_crb <- testthat::test_path("..", "..", "inst", "extdata", "examples", "demo_trekker.crb")
  if (file.exists(demo_crb)) {
    crb_old <- readCerebro(demo_crb)
    m_old <- crb_old$getSpatialModel()
    expect_true(validateSpatialModel(m_old)$valid)
  }
})

test_that("spatialModelFromFile() supports format='auto' + explicit override and smart entity_type inference", {
  skip_if_not_installed("SeuratObject")
  counts <- Matrix::Matrix(
    stats::rpois(6L * 8L, lambda = 2),
    nrow = 6L,
    ncol = 8L,
    sparse = TRUE,
    dimnames = list(paste0("G", 1:6), paste0("C", 1:8))
  )
  so <- SeuratObject::CreateSeuratObject(counts = counts)
  emb <- cbind(SPATIAL_1 = 1:8, SPATIAL_2 = 8:1)
  rownames(emb) <- colnames(so)
  so[["SPATIAL"]] <- SeuratObject::CreateDimReducObject(embeddings = emb, key = "SPATIAL_", assay = "RNA")
  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(rds), add = TRUE)
  saveRDS(so, rds)

  ## Bare SPATIAL reduction defaults to "cell" with entity_type_source = "default"
  m_def <- spatialModelFromFile(rds)
  expect_true(all(m_def$observations$entity_type == "cell"))
  expect_identical(m_def$provenance$ingestion$entity_type_source, "default")

  ## Explicit override sets entity_type_source = "explicit"
  m_exp <- spatialModelFromFile(rds, format = "seurat", entity_type = "bin")
  expect_true(all(m_exp$observations$entity_type == "bin"))
  expect_identical(m_exp$provenance$ingestion$entity_type_source, "explicit")

  ## Invalid entity_type or format errors cleanly
  expect_error(spatialModelFromFile(rds, entity_type = "voxel"), "Invalid `entity_type`")
  expect_error(spatialModelFromFile(rds, format = "unknown_fmt"), "Unsupported `format`")
})
