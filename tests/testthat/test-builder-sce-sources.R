## Slow Builder integration tests (app sourcing, worker processes): CI only.
skip_on_cran()

## SingleCellExperiment and AnnData files as Builder sources.
##
## They enter through builder_read_object(), which hands everything downstream a
## Seurat object, so the inspect / profile / export paths are the ones Seurat
## datasets already use.

skip_if_not_installed("rhdf5")
skip_if_not_installed("SingleCellExperiment")
skip_if_not_installed("SeuratObject")

builder_repo_source("io.R", local = globalenv())
builder_profile_source_runtime(local = globalenv())
builder_repo_source("inspect.R", local = globalenv())
builder_repo_source("adapters.R", local = globalenv())

fixture <- anndata_test_fixture
quiet <- function(x) suppressWarnings(suppressMessages(x))

test_that("the format registry claims AnnData files next to the Seurat ones", {
  extensions <- builder_dataset_extensions()
  expect_true(all(c("rds", "qs2", "qs", "h5ad", "h5mu") %in% extensions))
  expect_identical(builder_match_format("a/b/data.h5ad")$id, "h5ad")
  expect_identical(builder_match_format("data.H5MU")$id, "h5mu")
})

test_that("a SingleCellExperiment saved as .rds or .qs2 is read the same way", {
  sce <- quiet(readH5adAsSCE(fixture("small_csr.h5ad")))
  path <- file.path(withr::local_tempdir(), "sce.rds")
  saveRDS(sce, path)
  from_rds <- builder_read_object(path)
  expect_null(from_rds$error)
  expect_s4_class(from_rds$object, "Seurat")
  expect_identical(colnames(from_rds$object), colnames(sce))

  skip_if_not_installed("qs2")
  qs_path <- file.path(dirname(path), "sce.qs2")
  qs2::qs_save(sce, qs_path)
  from_qs <- builder_read_object(qs_path)
  expect_null(from_qs$error)
  expect_s4_class(from_qs$object, "Seurat")
})

test_that("objects that are neither Seurat nor SingleCellExperiment are still refused", {
  path <- file.path(withr::local_tempdir(), "number.rds")
  saveRDS(1L, path)
  expect_identical(
    builder_read_object(path)$error,
    "The file contains a integer object, not a Seurat object."
  )
})

test_that("counts, data layers and spatial coordinates are placed by what they hold", {
  sce <- quiet(readH5adAsSCE(fixture("small_spatial.h5ad")))
  seurat <- convertSCEToSeurat(sce)
  ## the fixture keeps its log-normalised values in X and its counts in a layer
  expect_setequal(SeuratObject::Layers(seurat), c("counts", "data"))
  ## coordinates become a spatial image with the cells' centroids
  expect_identical(SeuratObject::Images(seurat), "spatial")
  expect_false("spatial" %in% names(seurat@reductions))
  tissue <- SeuratObject::GetTissueCoordinates(seurat[["spatial"]])
  expect_equal(
    unname(tissue$x[match(colnames(sce), tissue$cell)]),
    unname(SingleCellExperiment::reducedDim(sce, "spatial")[, 1])
  )

  SummarizedExperiment::assay(
    sce,
    "logcounts"
  ) <- log1p(SummarizedExperiment::assay(sce, "X"))
  SummarizedExperiment::assay(sce, "counts") <- SummarizedExperiment::assay(
    sce,
    "X"
  )
  both <- convertSCEToSeurat(sce)
  expect_setequal(SeuratObject::Layers(both), c("counts", "data"))
})

test_that("an AnnData source keeps the md5 of the file, not of its snapshot", {
  path <- fixture("small_csr.h5ad")
  inspected <- quiet(builder_adapter_inspect(builder_seurat_file_adapter(path)))
  ## the h5ad is converted, so no snapshot is a copy of it
  expect_null(inspected$snapshot_source)
  expect_identical(
    inspected$source_md5,
    unname(as.character(tools::md5sum(path)))
  )
})

test_that("an AnnData file goes through the Builder's own inspect path", {
  adapter <- builder_seurat_file_adapter(fixture("small_csr.h5ad"))
  expect_identical(adapter$format, "h5ad")
  inspected <- quiet(builder_adapter_inspect(adapter))
  profile <- inspected$profile
  expect_s3_class(profile, "builder_dataset_profile")
  expect_identical(profile$identity$cells$count, 120L)
  expect_true(profile$identity$cells$valid)
  expect_true(all(
    c("cell_type", "donor") %in% names(profile$groups$legacy$levels)
  ))
})

## ---------------------------------------------------------------------------
## the whole Builder pipeline: file -> inspect -> snapshot -> plan -> build
## ---------------------------------------------------------------------------

builder_e2e_source_runtime(local = globalenv())

build_through_builder <- function(path, id, configure = identity) {
  inspected_object <- quiet(builder_read_object(path))$object
  record <- list(
    id = id,
    label = id,
    make = function() list(object = inspected_object)
  )
  entry <- builder_e2e_entry(record)
  root <- withr::local_tempdir(.local_envir = parent.frame())
  snapshot <- builder_snapshot_seurat(
    inspected_object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  entry$snapshot <- snapshot
  entry <- configure(entry)
  plan <- builder_freeze_plan(
    list(entry),
    file.path(root, "release"),
    make_app = FALSE
  )
  expect_null(plan$error)
  stage <- file.path(root, "stage")
  dir.create(stage)
  result <- quiet(builder_execute_plan(
    plan,
    stage,
    stats::setNames(list(snapshot), id)
  ))
  expect_identical(result$state, "success", info = result$error %||% "")
  list(result = result, entry = entry, crb = qs2::qs_read(result$built[[1L]]))
}

test_that("scanpy / scVelo trajectories are offered and built by the Builder", {
  skip_if_not_installed("qs2")
  inspected_trajectories <- quiet(builder_read_object(
    fixture("small_trajectory.h5ad")
  ))$object@misc$trajectories
  built <- build_through_builder(
    fixture("small_trajectory.h5ad"),
    "h5ad_trajectory",
    configure = function(entry) {
      ## what the Configure page records when the user keeps these trajectories
      entry$settings$included_trajectories <- list(
        scvelo = names(inspected_trajectories$scvelo)[1L],
        paga = names(inspected_trajectories$paga)[1L]
      )
      entry$settings$default_trajectory <- list(
        method = "scvelo",
        name = names(inspected_trajectories$scvelo)[1L]
      )
      entry
    }
  )
  methods <- built$crb$getMethodsForTrajectories()
  expect_true(all(c("paga", "scvelo") %in% methods))
  expect_true(length(built$crb$getNamesOfTrajectories("scvelo")) >= 1L)
})

test_that("a scirpy repertoire is offered and built by the Builder", {
  skip_if_not_installed("scRepertoire")
  skip_if_not_installed("qs2")
  built <- build_through_builder(fixture("small_airr.h5ad"), "h5ad_airr")
  expect_true(
    length(built$crb$immune_repertoire) >= 1L ||
      length(built$crb$getImmuneRepertoire()) >= 1L
  )
})

test_that("a normalised-only file still gets per-cell count columns", {
  sce <- quiet(readH5adAsSCE(fixture("small_csr.h5ad")))
  SummarizedExperiment::assay(sce, "counts") <- NULL
  SummarizedExperiment::assay(sce, "X") <- log1p(
    SummarizedExperiment::assay(sce, "X") / 3 + 0.37
  )
  seurat <- convertSCEToSeurat(sce)
  expect_identical(SeuratObject::Layers(seurat), "data")
  expect_true(all(seurat$nCount_RNA > 0))
  expect_true(all(seurat$nFeature_RNA > 0))
})

test_that("gene names with underscores survive Seurat and the Builder", {
  skip_if_not_installed("Seurat")
  sce <- quiet(readH5adAsSCE(fixture("small_csr.h5ad")))
  genes <- rownames(sce)
  genes[1:2] <- c("Blank_1", "APOBEC3A_B")
  rownames(sce) <- genes
  seurat <- quiet(convertSCEToSeurat(sce))
  ## Seurat's constructors rewrite them; the converter puts the file's names back
  expect_identical(rownames(seurat)[1:2], c("Blank_1", "APOBEC3A_B"))
  expect_identical(
    rownames(SeuratObject::LayerData(seurat, "counts"))[1:2],
    c("Blank_1", "APOBEC3A_B")
  )
  out <- file.path(withr::local_tempdir(), "x.crb")
  quiet(exportFromSeurat(
    seurat,
    assay = "RNA",
    slot = "counts",
    file = out,
    experiment_name = "x",
    organism = "hg",
    groups = "cell_type",
    nUMI = "nCount_RNA",
    nGene = "nFeature_RNA",
    verbose = FALSE,
    viewer_binary = "never"
  ))
  crb <- readCerebro(out)
  expect_setequal(crb$getGeneNames(), genes)
})

test_that("the same data as AnnData, SCE and Seurat gives the same .crb through the Builder", {
  skip_if_not_installed("qs2")
  dir <- withr::local_tempdir()
  sce <- quiet(readH5adAsSCE(fixture("small_csr.h5ad")))
  saveRDS(sce, file.path(dir, "sce.rds"))
  ## a Seurat object built by hand from the same parts, not by the converter
  counts <- methods::as(
    SummarizedExperiment::assay(sce, "counts"),
    "CsparseMatrix"
  )
  meta <- as.data.frame(SummarizedExperiment::colData(sce))
  hand <- quiet(SeuratObject::CreateSeuratObject(counts, meta.data = meta))
  ## the log-normalised values the AnnData keeps in X are its data layer
  SeuratObject::LayerData(hand, "data") <- methods::as(
    SummarizedExperiment::assay(sce, "X"),
    "CsparseMatrix"
  )
  for (name in SingleCellExperiment::reducedDimNames(sce)) {
    embedding <- SingleCellExperiment::reducedDim(sce, name)
    key <- paste0(tolower(name), "_")
    dimnames(embedding) <- list(
      colnames(sce),
      paste0(key, seq_len(ncol(embedding)))
    )
    hand[[name]] <- SeuratObject::CreateDimReducObject(
      embedding,
      key = key,
      assay = "RNA"
    )
  }
  saveRDS(hand, file.path(dir, "seurat.rds"))

  routes <- c(
    h5ad = fixture("small_csr.h5ad"),
    sce = file.path(dir, "sce.rds"),
    seurat = file.path(dir, "seurat.rds")
  )
  crbs <- Map(
    function(path, id) build_through_builder(path, id)$crb,
    routes,
    names(routes)
  )
  reference <- crbs$h5ad
  ## the AnnData route keeps its groups and stored results
  expect_s3_class(reference, "Cerebro")
  expect_equal(nrow(reference$getMetaData()), 120)
  expect_true(all(c("cell_type", "donor") %in% reference$getGroups()))
  expect_true(length(reference$projections) >= 1L)
  expect_true(length(reference$marker_genes) >= 1L)
  for (name in c("sce", "seurat")) {
    other <- crbs[[name]]
    expect_identical(
      other$getMetaData()$cell_barcode,
      reference$getMetaData()$cell_barcode,
      info = name
    )
    expect_identical(
      other$getGeneNames(),
      reference$getGeneNames(),
      info = name
    )
    expect_equal(
      as.matrix(other$getExpressionMatrix()),
      as.matrix(reference$getExpressionMatrix()),
      info = name
    )
    expect_identical(
      sort(other$getGroups()),
      sort(reference$getGroups()),
      info = name
    )
    for (projection in names(reference$projections)) {
      expect_equal(
        unname(as.matrix(other$getProjection(projection))),
        unname(as.matrix(reference$getProjection(projection))),
        info = paste(name, projection)
      )
    }
  }
})

test_that("Visium sections reach the .crb as separate spatial entries through the Builder", {
  skip_if_not_installed("qs2")
  ## the Builder wants a projection to lead with: give the sections one
  sce <- quiet(readH5adAsSCE(fixture("small_visium.h5ad")))
  SingleCellExperiment::reducedDim(
    sce,
    "UMAP"
  ) <- SingleCellExperiment::reducedDim(sce, "spatial") / 1000
  path <- file.path(withr::local_tempdir(), "visium.rds")
  saveRDS(sce, path)
  built <- build_through_builder(path, "h5ad_visium")
  crb <- built$crb
  expect_identical(names(crb$spatial), c("section1", "section2"))
  s1 <- crb$getSpatialData("section1", FALSE)
  s2 <- crb$getSpatialData("section2", FALSE)
  expect_equal(c(nrow(s1$coordinates), nrow(s2$coordinates)), c(50, 49))
  ## the same coordinates as the direct conversion
  direct <- readCerebro(quiet(convertH5adToCerebro(
    fixture("small_visium.h5ad"),
    withr::local_tempdir(),
    groups = c("library_id", "layer"),
    viewer_binary = "never",
    verbose = FALSE
  )))
  d1 <- direct$getSpatialData("spatial [section1]", FALSE)
  expect_equal(
    s1$coordinates[order(rownames(s1$coordinates)), c("x", "y")],
    d1$coordinates[order(rownames(d1$coordinates)), c("x", "y")]
  )
  ## pictures are not embedded (the Builder only takes external ones) but are kept
  expect_length(s1$histology_images, 0L)
})

test_that("tissue pictures stay with their section on the Seurat object", {
  sce <- quiet(readH5adAsSCE(fixture("small_visium.h5ad")))
  seurat <- convertSCEToSeurat(sce)
  expect_identical(SeuratObject::Images(seurat), c("section1", "section2"))
  expect_null(seurat@misc$cerebro_spatial_images)
  expect_identical(
    names(seurat@misc$cerebro_source_images),
    c("section1", "section2")
  )
  expect_identical(
    seurat@misc$cerebro_source_images$section1$hires$histology_image_bounds,
    sce@metadata$spatial_images$section1$hires$histology_image_bounds
  )
})

test_that("tissue pictures that come with the file become Builder images and ship with the app", {
  skip_if_not_installed("qs2")
  skip_if_not_installed("png")
  sce <- quiet(readH5adAsSCE(fixture("small_visium.h5ad")))
  SingleCellExperiment::reducedDim(
    sce,
    "UMAP"
  ) <- SingleCellExperiment::reducedDim(sce, "spatial") / 1000
  dir <- withr::local_tempdir()
  path <- file.path(dir, "visium.rds")
  saveRDS(sce, path)

  ## the import worker's side: the bytes of the pictures cross over, nothing else
  inspected <- quiet(builder_adapter_inspect(builder_seurat_file_adapter(path)))
  payload <- inspected$source_images
  expect_identical(names(payload), c("section1", "section2"))
  expect_identical(names(payload$section1), "hires")
  expect_identical(names(payload$section2), "lowres")
  expect_identical(rawToChar(payload$section1$hires$bytes[2:4]), "PNG")

  ## the main process's side: files and records like an upload's
  images <- builder_source_image_settings(payload, file.path(dir, "images"))
  record <- images$section1$hires
  expect_true(file.exists(record$source_path))
  ## the spots are already upright (y = -pxl_row): the picture needs no flip
  expect_false(record$flip_y)
  expect_false(record$source_registration$flip_y)
  expect_identical(record$section_id, "section1")
  expect_identical(record$image_label, "hires")
  expect_equal(record$base_bounds, payload$section1$hires$bounds)
  expect_identical(
    record$source_content_md5,
    unname(as.character(tools::md5sum(record$source_path)))
  )

  ## and the plan accepts them and the built app carries them
  entry <- builder_e2e_entry(list(
    id = "visium",
    label = "visium",
    make = function() list(object = inspected$object)
  ))
  entry$settings$images <- images
  snapshot <- builder_snapshot_seurat(
    inspected$object,
    file.path(dir, "snapshot"),
    available_bytes = 2^40
  )
  entry$snapshot <- snapshot
  plan <- builder_freeze_plan(
    list(entry),
    file.path(dir, "release"),
    make_app = TRUE,
    app_options = list(launch_browser = FALSE)
  )
  expect_null(plan$error)
  stage <- file.path(dir, "stage")
  dir.create(stage)
  result <- quiet(builder_execute_plan(plan, stage, list(visium = snapshot)))
  expect_identical(result$state, "success", info = result$error %||% "")
  assets <- list.files(file.path(result$app_dir, "spatial-assets"))
  expect_length(assets, 2L)
  expect_true(all(endsWith(assets, ".png")))
})

## ---------------------------------------------------------------------------
## SpatialData (as a zip) and antibody features
## ---------------------------------------------------------------------------

zip_store <- function(store, zip_file) {
  skip_if_not_installed("zip")
  withr::with_dir(
    dirname(store),
    zip::zip(zip_file, basename(store), mode = "mirror")
  )
  zip_file
}

test_that("a SpatialData store as a .zip is a Builder source and builds one section per region", {
  skip_if_not_installed("qs2")
  skip_if_not_installed("arrow")
  skip_if_not_installed("png")
  zip_file <- zip_store(
    normalizePath(fixture("small_sd_visium.zarr")),
    file.path(withr::local_tempdir(), "visium.zarr.zip")
  )
  expect_identical(builder_match_format(zip_file)$id, "spatialdata")

  adapter <- builder_seurat_file_adapter(zip_file)
  inspected <- quiet(builder_adapter_inspect(adapter))
  expect_s3_class(inspected$profile, "builder_dataset_profile")
  expect_equal(inspected$profile$identity$cells$count, 54)
  expect_identical(names(inspected$source_images), c("sec1", "sec2"))

  built <- build_through_builder(zip_file, "spatialdata_visium")
  expect_identical(names(built$crb$spatial), c("sec1", "sec2"))
  expect_equal(nrow(built$crb$getSpatialData("sec1", FALSE)$coordinates), 30)
})

test_that("a SpatialData zip and an h5mu file without an extension are read by content", {
  skip_if_not_installed("arrow")
  zip_file <- zip_store(
    normalizePath(fixture("small_sd_visium.zarr")),
    file.path(withr::local_tempdir(), "visium.zarr.zip")
  )
  bare_zip <- file.path(withr::local_tempdir(), "visium_store")
  file.copy(zip_file, bare_zip)
  expect_identical(builder_match_format(bare_zip)$id, "spatialdata")
  inspected <- quiet(builder_adapter_inspect(
    builder_seurat_file_adapter(bare_zip)
  ))
  expect_equal(inspected$profile$identity$cells$count, 54)

  bare_h5mu <- file.path(withr::local_tempdir(), "cite_seq")
  file.copy(fixture("small_mudata.h5mu"), bare_h5mu)
  expect_identical(builder_match_format(bare_h5mu)$id, "h5mu")
  from_bare <- quiet(builder_read_object(bare_h5mu))
  from_named <- quiet(builder_read_object(fixture("small_mudata.h5mu")))
  expect_null(from_bare$error)
  expect_identical(rownames(from_bare$object), rownames(from_named$object))
})

test_that("a zip that holds no SpatialData store is refused with a clear message", {
  skip_if_not_installed("zip")
  skip_if_not_installed("arrow")
  dir <- withr::local_tempdir()
  writeLines("hello", file.path(dir, "note.txt"))
  zip_file <- file.path(withr::local_tempdir(), "other.zip")
  withr::with_dir(dir, zip::zip(zip_file, "note.txt"))
  expect_match(builder_read_object(zip_file)$error, "no SpatialData store")
})

test_that("antibody features of an h5mu file reach the .crb through the Builder", {
  skip_if_not_installed("qs2")
  built <- build_through_builder(fixture("small_mudata.h5mu"), "h5mu_cite")
  genes <- built$crb$getGeneNames()
  expect_equal(length(genes), 60 + 4)
  expect_identical(genes[grepl("^prot:", genes)], paste0("prot:P", 0:3))
})

test_that("a SingleCellExperiment's ADT alternative experiment is added, spike-ins are not", {
  sce <- quiet(readH5adAsSCE(
    fixture("small_mudata.h5mu"),
    modality = "gex",
    extra_modalities = "prot"
  ))
  SingleCellExperiment::altExp(sce, "ADT") <- SingleCellExperiment::altExp(
    sce,
    "prot"
  )
  SingleCellExperiment::altExp(sce, "ERCC") <- SingleCellExperiment::altExp(
    sce,
    "prot"
  )
  SingleCellExperiment::altExp(sce, "prot") <- NULL
  expect_identical(builder_extra_feature_names(sce), "ADT")
  seurat <- quiet(convertSCEToSeurat(
    sce,
    extra_features = builder_extra_feature_names(sce)
  ))
  expect_equal(sum(grepl("^ADT:", rownames(seurat))), 4)
  expect_equal(sum(grepl("^ERCC:", rownames(seurat))), 0)
  ## without the argument nothing is added
  expect_equal(nrow(quiet(convertSCEToSeurat(sce))), 60)
})

test_that("section names, picture keys and library ids agree after conversion", {
  section_sce <- function(library_id = NULL, images = NULL) {
    counts <- matrix(
      1:24,
      nrow = 3L,
      dimnames = list(paste0("g", 1:3), paste0("c", 1:8))
    )
    sce <- SingleCellExperiment::SingleCellExperiment(
      assays = list(counts = counts)
    )
    SingleCellExperiment::reducedDim(sce, "spatial") <- cbind(
      x = as.numeric(1:8),
      y = as.numeric(8:1)
    )
    if (!is.null(library_id)) {
      sce$library_id <- library_id
    }
    sce@metadata$spatial_images <- images
    sce
  }
  picture <- function(id) list(hires = list(id = id))

  numbers <- convertSCEToSeurat(
    section_sce(
      rep(c("1", "2"), each = 4L),
      list(`1` = picture(1), `2` = picture(2))
    ),
    verbose = FALSE
  )
  expect_identical(SeuratObject::Images(numbers), c("X1", "X2"))
  expect_identical(names(numbers@misc$cerebro_source_images), c("X1", "X2"))
  expect_identical(numbers@misc$cerebro_source_images$X2, picture(2))

  spaced <- convertSCEToSeurat(
    section_sce(
      rep(c("sec 1", "sec-2"), each = 4L),
      list(`sec 1` = picture(1), `sec-2` = picture(2))
    ),
    verbose = FALSE
  )
  expect_identical(SeuratObject::Images(spaced), c("sec.1", "sec.2"))
  expect_identical(
    names(spaced@misc$cerebro_source_images),
    SeuratObject::Images(spaced)
  )

  unnamed <- convertSCEToSeurat(
    section_sce(images = list(picture(1))),
    verbose = FALSE
  )
  expect_identical(SeuratObject::Images(unnamed), "spatial")
  expect_identical(
    unnamed@misc$cerebro_source_images,
    list(spatial = picture(1))
  )

  expect_error(
    convertSCEToSeurat(
      section_sce(c(rep("A", 4L), NA, rep("B", 3L))),
      verbose = FALSE
    ),
    "`library_id` is missing for 1 of 8 cells"
  )
})

test_that("a metadata-only import builds the same CRB as a full import", {
  skip_if_not_installed("qs2")
  build_with <- function(bytes, id) {
    withr::with_options(
      list(cerebro.builder.h5ad_metadata_only_bytes = bytes),
      build_through_builder(fixture("small_csr.h5ad"), id)
    )
  }
  shell <- build_with(0, "h5ad_deferred")
  full <- build_with(Inf, "h5ad_full")
  ## The shell's snapshot holds no matrix values; the Build read the file.
  expect_false(is.null(
    quiet(builder_read_object(
      fixture("small_csr.h5ad"),
      metadata_only = TRUE
    ))$object@misc$.cerebro_deferred_h5ad
  ))
  expect_identical(shell$entry$settings$layer, full$entry$settings$layer)
  expect_identical(shell$crb$getCellNames(), full$crb$getCellNames())
  expect_identical(shell$crb$getGroups(), full$crb$getGroups())
  expect_identical(shell$crb$getMetaData(), full$crb$getMetaData())
  expect_identical(
    shell$crb$availableProjections(),
    full$crb$availableProjections()
  )
  for (projection in full$crb$availableProjections()) {
    expect_identical(
      shell$crb$getProjection(projection),
      full$crb$getProjection(projection)
    )
  }
  expect_identical(
    shell$crb$getExpressionMatrix(),
    full$crb$getExpressionMatrix()
  )
})

test_that("a streamed expression file builds the same CRB as a full import", {
  skip_if_not_installed("qs2")
  skip_if_not_installed("HDF5Array")
  h5_backend <- function(entry) {
    entry$settings$expression_backend <- "h5"
    entry
  }
  seen <- new.env()
  seen$paths <- character()
  build_with <- function(bytes, id) {
    built <- withr::with_options(
      list(cerebro.builder.h5ad_metadata_only_bytes = bytes),
      build_through_builder(
        fixture("small_csr.h5ad"),
        id,
        configure = h5_backend
      )
    )
    ## Read everything compared while the build folder still exists.
    crb <- readCerebro(built$result$built[[1L]])
    list(
      backend = crb$getExpressionBackend()$type,
      cells = crb$getCellNames(),
      groups = crb$getGroups(),
      metadata = crb$getMetaData(),
      projections = stats::setNames(
        lapply(crb$availableProjections(), crb$getProjection),
        crb$availableProjections()
      ),
      expression = as.matrix(crb$getExpressionMatrix())
    )
  }
  trace(
    ".h5adStreamWriteTENx",
    where = asNamespace("CerebroNexus"),
    tracer = bquote(assign(
      "paths",
      c(get("paths", envir = .(seen)), source$path),
      envir = .(seen)
    )),
    print = FALSE
  )
  withr::defer(untrace(
    ".h5adStreamWriteTENx",
    where = asNamespace("CerebroNexus")
  ))
  shell <- build_with(0, "h5ad_streamed")
  ## The shell's expression file was written from the h5ad's X, the
  ## log-normalised values that are the data layer beside the counts layer.
  expect_identical(seen$paths, "X")
  full <- build_with(Inf, "h5ad_full_h5")
  expect_identical(seen$paths, "X")

  expect_identical(shell$backend, "h5")
  expect_identical(full$backend, "h5")
  for (part in c("cells", "groups", "metadata", "projections", "expression")) {
    expect_identical(shell[[part]], full[[part]], info = part)
  }
  expect_gt(sum(full$expression), 0)
})

test_that("the Build verifies its Viewer Pack once, not twice", {
  skip_if_not_installed("qs2")
  options_before <- get(".builder_viewer_pack_options", envir = globalenv())
  assign(
    ".builder_viewer_pack_options",
    list(mode = "always", threshold = 0L),
    envir = globalenv()
  )
  withr::defer(assign(
    ".builder_viewer_pack_options",
    options_before,
    envir = globalenv()
  ))
  seen <- new.env()
  seen$reused <- logical()
  trace(
    ".viewerPackValidatedBefore",
    where = asNamespace("CerebroNexus"),
    exit = bquote(assign(
      "reused",
      c(get("reused", envir = .(seen)), !is.null(returnValue())),
      envir = .(seen)
    )),
    print = FALSE
  )
  withr::defer(untrace(
    ".viewerPackValidatedBefore",
    where = asNamespace("CerebroNexus")
  ))
  built <- build_through_builder(fixture("small_csr.h5ad"), "h5ad_pack")
  expect_true(dir.exists(sub("[.]crb$", ".viewer", built$result$built[[1L]])))
  ## The export validated the pack in full; the Build's check reused it.
  expect_identical(seen$reused, TRUE)
})
