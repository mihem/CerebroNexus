## Visium sections as the objects of R users keep them: Seurat (Load10X_Spatial)
## and SpatialExperiment (read10xVisium), and the coordinate systems of a
## spatialdata-io store. Each is read where the object keeps its spots and
## pictures, into the frame of R/spatial_image_frame.R.

## A Seurat object with one Visium slice of three spots, built as Load10X_Spatial
## does: from the files of a Space Ranger `spatial/` folder.
visium_seurat_fixture <- function() {
  skip_if_not_installed("Seurat")
  skip_if_not_installed("png")
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(dir, "spatial"))
  picture <- array(0.5, c(100L, 120L, 3L))
  png::writePNG(picture, file.path(dir, "spatial", "tissue_hires_image.png"))
  writeLines(
    paste0(
      '{"tissue_hires_scalef": 0.1, "tissue_lowres_scalef": 0.05, ',
      '"spot_diameter_fullres": 30, "fiducial_diameter_fullres": 50}'
    ),
    file.path(dir, "spatial", "scalefactors_json.json")
  )
  positions <- data.frame(
    barcode = paste0(c("AAA", "CCC", "GGG"), "-1"),
    in_tissue = 1L,
    array_row = 0:2,
    array_col = 0:2,
    pxl_row_in_fullres = c(100, 300, 500),
    pxl_col_in_fullres = c(200, 400, 600)
  )
  utils::write.table(
    positions,
    file.path(dir, "spatial", "tissue_positions.csv"),
    sep = ",",
    row.names = FALSE,
    quote = FALSE
  )
  slice <- suppressWarnings(Seurat::Read10X_Image(
    file.path(dir, "spatial"),
    image.name = "tissue_hires_image.png",
    filter.matrix = FALSE
  ))
  counts <- Matrix::Matrix(
    matrix(
      c(1, 0, 2, 0, 3, 1, 1, 1, 0),
      3L,
      3L,
      dimnames = list(c("g1", "g2", "g3"), positions$barcode)
    ),
    sparse = TRUE
  )
  object <- SeuratObject::CreateSeuratObject(counts)
  slice <- slice[SeuratObject::Cells(object)]
  SeuratObject::DefaultAssay(slice) <- "RNA"
  object[["slice1"]] <- slice
  object
}

test_that("the scale factor of a picture is the one that fits the spots", {
  spots <- cbind(c(5000, 23529), c(3839, 23287))
  factors <- list(hires = 0.0728, lowres = 0.0218)
  ## a 2000 px picture of a full-resolution image of about 27,000 px
  picked <- .visiumPickScale(factors, 2000, 1836, spots)
  expect_identical(picked$label, "hires")
  ## a 600 px picture of it: only the low-resolution factor reaches the spots
  picked <- .visiumPickScale(factors, 600, 550, spots)
  expect_identical(picked$label, "lowres")
  expect_equal(picked$scale, 0.0218)
  ## the factors are stored rounded: a spot a little past the edge still fits
  edge <- cbind(c(5000, 2000 / 0.0728 * 1.03), c(3839, 23287))
  expect_identical(.visiumPickScale(factors, 2000, 1836, edge)$label, "hires")
  ## none reaches them
  expect_null(.visiumPickScale(list(hires = 0.0728), 600, 550, spots))
  expect_null(.visiumPickScale(list(), 600, 550, spots))
})

test_that("a Seurat Visium slice becomes a section with its spots and picture", {
  object <- visium_seurat_fixture()
  sections <- .seuratVisiumToSections(object)

  xy <- SeuratObject::GetTissueCoordinates(sections, image = "slice1")
  ## (pixel column, -pixel row)
  expect_equal(xy$x, c(200, 400, 600))
  expect_equal(xy$y, c(-100, -300, -500))
  expect_identical(
    unname(sections@misc$spatial_coordinate_frame[["slice1"]]),
    .spatialPixelFrame()
  )

  picture <- sections@misc$cerebro_source_images$slice1$hires
  expect_identical(picture$image_label, "hires")
  expect_match(picture$histology_image, "^data:image/png;base64,")
  ## a 120 x 100 px picture at scale 0.1: 1200 x 1000 full-resolution px
  expect_equal(
    picture$histology_image_bounds,
    c(xmin = 0, xmax = 1200, ymin = -1000, ymax = 0)
  )
  ## every spot lies on the picture
  expect_true(all(
    xy$x >= 0 & xy$x <= 1200 & xy$y >= -1000 & xy$y <= 0
  ))
})

test_that("the Builder reads a Seurat Visium file as sections and says it converted it", {
  skip_if_not_installed("Seurat")
  builder_repo_source("io.R", local = environment())
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(visium_seurat_fixture(), path)

  read <- builder_read_object(path)
  expect_null(read$error)
  expect_true(read$converted)
  expect_named(read$object@misc$cerebro_source_images, "slice1")
})

test_that("a SpatialExperiment becomes sections with its pictures", {
  skip_if_not_installed("SpatialExperiment")
  skip_if_not_installed("SingleCellExperiment")
  skip_if_not_installed("SeuratObject")
  skip_if_not_installed("png")
  dir <- withr::local_tempdir()
  file <- file.path(dir, "hires.png")
  png::writePNG(array(0.5, c(100L, 120L, 3L)), file)
  cells <- paste0("c", 1:4)
  counts <- matrix(
    c(1, 0, 2, 3, 0, 1, 1, 1),
    2L,
    4L,
    dimnames = list(c("g1", "g2"), cells)
  )
  spe <- SpatialExperiment::SpatialExperiment(
    assays = list(counts = counts),
    colData = S4Vectors::DataFrame(
      sample_id = c("s1", "s1", "s2", "s2"),
      row.names = cells
    ),
    spatialCoords = cbind(
      pxl_col_in_fullres = c(200, 400, 300, 600),
      pxl_row_in_fullres = c(100, 300, 200, 500)
    )
  )
  for (sample in c("s1", "s2")) {
    spe <- SpatialExperiment::addImg(
      spe,
      imageSource = file,
      scaleFactor = 0.1,
      sample_id = sample,
      image_id = "hires",
      load = TRUE
    )
  }

  sce <- .spatialExperimentAsSCE(spe)
  expect_s4_class(sce, "SingleCellExperiment")
  expect_false(methods::is(sce, "SpatialExperiment"))
  expect_equal(
    unname(SingleCellExperiment::reducedDim(sce, "spatial")),
    cbind(c(200, 400, 300, 600), -c(100, 300, 200, 500))
  )
  expect_identical(
    SummarizedExperiment::colData(sce)$library_id,
    c("s1", "s1", "s2", "s2")
  )
  expect_identical(sce@metadata$spatial_coordinate_frame, .spatialPixelFrame())
  expect_named(sce@metadata$spatial_images, c("s1", "s2"))
  expect_equal(
    sce@metadata$spatial_images$s1$hires$histology_image_bounds,
    c(xmin = 0, xmax = 1200, ymin = -1000, ymax = 0)
  )

  seurat <- convertSCEToSeurat(spe)
  expect_identical(names(seurat@images), c("s1", "s2"))
  expect_named(seurat@misc$cerebro_source_images, c("s1", "s2"))
  expect_identical(
    unname(seurat@misc$spatial_coordinate_frame),
    rep(.spatialPixelFrame(), 2L)
  )
})

test_that("a section column replaces no other `library_id` column silently", {
  skip_if_not_installed("SpatialExperiment")
  cells <- c("a", "b", "c", "d")
  counts <- Matrix::sparseMatrix(
    i = c(1L, 2L, 1L, 2L),
    j = 1:4,
    x = 1,
    dims = c(2L, 4L),
    dimnames = list(c("g1", "g2"), cells)
  )
  spe <- function(libraries) {
    SpatialExperiment::SpatialExperiment(
      assays = list(counts = counts),
      colData = S4Vectors::DataFrame(
        sample_id = c("s1", "s1", "s2", "s2"),
        library_id = libraries,
        row.names = cells
      ),
      spatialCoords = cbind(x = 1:4, y = 1:4)
    )
  }
  lanes <- c("lane1", "lane2", "lane1", "lane2")
  expect_message(sce <- .spatialExperimentAsSCE(spe(lanes)), "is kept as")
  expect_identical(sce$library_id, c("s1", "s1", "s2", "s2"))
  expect_identical(sce$library_id_original, lanes)

  expect_silent(
    same <- .spatialExperimentAsSCE(spe(c("s1", "s1", "s2", "s2")))
  )
  expect_null(same$library_id_original)
})

test_that("a SpatialExperiment without pictures keeps its coordinates", {
  skip_if_not_installed("SpatialExperiment")
  counts <- matrix(
    c(1, 0, 2, 3),
    2L,
    2L,
    dimnames = list(c("g1", "g2"), c("a", "b"))
  )
  spe <- SpatialExperiment::SpatialExperiment(
    assays = list(counts = counts),
    spatialCoords = cbind(x = c(1, 2), y = c(5, 6))
  )
  sce <- .spatialExperimentAsSCE(spe)
  expect_equal(
    unname(SingleCellExperiment::reducedDim(sce, "spatial")),
    cbind(c(1, 2), c(5, 6))
  )
  expect_null(sce@metadata$spatial_coordinate_frame)
})

test_that("a SpatialData element in several coordinate systems has one placement per system", {
  entry <- function(name, scale) {
    list(
      type = "scale",
      scale = c(scale, scale),
      input = list(name = "xy"),
      output = list(name = name)
    )
  }
  systems <- .sdSystems(
    list(
      list(type = "identity", output = list(name = "Anterior_1")),
      entry("Anterior_1_downscaled_hires", 0.17),
      entry("Anterior_1_downscaled_lowres", 0.05)
    ),
    c("x", "y")
  )
  expect_named(
    systems,
    c(
      "Anterior_1",
      "Anterior_1_downscaled_hires",
      "Anterior_1_downscaled_lowres"
    )
  )
  expect_equal(systems$Anterior_1, diag(3))
  ## each system on its own, not the product of the ones before it
  expect_equal(systems$Anterior_1_downscaled_lowres[1:2, 1:2], diag(0.05, 2))
})

test_that("log-normalised values in X are the data layer when the counts are a layer", {
  skip_if_not_installed("SingleCellExperiment")
  skip_if_not_installed("SeuratObject")
  counts <- Matrix::Matrix(
    matrix(
      c(1, 0, 2, 3, 0, 1),
      2L,
      3L,
      dimnames = list(c("g1", "g2"), c("a", "b", "c"))
    ),
    sparse = TRUE
  )
  logged <- counts
  logged@x <- log1p(logged@x)
  sce <- SingleCellExperiment::SingleCellExperiment(
    assays = list(X = logged, counts = counts)
  )
  seurat <- convertSCEToSeurat(sce)
  expect_setequal(SeuratObject::Layers(seurat), c("counts", "data"))
  expect_equal(
    unname(as.matrix(SeuratObject::LayerData(seurat, "data"))),
    unname(as.matrix(logged))
  )
  expect_equal(
    unname(as.matrix(SeuratObject::LayerData(seurat, "counts"))),
    unname(as.matrix(counts))
  )

  ## an X of whole numbers is not a second matrix to keep
  sce <- SingleCellExperiment::SingleCellExperiment(
    assays = list(X = counts, counts = counts)
  )
  expect_identical(SeuratObject::Layers(convertSCEToSeurat(sce)), "counts")
})

test_that("the Builder finds an internal function of the package whether its code is global or installed", {
  builder_repo_source("io.R", local = environment())
  expect_identical(
    .builder_io_package_function(".spatialPixelFrame")(),
    "pixels_y_negated"
  )
  ## a worker started from a source tree has the package's code in the global
  ## environment: that copy is the one to use, not an installed namespace's
  assign(".spatialPixelFrame", function() "global", envir = globalenv())
  withr::defer(rm(".spatialPixelFrame", envir = globalenv()))
  expect_identical(
    .builder_io_package_function(".spatialPixelFrame")(),
    "global"
  )
  expect_error(.builder_io_package_function(".no_such_function"))
})

test_that("many spatial images go onto a Seurat object in one step, as one by one would", {
  skip_if_not_installed("SeuratObject")
  cells <- paste0("c", 1:9)
  counts <- Matrix::sparseMatrix(
    i = rep(1L, 9),
    j = 1:9,
    x = 1,
    dims = c(1L, 9L),
    dimnames = list("g", cells)
  )
  fov <- function(rows, key) {
    SeuratObject::CreateFOV(
      data.frame(x = seq_along(rows), y = -seq_along(rows), cell = cells[rows]),
      type = "centroids",
      assay = "RNA",
      key = key
    )
  }
  fovs <- list(
    a = fov(1:3, "section1_"),
    b = fov(4:6, "section2_"),
    c = fov(7:9, "section3_")
  )
  object <- SeuratObject::CreateSeuratObject(counts)
  slow <- object
  for (name in names(fovs)) {
    slow[[name]] <- fovs[[name]]
  }
  fast <- .attachSeuratImages(object, fovs)
  expect_identical(SeuratObject::Images(fast), SeuratObject::Images(slow))
  for (name in names(fovs)) {
    expect_identical(
      SeuratObject::GetTissueCoordinates(fast[[name]]),
      SeuratObject::GetTissueCoordinates(slow[[name]])
    )
    expect_identical(
      SeuratObject::Key(fast[[name]]),
      SeuratObject::Key(slow[[name]])
    )
  }
  ## an image of the name of an assay is refused, as `[[<-` refuses it
  expect_error(
    .attachSeuratImages(object, list(RNA = fov(1:3, "section9_"))),
    "already exists"
  )
  ## a name that is already an image is replaced
  again <- .attachSeuratImages(fast, list(a = fov(1:3, "section1_")))
  expect_identical(SeuratObject::Images(again), c("a", "b", "c"))
  expect_identical(.attachSeuratImages(object, list()), object)
})
