## Visium data as a user of Seurat or SpatialExperiment holds it, with no
## conversion of ours in between: the Builder reads the positions, the scale
## factors and the tissue picture where those packages keep them.

skip_if_not_installed("SeuratObject")
skip_if_not_installed("Seurat")
skip_if_not_installed("png")

## A Space Ranger `spatial/` folder: three spots in full-resolution pixels
## (column, row), the scale factors and a picture of `width` x `height` pixels.
visium_spatial_dir <- function(width = 60L, height = 40L, scale = 0.25) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  writeLines(
    c(
      "AAA-1,1,0,0,50,100",
      "CCC-1,1,0,2,150,300",
      "GGG-1,1,1,1,350,500"
    ),
    file.path(dir, "tissue_positions_list.csv")
  )
  writeLines(
    sprintf(
      paste0(
        '{"tissue_hires_scalef": %s, "tissue_lowres_scalef": 0.1, ',
        '"fiducial_diameter_fullres": 30, "spot_diameter_fullres": 20}'
      ),
      scale
    ),
    file.path(dir, "scalefactors_json.json")
  )
  picture <- array(
    seq(0.2, 0.8, length.out = width * height * 3L),
    c(height, width, 3L)
  )
  png::writePNG(picture, file.path(dir, "tissue_lowres_image.png"))
  png::writePNG(picture, file.path(dir, "tissue_hires_image.png"))
  dir
}

## What Load10X_Spatial() builds from such a folder and a count matrix.
visium_seurat <- function(dir, image_name, slice = "slice1") {
  counts <- Matrix::sparseMatrix(
    i = c(1, 2, 1, 2),
    j = c(1, 1, 3, 2),
    x = c(3, 1, 4, 2),
    dims = c(2L, 3L),
    dimnames = list(c("g1", "g2"), c("AAA-1", "CCC-1", "GGG-1"))
  )
  object <- SeuratObject::CreateSeuratObject(counts, assay = "Spatial")
  object$group <- c("a", "b", "a")
  object[["umap"]] <- SeuratObject::CreateDimReducObject(
    embeddings = matrix(
      c(1, 2, 3, 3, 2, 1),
      ncol = 2L,
      dimnames = list(colnames(object), c("UMAP_1", "UMAP_2"))
    ),
    key = "UMAP_",
    assay = "Spatial"
  )
  image <- Seurat::Read10X_Image(dir, image.name = image_name, slice = slice)
  image <- image[SeuratObject::Cells(object)]
  SeuratObject::DefaultAssay(image) <- "Spatial"
  object[[slice]] <- image
  object
}

test_that("the picture of a Visium slice is the one whose scale fits the spots", {
  ## a 60 x 40 picture holds spots up to column 500, row 350 at scale 0.1; at
  ## 0.25 they would lie far outside it
  dir <- visium_spatial_dir(60L, 40L, scale = 0.25)
  image <- visium_seurat(dir, "tissue_lowres_image.png")[["slice1"]]
  picture <- .seuratVisiumPicture(
    image,
    x = c(100, 300, 500),
    y = c(50, 150, 350)
  )
  expect_named(picture, "lowres")
  expect_equal(
    picture$lowres$histology_image_bounds,
    c(xmin = 0, xmax = 600, ymin = -400, ymax = 0)
  )
  ## the same spots on a picture 2.5 times larger belong to the hires scale
  dir <- visium_spatial_dir(150L, 100L, scale = 0.25)
  image <- visium_seurat(dir, "tissue_hires_image.png")[["slice1"]]
  picture <- .seuratVisiumPicture(
    image,
    x = c(100, 300, 500),
    y = c(50, 150, 350)
  )
  expect_named(picture, "hires")
  expect_equal(
    picture$hires$histology_image_bounds,
    c(xmin = 0, xmax = 600, ymin = -400, ymax = 0)
  )
  ## spots that fit neither scale leave the slice without a picture
  expect_null(.seuratVisiumPicture(image, x = c(100, 9000), y = c(50, 350)))
})

test_that("exportFromSeurat draws a Visium slice the way up it was imaged, with its picture", {
  dir <- visium_spatial_dir()
  object <- visium_seurat(dir, "tissue_lowres_image.png")
  file <- file.path(withr::local_tempdir(), "visium.crb")
  suppressMessages(exportFromSeurat(
    object,
    assay = "Spatial",
    slot = "counts",
    file = file,
    experiment_name = "visium",
    organism = "hg",
    groups = "group",
    nUMI = "nCount_Spatial",
    nGene = "nFeature_Spatial",
    verbose = FALSE
  ))
  entry <- readCerebro(file)$getSpatialData("slice1")
  expect_equal(entry$coordinates$x, c(100, 300, 500))
  expect_equal(entry$coordinates$y, -c(50, 150, 350))
  expect_identical(entry$coordinate_frame, "pixels_y_negated")
  picture <- entry$histology_images$lowres
  expect_equal(
    unname(picture$histology_image_bounds),
    c(0, 600, -400, 0)
  )
  expect_match(picture$histology_image, "^data:image/png;base64,")
})

test_that("declared Visium image bounds follow the y-negated pixel frame", {
  dir <- visium_spatial_dir()
  object <- visium_seurat(dir, "tissue_lowres_image.png")
  file <- file.path(withr::local_tempdir(), "visium-bounds.crb")
  suppressMessages(exportFromSeurat(
    object,
    assay = "Spatial",
    slot = "counts",
    file = file,
    experiment_name = "visium",
    organism = "hg",
    groups = "group",
    nUMI = "nCount_Spatial",
    nGene = "nFeature_Spatial",
    spatial_images = list(
      slice1 = list(
        photo = list(
          path = file.path(dir, "tissue_lowres_image.png"),
          bounds = c(xmin = 0, xmax = 600, ymin = 0, ymax = 400)
        )
      )
    ),
    verbose = FALSE
  ))
  entry <- readCerebro(file)$getSpatialData("slice1")
  expect_equal(
    unname(entry$histology_images$photo$histology_image_bounds),
    c(0, 600, -400, 0)
  )
})

test_that("only identity transforms retain the native Visium frame and picture", {
  dir <- visium_spatial_dir()
  object <- visium_seurat(dir, "tissue_lowres_image.png")
  file <- file.path(withr::local_tempdir(), "visium-transform.crb")
  export <- function(angle, scale = 1) {
    suppressMessages(exportFromSeurat(
      object,
      assay = "Spatial",
      slot = "counts",
      file = file,
      experiment_name = "visium",
      organism = "hg",
      groups = "group",
      nUMI = "nCount_Spatial",
      nGene = "nFeature_Spatial",
      spatial_coordinate_transforms = list(
        slice1 = list(rotation_degrees = angle, scale = scale)
      ),
      verbose = FALSE
    ))
    readCerebro(file)$getSpatialData("slice1")
  }
  entry <- export(0)
  expect_equal(entry$coordinates$y, -c(50, 150, 350))
  expect_identical(entry$coordinate_frame, "pixels_y_negated")
  expect_length(entry$histology_images, 1L)
  for (moved in list(export(90), export(180), export(0, 2))) {
    expect_null(moved$coordinate_frame)
    expect_length(moved$histology_images, 0L)
  }
})

test_that("a Visium slice enters the Builder as a section with its picture", {
  dir <- visium_spatial_dir()
  object <- visium_seurat(dir, "tissue_lowres_image.png")
  sections <- .seuratVisiumToSections(object)
  expect_s4_class(sections[["slice1"]], "FOV")
  coordinates <- SeuratObject::GetTissueCoordinates(sections[["slice1"]])
  expect_equal(coordinates$y, -c(50, 150, 350))
  expect_identical(
    sections@misc$spatial_coordinate_frame,
    c(slice1 = "pixels_y_negated")
  )
  expect_equal(
    unname(
      sections@misc$cerebro_source_images$slice1$lowres$histology_image_bounds
    ),
    c(0, 600, -400, 0)
  )
  ## an object without Visium slices is left as it is
  plain <- SeuratObject::CreateSeuratObject(
    Matrix::sparseMatrix(
      i = 1,
      j = 1,
      x = 1,
      dims = c(1L, 1L),
      dimnames = list("g", "c")
    )
  )
  expect_identical(.seuratVisiumToSections(plain)@misc, plain@misc)
})

test_that("a Visium SpatialExperiment gives its spots and pictures to the Builder", {
  skip_if_not_installed("SpatialExperiment")
  skip_if_not_installed("SingleCellExperiment")
  dir <- visium_spatial_dir()
  counts <- Matrix::sparseMatrix(
    i = c(1, 2, 1, 2),
    j = c(1, 1, 3, 2),
    x = c(3, 1, 4, 2),
    dims = c(2L, 3L),
    dimnames = list(c("g1", "g2"), c("AAA-1", "CCC-1", "GGG-1"))
  )
  spe <- SpatialExperiment::SpatialExperiment(
    assays = list(counts = counts, logcounts = log1p(counts)),
    colData = S4Vectors::DataFrame(
      sample_id = rep("s1", 3L),
      row.names = colnames(counts)
    ),
    spatialCoords = cbind(
      pxl_col_in_fullres = c(100, 300, 500),
      pxl_row_in_fullres = c(50, 150, 350)
    )
  )
  spe <- SpatialExperiment::addImg(
    spe,
    imageSource = file.path(dir, "tissue_lowres_image.png"),
    scaleFactor = 0.1,
    sample_id = "s1",
    image_id = "lowres"
  )
  seurat <- convertSCEToSeurat(spe)
  expect_identical(SeuratObject::Images(seurat), "s1")
  coordinates <- SeuratObject::GetTissueCoordinates(seurat[["s1"]])
  expect_equal(coordinates$x, c(100, 300, 500))
  expect_equal(coordinates$y, -c(50, 150, 350))
  expect_identical(
    seurat@misc$spatial_coordinate_frame,
    c(s1 = "pixels_y_negated")
  )
  picture <- seurat@misc$cerebro_source_images$s1$lowres
  expect_equal(
    unname(picture$histology_image_bounds),
    c(0, 600, -400, 0)
  )
  expect_match(picture$histology_image, "^data:image/png;base64,")

  ## without pictures the frame of the coordinates is not known: the spots
  ## stay as they are
  bare <- SpatialExperiment::SpatialExperiment(
    assays = list(counts = counts),
    spatialCoords = cbind(x = c(1, 2, 3), y = c(3, 2, 1))
  )
  seurat <- convertSCEToSeurat(bare)
  expect_length(SeuratObject::Images(seurat), 1L)
  expect_equal(
    SeuratObject::GetTissueCoordinates(seurat[[SeuratObject::Images(
      seurat
    )]])$y,
    c(3, 2, 1)
  )
  expect_null(seurat@misc$spatial_coordinate_frame)
  expect_null(seurat@misc$cerebro_source_images)
})

test_that("log-normalised values in X are the data layer when the counts are a layer", {
  skip_if_not_installed("SingleCellExperiment")
  counts <- Matrix::sparseMatrix(
    i = c(1, 2, 1),
    j = c(1, 1, 2),
    x = c(3, 1, 4),
    dims = c(2L, 2L),
    dimnames = list(c("g1", "g2"), c("c1", "c2"))
  )
  logged <- counts
  logged@x <- log1p(logged@x)
  sce <- SingleCellExperiment::SingleCellExperiment(
    assays = list(X = logged, counts = counts)
  )
  seurat <- convertSCEToSeurat(sce)
  expect_setequal(SeuratObject::Layers(seurat), c("counts", "data"))
  expect_equal(
    as.numeric(SeuratObject::LayerData(seurat, layer = "data")["g1", "c1"]),
    log1p(3)
  )
  expect_equal(
    as.numeric(SeuratObject::LayerData(seurat, layer = "counts")["g1", "c1"]),
    3
  )
})

test_that("the Builder reads a Seurat object's Visium slices as sections with pictures", {
  skip_on_cran()
  reader <- new.env(parent = globalenv())
  builder_repo_source("io.R", local = reader)
  dir <- visium_spatial_dir()
  path <- file.path(withr::local_tempdir(), "visium.rds")
  saveRDS(visium_seurat(dir, "tissue_lowres_image.png"), path)
  read <- reader$builder_read_object(path)
  expect_null(read$error)
  expect_true(read$converted)
  expect_s4_class(read$object[["slice1"]], "FOV")
  expect_equal(
    SeuratObject::GetTissueCoordinates(read$object[["slice1"]])$y,
    -c(50, 150, 350)
  )
  expect_named(read$object@misc$cerebro_source_images, "slice1")

  ## an object without Visium slices is not marked as converted
  plain <- file.path(dirname(path), "plain.rds")
  saveRDS(
    SeuratObject::CreateSeuratObject(
      Matrix::sparseMatrix(
        i = 1,
        j = 1,
        x = 1,
        dims = c(1L, 1L),
        dimnames = list("g", "c")
      )
    ),
    plain
  )
  expect_false(reader$builder_read_object(plain)$converted)
})

test_that("a Seurat file with Visium slices is not snapshotted as the file itself", {
  skip_on_cran()
  builder <- new.env(parent = globalenv())
  builder_repo_source("io.R", local = builder)
  builder_profile_source_runtime(local = builder)
  builder_repo_source("inspect.R", local = builder)
  builder_repo_source("adapters.R", local = builder)
  dir <- visium_spatial_dir()
  folder <- withr::local_tempdir()
  visium <- file.path(folder, "visium.rds")
  saveRDS(visium_seurat(dir, "tissue_lowres_image.png"), visium)
  plain <- file.path(folder, "plain.rds")
  saveRDS(
    SeuratObject::CreateSeuratObject(
      Matrix::sparseMatrix(
        i = 1,
        j = 1,
        x = 1,
        dims = c(1L, 1L),
        dimnames = list("g", "c")
      )
    ),
    plain
  )
  load <- function(path) {
    suppressMessages(
      builder$.builder_adapter_load(builder$builder_seurat_file_adapter(path))
    )
  }
  ## The file as it is would give the section its spots upside down again:
  ## the snapshot is written from the converted object.
  expect_null(load(visium)$snapshot_source)
  expect_false(is.null(load(plain)$snapshot_source))
})
