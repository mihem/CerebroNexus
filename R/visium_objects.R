## Visium sections read from the objects that R users keep them in.
##
## What every reader here hands on is what the h5ad reader hands on: the spots
## as (pixel column, -pixel row) of the full-resolution picture, and each
## section's tissue picture as a PNG data URI with the extent its scale factor
## gives it (R/spatial_image_frame.R). Each object keeps these in its own place:
##
## * Seurat (Load10X_Spatial): one VisiumV2 image per slice; the picture is its
##   `@image`, the scale factors `@scale.factors`, the spots
##   GetTissueCoordinates() (x = column, y = row).
## * SpatialExperiment (read10xVisium): spatialCoords() and imgData(), one row
##   per picture with its `scaleFactor`.

#' PNG data URI of a picture given as rows x columns x 3 values in [0, 1]
#' @keywords internal
#' @noRd
.visiumPictureUri <- function(pixels) {
  if (!requireNamespace("png", quietly = TRUE)) {
    stop("The 'png' package is needed to read tissue pictures.", call. = FALSE)
  }
  pixels[] <- pmin(pmax(as.numeric(pixels), 0), 1)
  .h5adImageDataUri(pixels)
}

#' The scale factor that places a picture over its spots
#'
#' A Seurat object does not say which of its scale factors its picture was made
#' with. The picture is the full-resolution image scaled down, so it must cover
#' every spot (to within 5%, as the factors are stored rounded); of the factors
#' that make it do so, the one that gives the smallest extent is the right one
#' (the other scale factor, made for a smaller picture, would stretch it far
#' past the spots).
#'
#' @param factors Named list or vector of candidate scale factors.
#' @param width,height The stored picture's size in pixels.
#' @param xy Spot coordinates in full-resolution pixels (column, row).
#' @return `list(label, scale)`, or NULL when no factor covers the spots.
#' @keywords internal
#' @noRd
.visiumPickScale <- function(factors, width, height, xy) {
  factors <- unlist(factors[intersect(c("hires", "lowres"), names(factors))])
  factors <- factors[is.finite(factors) & factors > 0]
  if (!length(factors) || !nrow(xy)) {
    return(NULL)
  }
  reach <- c(max(xy[, 1L], na.rm = TRUE), max(xy[, 2L], na.rm = TRUE))
  covers <- vapply(
    factors,
    function(scale) {
      1.05 * width / scale >= reach[[1L]] &&
        1.05 * height / scale >= reach[[2L]]
    },
    logical(1)
  )
  if (!any(covers)) {
    return(NULL)
  }
  factors <- factors[covers]
  best <- which.max(factors)
  list(label = names(factors)[[best]], scale = unname(factors[[best]]))
}

#' TRUE for the Visium slices of a Seurat object
#' @keywords internal
#' @noRd
.isSeuratVisiumImage <- function(image) {
  inherits(image, "VisiumV2")
}

#' Spatial images put on a Seurat object in one step
#'
#' `object[[name]] <- image` checks the whole object on every call, so putting
#' on the 59 sections of a 3.9-million-cell atlas one by one costs minutes: the
#' number of images times the number of cells. These images are made from the
#' object's own cells and have keys of their own, which is what those checks
#' are for, so they are put on together and the object is checked once. An
#' image that takes the name of an assay, reduction or graph goes the one-by-one
#' way, for the error it gives.
#' @param object A Seurat object.
#' @param images Named list of spatial images (an image of that name is
#'   replaced).
#' @return The object.
#' @keywords internal
#' @noRd
.attachSeuratImages <- function(object, images) {
  if (!length(images)) {
    return(object)
  }
  taken <- c(
    SeuratObject::Assays(object),
    SeuratObject::Reductions(object),
    SeuratObject::Graphs(object)
  )
  if (any(make.names(names(images)) %in% taken)) {
    for (name in names(images)) {
      object[[name]] <- images[[name]]
    }
    return(object)
  }
  kept <- methods::slot(object, "images")
  kept[names(images)] <- images
  methods::slot(object, "images") <- kept
  methods::validObject(object)
  object
}

#' The tissue picture of a Visium slice, ready to embed
#'
#' Placed in the frame of the spots (R/spatial_image_frame.R) by the scale
#' factor that fits them (`.visiumPickScale()`).
#' @param image A `VisiumV2` slice.
#' @param x,y The slice's spots in full-resolution pixels: column and row
#'   (rows counting downwards).
#' @return `list(<label> = list(histology_image, histology_image_bounds,
#'   image_label))`, or NULL when the slice holds no picture or no scale factor
#'   places it over the spots.
#' @keywords internal
#' @noRd
.seuratVisiumPicture <- function(image, x, y) {
  pixels <- tryCatch(methods::slot(image, "image"), error = function(e) NULL)
  if (
    !is.array(pixels) || length(dim(pixels)) != 3L || dim(pixels)[[3L]] < 3L
  ) {
    return(NULL)
  }
  width <- dim(pixels)[[2L]]
  height <- dim(pixels)[[1L]]
  picked <- .visiumPickScale(
    methods::slot(image, "scale.factors"),
    width = width,
    height = height,
    xy = cbind(x, y)
  )
  if (is.null(picked)) {
    message(
      "[INFO] A tissue picture was left out: no scale factor places it over the spots."
    )
    return(NULL)
  }
  stats::setNames(
    list(list(
      histology_image = .visiumPictureUri(pixels[,, 1:3, drop = FALSE]),
      histology_image_bounds = .spatialPixelImageBounds(
        width,
        height,
        picked$scale
      ),
      image_label = picked$label
    )),
    picked$label
  )
}

#' Visium slices of a Seurat object as sections with their pictures
#'
#' Each Visium slice becomes a spatial image of cell centroids at (column,
#' -row), named as the slice, and its picture is kept in
#' `@misc$cerebro_source_images`, the place the other sources leave theirs for
#' the Builder. Other spatial images are left as they are.
#' @param object A Seurat object.
#' @return The object.
#' @keywords internal
#' @noRd
.seuratVisiumToSections <- function(object) {
  slices <- names(object@images)[vapply(
    object@images,
    .isSeuratVisiumImage,
    logical(1)
  )]
  fovs <- list()
  for (slice in slices) {
    visium <- object@images[[slice]]
    xy <- SeuratObject::GetTissueCoordinates(object, image = slice)
    cells <- as.character(xy[["cell"]] %||% rownames(xy))
    picture <- .seuratVisiumPicture(visium, xy[["x"]], xy[["y"]])
    fovs[[slice]] <- SeuratObject::CreateFOV(
      data.frame(x = xy[["x"]], y = -xy[["y"]], cell = cells),
      type = "centroids",
      assay = visium@assay,
      key = SeuratObject::Key(visium)
    )
    if (!is.null(picture)) {
      object@misc$cerebro_source_images[[slice]] <- picture
    }
  }
  object <- .attachSeuratImages(object, fovs)
  if (length(slices)) {
    object@misc$spatial_coordinate_frame <- c(
      object@misc$spatial_coordinate_frame,
      stats::setNames(rep(.spatialPixelFrame(), length(slices)), slices)
    )
  }
  object
}

#' Name the tissue section of each cell in `library_id`
#'
#' The converters tell sections apart by that column. A column of that name
#' with other values (say, sequencing libraries) is kept under another name.
#' @param sce A SingleCellExperiment.
#' @param sections The section of each cell.
#' @return The object.
#' @keywords internal
#' @noRd
.sceSetSections <- function(sce, sections) {
  columns <- names(SummarizedExperiment::colData(sce))
  if (
    "library_id" %in%
      columns &&
      !identical(as.character(sce$library_id), as.character(sections))
  ) {
    kept <- utils::tail(make.unique(c(columns, "library_id_original")), 1L)
    SummarizedExperiment::colData(sce)[[kept]] <- sce$library_id
    message(
      "[INFO] `library_id` now names the tissue section; the column the data ",
      "had is kept as `",
      kept,
      "`."
    )
  }
  sce$library_id <- sections
  sce
}

#' A SpatialExperiment as the SingleCellExperiment the Builder reads
#'
#' The coordinates become `reducedDim(, "spatial")`, `sample_id` the section
#' (`library_id`) and, for Visium, the pictures of `imgData()` the section
#' pictures: the shape [convertSCEToSeurat()] reads. Visium coordinates are
#' full-resolution pixels (column, row); they are put in the frame the pictures
#' are placed in. Without pictures the coordinates are taken as they are.
#' @param object A SpatialExperiment.
#' @return A SingleCellExperiment.
#' @keywords internal
#' @noRd
.spatialExperimentAsSCE <- function(object) {
  coordinates <- SpatialExperiment::spatialCoords(object)
  if (!is.matrix(coordinates) || ncol(coordinates) < 2L) {
    return(methods::as(object, "SingleCellExperiment"))
  }
  coordinates <- coordinates[, 1:2, drop = FALSE]
  dimnames(coordinates) <- list(colnames(object), c("x", "y"))
  samples <- as.character(SummarizedExperiment::colData(object)$sample_id)
  pictures <- SpatialExperiment::imgData(object)
  images <- list()
  for (index in seq_len(nrow(pictures))) {
    sample <- as.character(pictures$sample_id[[index]])
    label <- as.character(pictures$image_id[[index]])
    scale <- pictures$scaleFactor[[index]]
    raster <- SpatialExperiment::imgRaster(pictures$data[[index]])
    if (is.null(raster) || !is.finite(scale)) {
      next
    }
    colors <- grDevices::col2rgb(as.vector(as.matrix(raster))) / 255
    height <- nrow(raster)
    width <- ncol(raster)
    array <- array(
      c(colors["red", ], colors["green", ], colors["blue", ]),
      dim = c(height, width, 3L)
    )
    images[[sample]][[label]] <- list(
      histology_image = .visiumPictureUri(array),
      histology_image_bounds = .spatialPixelImageBounds(width, height, scale),
      image_label = label
    )
  }
  ## one picture per section: the sharper one
  images <- lapply(images, function(section) {
    section[intersect(c("hires", "lowres", names(section)), names(section))[1L]]
  })
  result <- methods::as(object, "SingleCellExperiment")
  if (length(images)) {
    coordinates[, 2L] <- -coordinates[, 2L]
    result@metadata$spatial_images <- images
    result@metadata$spatial_coordinate_frame <- .spatialPixelFrame()
  }
  SingleCellExperiment::reducedDim(result, "spatial") <- coordinates
  if (length(unique(samples)) > 1L) {
    result <- .sceSetSections(result, samples)
  }
  result
}
