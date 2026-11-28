## Pictures that a CRB keeps in the images/ folder next to it: the Viewer serves
## them by URL, from that folder only.

spatial_image_files_env <- function() {
  env <- viewer_runtime_env()
  sys.source(
    viewer_test_path("core", "viewer_content_contract.R"),
    envir = env
  )
  sys.source(
    viewer_test_path("spatial", "func_spatial_helpers.R"),
    envir = env
  )
  env
}

## A folder with a CRB, its images/ folder with one picture, and a picture
## beside the folder that must not be served.
spatial_image_files_layout <- function(.env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = .env)
  png <- c(
    as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)),
    as.raw(1:8)
  )
  dir.create(file.path(root, "data", "images"), recursive = TRUE)
  writeBin(png, file.path(root, "data", "images", "s1.png"))
  writeBin(png, file.path(root, "data", "outside.png"))
  writeLines("not a picture", file.path(root, "data", "images", "text.png"))
  file.create(file.path(root, "data", "a.crb"))
  list(
    crb = file.path(root, "data", "a.crb"),
    image = normalizePath(file.path(root, "data", "images", "s1.png"))
  )
}

spatial_image_files_session <- function() {
  served <- character()
  session <- list(
    userData = new.env(),
    registerDataObj = function(name, data, filter) {
      served <<- c(served, data$path)
      paste0("session/", name)
    },
    onSessionEnded = function(callback) NULL
  )
  list(session = session, served = function() served)
}

test_that("a picture of the images folder is served by URL", {
  env <- spatial_image_files_env()
  layout <- spatial_image_files_layout()
  mock <- spatial_image_files_session()
  for (files in list(c(A = layout$crb), c(A = layout$crb, B = "other.crb"))) {
    url <- env$viewerCrbImageUrl("images/s1.png", "A", files, mock$session)
    expect_match(url, "^session/cerebro-image-")
  }
  expect_identical(unique(mock$served()), layout$image)
  ## One unnamed CRB is the data set whatever it is called.
  expect_match(
    env$viewerCrbImageUrl(
      "images/s1.png",
      "__single__",
      layout$crb,
      mock$session
    ),
    "^session/cerebro-image-"
  )
})

test_that("nothing but a picture of the images folder is served", {
  env <- spatial_image_files_env()
  layout <- spatial_image_files_layout()
  mock <- spatial_image_files_session()
  url <- function(file, dataset = "A", files = c(A = layout$crb)) {
    env$viewerCrbImageUrl(file, dataset, files, mock$session)
  }
  expect_null(url("outside.png"))
  expect_null(url("../outside.png"))
  expect_null(url("images/../outside.png"))
  expect_null(url(layout$image))
  expect_null(url("images/missing.png"))
  ## Not a picture, although it is named like one.
  expect_null(url("images/text.png"))
  ## No CRB for the data set: an upload, or an unknown name.
  expect_null(url("images/s1.png", "B"))
  expect_null(url("images/s1.png", "A", files = NULL))
  expect_length(mock$served(), 0L)
})

test_that("Spatial shows a picture file by its URL and drops one it cannot serve", {
  env <- spatial_image_files_env()
  entry <- list(
    histology_images = list(
      DAPI = list(
        histology_image_file = "images/s1.png",
        histology_image_bounds = c(xmin = 0, xmax = 10, ymin = 0, ymax = 5),
        image_label = "DAPI stain"
      ),
      Inside = list(histology_image = "data:image/png;base64,AA==")
    )
  )
  env$viewerCrbImageUrl <- function(file) paste0("session/", file)
  images <- env$embedded_spatial_images(entry)
  expect_identical(images$DAPI$image, "session/images/s1.png")
  expect_identical(images$DAPI$label, "DAPI stain")
  expect_identical(
    images$DAPI$bounds,
    entry$histology_images$DAPI$histology_image_bounds
  )
  expect_identical(images$Inside$image, "data:image/png;base64,AA==")
  env$viewerCrbImageUrl <- function(file) NULL
  expect_message(
    images <- env$embedded_spatial_images(entry),
    "cannot serve images/s1.png"
  )
  expect_named(images, "Inside")
})
