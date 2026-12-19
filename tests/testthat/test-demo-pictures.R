demo_helpers <- function() {
  path <- testthat::test_path("..", "..", "data-raw", "external", "helpers.R")
  testthat::skip_if_not(file.exists(path), "repository-only helpers")
  env <- new.env(parent = globalenv())
  sys.source(path, env)
  ## The Viewer Pack is built by its own tests; here only the CRB is checked
  env$demo_ensure_viewer_pack <- function(...) invisible(NULL)
  env
}

demo_picture_crb <- function(dir) {
  path <- file.path(dir, "demo.crb")
  object <- Cerebro$new()
  object$setExpressionBackend("embedded")
  picture <- function(label, ...) {
    list(
      histology_image = paste0(
        "data:image/png;base64,",
        base64enc::base64encode(as.raw(1:20))
      ),
      histology_image_bounds = c(xmin = 0, xmax = 3, ymin = 0, ymax = 5),
      image_label = label,
      ...
    )
  }
  for (section in c("s1", "s2")) {
    object$addSpatialData(
      paste0("spatial [", section, "]"),
      list(
        coordinates = data.frame(x = c(1, 2), y = c(3, 4)),
        expression = matrix(numeric(), nrow = 0L, ncol = 2L),
        histology_images = list(DAPI = picture("DAPI"))
      )
    )
  }
  saveCerebro(object, path)
  path
}

test_that("pictures move out of a CRB into files and a manifest", {
  helpers <- demo_helpers()
  crb <- demo_picture_crb(withr::local_tempdir())

  expect_identical(helpers$demo_externalize_pictures(crb), 2L)

  cerebro <- readCerebro(crb)
  for (name in cerebro$availableSpatial()) {
    expect_length(cerebro$getSpatialData(name)$histology_images, 0L)
  }
  manifest <- helpers$demo_pictures_manifest(crb)
  expect_identical(names(manifest), c("spatial [s1]", "spatial [s2]"))
  entry <- manifest[["spatial [s1]"]]$DAPI
  expect_identical(
    unname(entry$bounds),
    c(0, 3, 0, 5)
  )
  files <- file.path(sub("[.]crb$", ".pictures", crb), entry$path)
  expect_true(file.exists(files))
  ## the bytes are the decoded picture
  expect_identical(readBin(files, "raw", 100L), as.raw(1:20))

  absolute <- helpers$demo_pictures_manifest(crb, absolute = TRUE)
  expect_true(all(file.exists(vapply(
    unlist(absolute, recursive = FALSE),
    function(image) image$path,
    character(1)
  ))))
})

test_that("moving pictures out is repeatable and leaves other CRBs alone", {
  helpers <- demo_helpers()
  crb <- demo_picture_crb(withr::local_tempdir())

  helpers$demo_externalize_pictures(crb)
  before <- tools::md5sum(crb)
  expect_identical(helpers$demo_externalize_pictures(crb), 0L)
  expect_identical(tools::md5sum(crb), before)

  ## a CRB without pictures gets no folder
  plain <- file.path(withr::local_tempdir(), "plain.crb")
  object <- Cerebro$new()
  object$setExpressionBackend("embedded")
  saveCerebro(object, plain)
  expect_identical(helpers$demo_externalize_pictures(plain), 0L)
  expect_null(helpers$demo_pictures_manifest(plain))
  expect_false(dir.exists(sub("[.]crb$", ".pictures", plain)))
})

test_that("an unchanged CRB is not read again to move its pictures", {
  helpers <- demo_helpers()
  crb <- demo_picture_crb(withr::local_tempdir())
  folder <- sub("[.]crb$", ".pictures", crb)
  reads <- 0L
  helpers$CerebroNexus_read <- CerebroNexus::readCerebro
  local_mocked_bindings(
    readCerebro = function(...) {
      reads <<- reads + 1L
      helpers$CerebroNexus_read(...)
    },
    .package = "CerebroNexus"
  )

  expect_identical(helpers$demo_externalize_pictures(crb), 2L)
  expect_identical(reads, 1L)
  ## the note on the CRB is not part of the list the Viewer gets
  expect_null(attr(helpers$demo_pictures_manifest(crb), "crb"))

  expect_identical(helpers$demo_externalize_pictures(crb), 0L)
  expect_identical(reads, 1L)

  ## a CRB written again is read again, and noted afresh
  Sys.setFileTime(crb, Sys.time() + 60)
  expect_identical(helpers$demo_externalize_pictures(crb), 0L)
  expect_identical(reads, 2L)
  expect_identical(helpers$demo_externalize_pictures(crb), 0L)
  expect_identical(reads, 2L)

  ## so is one whose pictures went missing
  unlink(list.files(folder, "[.]png$", full.names = TRUE)[[1L]])
  expect_identical(helpers$demo_externalize_pictures(crb), 0L)
  expect_identical(reads, 3L)
  expect_length(
    unlist(helpers$demo_pictures_manifest(crb), recursive = FALSE),
    1L
  )

  ## a manifest from before the note is read once, then noted
  manifest <- helpers$demo_pictures_manifest(crb)
  saveRDS(manifest, file.path(folder, "pictures.rds"))
  expect_identical(helpers$demo_externalize_pictures(crb), 0L)
  expect_identical(helpers$demo_externalize_pictures(crb), 0L)
  expect_identical(reads, 4L)
  expect_identical(helpers$demo_pictures_manifest(crb), manifest)
})

test_that("a folder left by an older run does not leak into the manifest", {
  helpers <- demo_helpers()
  crb <- demo_picture_crb(withr::local_tempdir())
  folder <- sub("[.]crb$", ".pictures", crb)
  dir.create(folder)
  writeBin(as.raw(1:3), file.path(folder, "old.png"))
  saveRDS(
    list(s1 = list(DAPI = list(path = "old.png", bounds = 1:4))),
    file.path(folder, "pictures.rds")
  )

  helpers$demo_externalize_pictures(crb)

  manifest <- helpers$demo_pictures_manifest(crb)
  expect_identical(names(manifest), c("spatial [s1]", "spatial [s2]"))
  expect_false(file.exists(file.path(folder, "old.png")))

  ## an already moved CRB with such a manifest is cleaned up too
  saveRDS(
    c(manifest, list(s9 = list(DAPI = list(path = "gone.png", bounds = 1:4)))),
    file.path(folder, "pictures.rds")
  )
  helpers$demo_externalize_pictures(crb)
  expect_identical(
    names(helpers$demo_pictures_manifest(crb)),
    c("spatial [s1]", "spatial [s2]")
  )
})

test_that("pictures go back into the CRB and the folder disappears", {
  helpers <- demo_helpers()
  crb <- demo_picture_crb(withr::local_tempdir())
  original <- readCerebro(crb)$getSpatialData("spatial [s1]")$histology_images

  helpers$demo_externalize_pictures(crb)
  expect_true(dir.exists(sub("[.]crb$", ".pictures", crb)))
  expect_identical(helpers$demo_embed_pictures(crb), 2L)

  expect_false(dir.exists(sub("[.]crb$", ".pictures", crb)))
  restored <- readCerebro(crb)$getSpatialData("spatial [s1]")$histology_images
  expect_identical(restored$DAPI$histology_image, original$DAPI$histology_image)
  expect_identical(
    unname(restored$DAPI$histology_image_bounds),
    unname(original$DAPI$histology_image_bounds)
  )
  ## nothing to put back the second time
  expect_identical(helpers$demo_embed_pictures(crb), 0L)
})

test_that("a picture with an alignment stays embedded", {
  helpers <- demo_helpers()
  dir <- withr::local_tempdir()
  crb <- file.path(dir, "aligned.crb")
  object <- Cerebro$new()
  object$setExpressionBackend("embedded")
  object$addSpatialData(
    "spatial [s1]",
    list(
      coordinates = data.frame(x = c(1, 2), y = c(3, 4)),
      expression = matrix(numeric(), nrow = 0L, ncol = 2L),
      histology_images = list(
        DAPI = list(
          histology_image = "data:image/png;base64,AA==",
          histology_image_bounds = c(xmin = 0, xmax = 3, ymin = 0, ymax = 5),
          histology_alignment = list(flip_x = TRUE)
        )
      )
    )
  )
  saveCerebro(object, crb)

  expect_identical(helpers$demo_externalize_pictures(crb), 0L)
  expect_length(
    readCerebro(crb)$getSpatialData("spatial [s1]")$histology_images,
    1L
  )
})
