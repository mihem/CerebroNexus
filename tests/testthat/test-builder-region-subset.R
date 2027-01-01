## Slow Builder integration tests (app sourcing, worker processes): CI only.
skip_on_cran()

## Keeping only the cells inside regions drawn on a spatial section: the pure
## geometry, the stored settings, the plan identity and a real build.
builder_e2e_source_runtime(environment())
builder_repo_source("review.R", local = environment())
builder_repo_source("project.R", local = environment())

square <- function(xmin, xmax, ymin, ymax) {
  list(x = c(xmin, xmax, xmax, xmin), y = c(ymin, ymin, ymax, ymax))
}

## The bounding box of one tissue of the Trekker example, padded a little.
region_of_tissue <- function(object, tissue, section = "slice1") {
  coordinates <- builder_region_section_coordinates(object, section)
  cells <- colnames(object)[object$tissue_id == tissue]
  rows <- coordinates$cell_barcode %in% cells
  pad <- 50
  square(
    min(coordinates$x[rows]) - pad,
    max(coordinates$x[rows]) + pad,
    min(coordinates$y[rows]) - pad,
    max(coordinates$y[rows]) + pad
  )
}

## The cells whose slide coordinates fall inside a rectangle, found without the
## polygon code under test.
cells_in_box <- function(object, box, section = "slice1") {
  coordinates <- builder_region_section_coordinates(object, section)
  inside <- coordinates$x > min(box$x) &
    coordinates$x < max(box$x) &
    coordinates$y > min(box$y) &
    coordinates$y < max(box$y)
  coordinates$cell_barcode[inside]
}

trekker_object <- function() {
  skip_if_builder_examples_missing()
  builder_example_catalog()$trekker_spatial$make()$object
}

test_that("points are inside a polygon by the even-odd rule", {
  x <- c(1, 5, 9, 5, 2)
  y <- c(1, 5, 9, 1, 8)
  ## An L shape: the corner at (5, 5) is inside, (9, 9) is in the notch.
  l_shape <- list(
    x = c(0, 10, 10, 4, 4, 0),
    y = c(0, 0, 4, 4, 10, 10)
  )
  expect_identical(
    builder_region_points_inside(x, y, list(l_shape)),
    c(TRUE, FALSE, FALSE, TRUE, TRUE)
  )
  ## Several polygons keep the union of their cells.
  expect_identical(
    builder_region_points_inside(
      c(1, 11, 21),
      c(1, 1, 1),
      list(square(0, 2, 0, 2), square(10, 12, 0, 2))
    ),
    c(TRUE, TRUE, FALSE)
  )
  expect_identical(
    builder_region_points_inside(numeric(), numeric(), list()),
    logical()
  )
})

test_that("drawn polygons are validated before they are stored", {
  ok <- builder_region_polygons_normalize(
    list(list(x = list(0, 1, 1), y = list(0, 0, 1)))
  )
  expect_identical(ok, list(list(x = c(0, 1, 1), y = c(0, 0, 1))))
  expect_error(builder_region_polygons_normalize(list()), "at least one")
  expect_error(
    builder_region_polygons_normalize(list(list(x = c(0, 1), y = c(0, 1)))),
    "three vertices"
  )
  expect_error(
    builder_region_polygons_normalize(list(list(
      x = c(0, 1, NA),
      y = c(0, 1, 2)
    ))),
    "finite numbers"
  )
  expect_error(
    builder_region_polygons_normalize(rep(
      list(square(0, 1, 0, 1)),
      BUILDER_REGION_MAX_POLYGONS + 1L
    )),
    "at most"
  )
})

test_that("a stored region subset is complete or it is rejected", {
  cells <- builder_axis_identity(c("a", "b"))
  subset <- list(
    sections = list(slice1 = list(polygons = list(square(0, 1, 0, 1)))),
    resolved = list(
      source_md5 = strrep("A", 32L),
      cells = cells,
      kept = 2L,
      total = 5L,
      group_levels = list(tissue_id = "T1"),
      sections = list(slice1 = list(kept = 2L, total = 5L))
    )
  )
  normalized <- builder_region_subset_normalize(subset)
  expect_identical(normalized$resolved$source_md5, strrep("a", 32L))
  expect_identical(builder_region_subset_normalize(normalized), normalized)
  expect_identical(builder_region_subset_normalize(NULL), list())
  expect_identical(builder_region_subset_normalize(list()), list())

  broken <- subset
  broken$resolved$kept <- 3L
  expect_error(builder_region_subset_normalize(broken), "incomplete")
  broken <- subset
  broken$sections <- list()
  expect_error(builder_region_subset_normalize(broken), "non-empty")
  broken <- subset
  broken$resolved$source_md5 <- "not-a-hash"
  expect_error(builder_region_subset_normalize(broken), "incomplete")
  expect_error(
    builder_region_subset_normalize(list(sections = list())),
    "expected"
  )
})

test_that("a region keeps one tissue of a slide and reports what is left", {
  object <- trekker_object()
  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T2")))
  )
  levels <- list(tissue_id = c("T1", "T2", "T3", "T4", "outlier"))
  resolved <- builder_region_subset_resolve(object, sections, levels)
  kept <- builder_region_subset_cells(object, sections)$kept

  box <- sections$slice1$polygons[[1L]]
  expected <- cells_in_box(object, box)
  expect_equal(resolved$total, ncol(object))
  expect_gte(length(expected), 1250L)
  expect_setequal(kept, expected)
  expect_true(all(colnames(object)[object$tissue_id == "T2"] %in% kept))
  expect_identical(resolved$kept, length(kept))
  ## The kept cells keep the object's order.
  expect_identical(kept, colnames(object)[colnames(object) %in% kept])
  expect_identical(resolved$cells, builder_axis_identity(kept))
  expect_true("T2" %in% resolved$group_levels$tissue_id)
  expect_lt(length(resolved$group_levels$tissue_id), 5L)
  expect_identical(
    resolved$sections$slice1,
    list(kept = length(kept), total = 5020L)
  )

  ## Several shapes keep the union; a shape without cells is refused.
  two <- list(
    slice1 = list(
      polygons = list(
        region_of_tissue(object, "T1"),
        region_of_tissue(object, "T4")
      )
    )
  )
  expect_identical(
    builder_region_subset_resolve(object, two)$kept,
    length(union(
      cells_in_box(object, two$slice1$polygons[[1L]]),
      cells_in_box(object, two$slice1$polygons[[2L]])
    ))
  )
  expect_error(
    builder_region_subset_resolve(
      object,
      list(slice1 = list(polygons = list(square(1e6, 2e6, 1e6, 2e6))))
    ),
    "contains no cells"
  )
  ## Finite vertices can still overflow; that is no reason to keep every cell.
  extreme <- list(x = c(-1e308, 1e308, -1e308), y = c(-1e308, 1e308, 1e308))
  expect_error(
    builder_region_subset_resolve(
      object,
      list(slice1 = list(polygons = list(extreme)))
    ),
    "too large"
  )
  expect_error(
    builder_region_subset_resolve(
      object,
      list(missing = list(polygons = list(square(0, 1, 0, 1))))
    ),
    "no spatial coordinates"
  )
})

test_that("a region in one section leaves the cells of other sections alone", {
  object <- trekker_object()
  ## The same cells are also the points of the SPATIAL reduction, rotated
  ## from the slide; a cut of slice1 must not change what the reduction holds
  ## for the cells it keeps, and cells missing from slice1 would stay.
  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T3")))
  )
  cut <- builder_region_subset_cells(object, sections)
  expect_gte(length(cut$kept), 1250L)
  applied <- builder_region_subset_apply(object, list(sections = sections))
  expect_identical(colnames(applied), cut$kept)
  expect_identical(
    SeuratObject::Cells(applied[["slice1"]]),
    cut$kept
  )
  expect_identical(
    rownames(SeuratObject::Embeddings(applied, "SPATIAL")),
    cut$kept
  )
  expect_identical(
    SeuratObject::LayerData(applied, layer = "counts"),
    SeuratObject::LayerData(object, layer = "counts")[, cut$kept]
  )
})

test_that("the cut refuses to run when it no longer matches the frozen identity", {
  object <- trekker_object()
  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T1")))
  )
  kept <- builder_region_subset_cells(object, sections)$kept
  expect_no_error(builder_region_subset_apply(
    object,
    list(sections = sections),
    expected = builder_axis_identity(kept)
  ))
  expect_error(
    builder_region_subset_apply(
      object,
      list(sections = sections),
      expected = builder_axis_identity(colnames(object))
    ),
    "differ from the frozen plan"
  )
})

test_that("the Trekker payload follows the kept cells", {
  barcodes <- paste0("BC", 1:6)
  trekker <- list(
    meta = list(n_cells_full = 6, n_cells = 6, n_genes_obj = 10, unit = "um"),
    barcodes = barcodes,
    x = c(1, 2, 3, 4, 5, 6),
    y = c(6, 5, 4, 3, 2, 1),
    ux = c(11, 12, 13, 14, 15, 16),
    uy = c(16, 15, 14, 13, 12, 11),
    clusters = c(0L, 1L, 2L, 0L, 1L, 2L),
    celltype = c("a", "b", "c"),
    fields = list(
      f = list(v = c(10, 20, 30, 40, 50, 60), max = 60, label = "f")
    ),
    conf = list(prop_top = seq(0.1, 0.6, by = 0.1)),
    moran = list(list(rank = 1, gene = "G1", I = 0.5)),
    evidence = list(
      list(cell = 1L, bc = "BC2", img = "data:image/png;base64,AA=="),
      list(cell = 4L, bc = "BC5", img = "data:image/png;base64,AA=="),
      list(cell = 5L, bc = "BC6", img = "data:image/png;base64,AA==")
    )
  )
  cut <- builder_region_subset_trekker(trekker, c("BC2", "BC5", "BC6"))
  expect_identical(cut$barcodes, c("BC2", "BC5", "BC6"))
  expect_identical(cut$x, c(2, 5, 6))
  expect_identical(cut$uy, c(15, 12, 11))
  expect_identical(cut$clusters, c(1L, 1L, 2L))
  expect_identical(cut$fields$f$v, c(20, 50, 60))
  expect_identical(cut$conf$prop_top, c(0.2, 0.5, 0.6))
  expect_identical(cut$meta$n_cells, 3L)
  expect_identical(cut$meta$n_cells_full, 6)
  ## The evidence index is zero-based and follows the new positions.
  expect_identical(vapply(cut$evidence, `[[`, integer(1), "cell"), 0:2)
  expect_identical(vapply(cut$evidence, `[[`, "", "bc"), cut$barcodes)
  ## Whole-slide summaries are left as they were.
  expect_identical(cut$moran, trekker$moran)
  expect_identical(cut$celltype, trekker$celltype)

  kept_two <- builder_region_subset_trekker(trekker, "BC1")
  expect_length(kept_two$evidence, 0L)
})

test_that("the plan sees the identity of the cells that remain", {
  object <- trekker_object()
  record <- list(
    id = "trekker_region",
    label = "Trekker region",
    make = function() list(object = object, format = "Built-in example")
  )
  entry <- builder_e2e_entry(record)
  entry$snapshot <- list(object_md5 = strrep("b", 32L))
  full <- .builder_plan_artifact_identity(
    entry,
    entry$settings$included_groups,
    entry$settings$included_projections
  )

  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T1")))
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- strrep("b", 32L)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))
  expect_null(.builder_plan_region_error(entry))
  region_entry <- .builder_plan_region_entry(entry)
  identity <- .builder_plan_artifact_identity(
    region_entry,
    entry$settings$included_groups,
    entry$settings$included_projections
  )
  expect_identical(identity$cells, resolved$cells)
  expect_equal(identity$cells$count, resolved$kept)
  expect_identical(identity$features, full$features)
  expect_identical(region_entry$profile$n_cells, resolved$kept)
  expect_false(identical(identity$cells, full$cells))
  for (group in names(identity$group_levels)) {
    expect_true(all(
      identity$group_levels[[group]] %in% entry$levels[[group]]
    ))
  }
  ## Review counts the cells that will be built.
  item <- .builder_review_item_from_entry(
    entry,
    builder_dataset_state(entry),
    1L,
    1L
  )
  expect_identical(item$cell_count, resolved$kept)
  ## An entry without regions is passed through unchanged.
  plain <- entry
  plain$settings$spatial_region_subset <- list()
  expect_identical(.builder_plan_region_entry(plain), plain)
  expect_null(.builder_plan_region_error(plain))

  ## A region drawn on another copy of the data, or beside trajectories, blocks
  ## the plan instead of building something out of step.
  stale <- entry
  stale$snapshot <- list(object_md5 = strrep("c", 32L))
  expect_identical(
    .builder_plan_region_error(stale)$error_code,
    "stale_region_subset"
  )
  with_trajectory <- entry
  with_trajectory$settings$included_trajectories <- list(monocle2 = "lineage")
  expect_identical(
    .builder_plan_region_error(with_trajectory)$error_code,
    "region_subset_with_trajectories"
  )
  ## A dataset that came back from a Project is already built.
  built <- stale
  built$load_state <- "artifact_ready"
  expect_null(.builder_plan_region_error(built))
})

test_that("a Trekker slide builds a CRB with only the kept tissue", {
  object <- trekker_object()
  record <- list(
    id = "trekker_region_build",
    label = "Trekker one tissue",
    make = function() list(object = object, format = "Built-in example")
  )
  entry <- builder_e2e_entry(record)
  root <- withr::local_tempdir()
  entry$snapshot <- builder_snapshot_seurat(
    object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T2")))
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- tolower(entry$snapshot$object_md5)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))

  plan <- builder_freeze_plan(
    list(entry),
    file.path(root, "release"),
    make_app = FALSE
  )
  expect_null(plan$error)
  broken <- entry
  broken$settings$spatial_region_subset$resolved$kept <- 99L
  expect_identical(
    builder_freeze_plan(
      list(broken),
      file.path(root, "release-broken"),
      make_app = FALSE
    )$error_code,
    "invalid_spatial_region_subset"
  )
  item <- plan$items[[1L]]
  expect_identical(item$cell_count, resolved$kept)
  expect_identical(item$artifact_identity$cells, resolved$cells)
  expect_identical(
    item$spatial_region_subset$sections$slice1$polygons[[1L]],
    sections$slice1$polygons[[1L]]
  )

  handle <- builder_coordinator_prepare(plan, entry$id)
  result <- builder_execute_plan(
    plan,
    handle$stage,
    stats::setNames(list(entry$snapshot), entry$id)
  )
  expect_identical(result$state, "success", info = format(result$error))
  expect_identical(result$verifications[[1L]]$cell_count, resolved$kept)
  result$build_id <- handle$build_id
  published <- builder_coordinator_publish(handle, result)
  expect_true(isTRUE(published$published))

  crb <- readCerebro(published$built[[1L]])
  expect_identical(crb$spatial$slice1$region_subset_label, "slice1_subset_1")
  meta <- crb$getMetaData()
  kept <- builder_region_subset_cells(object, sections)$kept
  expect_identical(nrow(meta), resolved$kept)
  expect_setequal(as.character(meta$cell_barcode), kept)
  ## Levels that no remaining cell has are not listed any more.
  expect_setequal(
    levels(meta$tissue_id),
    unique(as.character(object$tissue_id[match(kept, colnames(object))]))
  )
  expect_lt(nlevels(meta$tissue_id), 5L)
  for (name in names(crb$spatial)) {
    expect_true(
      all(crb$getSpatialData(name)$coordinates$cell_barcode %in% kept),
      info = name
    )
  }
  expect_identical(ncol(crb$getExpressionMatrix()), resolved$kept)
})

test_that("a changed region is not rebuilt from the earlier plan", {
  object <- trekker_object()
  record <- list(
    id = "trekker_region_key",
    label = "Trekker key",
    make = function() list(object = object, format = "Built-in example")
  )
  entry <- builder_e2e_entry(record)
  root <- withr::local_tempdir()
  entry$snapshot <- builder_snapshot_seurat(
    object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  freeze <- function(tissue) {
    sections <- list(
      slice1 = list(polygons = list(region_of_tissue(object, tissue)))
    )
    resolved <- builder_region_subset_resolve(object, sections, entry$levels)
    resolved$source_md5 <- tolower(entry$snapshot$object_md5)
    entry$settings$spatial_region_subset <- builder_region_subset_normalize(
      list(sections = sections, resolved = resolved)
    )
    plan <- builder_freeze_plan(
      list(entry),
      file.path(root, "release"),
      make_app = FALSE
    )
    expect_null(plan$error)
    plan$items[[1L]]
  }
  first <- freeze("T1")
  second <- freeze("T3")
  expect_false(identical(
    builder_plan_reuse_key(first),
    builder_plan_reuse_key(second)
  ))
})

test_that("a region subset survives the Project file and stays valid state", {
  skip_if_not_installed("jsonlite")
  cells <- builder_axis_identity(c("a", "b", "c"))
  subset <- builder_region_subset_normalize(list(
    sections = list(
      slice1 = list(
        polygons = list(
          square(0, 1, 0, 1),
          square(5, 7.5, 5, 9.25)
        )
      )
    ),
    resolved = list(
      source_md5 = strrep("d", 32L),
      cells = cells,
      kept = 3L,
      total = 10L,
      ## A group with one level and a group no remaining cell has.
      group_levels = list(tissue_id = "T1", batch = character()),
      sections = list(slice1 = list(kept = 3L, total = 10L))
    )
  ))
  stored <- jsonlite::toJSON(
    subset,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA
  )
  restored <- jsonlite::fromJSON(as.character(stored), simplifyVector = FALSE)
  expect_equal(builder_region_subset_normalize(restored), subset)
})

test_that("the canvas draws regions in raw coordinates and sends them", {
  skip_if(Sys.which("node") == "", "node not on PATH")
  skip_if_not_installed("jsonlite")
  output_path <- withr::local_tempfile()
  status <- tryCatch(
    system2(
      "node",
      c(
        shQuote(testthat::test_path("builder-spatial-region-runtime-node.js")),
        shQuote(builder_test_inst_path(
          "builder",
          "www",
          "builder-spatial-canvas.js"
        ))
      ),
      stdout = output_path,
      stderr = output_path
    ),
    error = function(error) NULL
  )
  skip_if(is.null(status), "node cannot be launched from this R test process")
  output <- readLines(output_path, encoding = "UTF-8", warn = FALSE)
  expect_identical(status, 0L, info = output)
  result <- jsonlite::fromJSON(tail(output, 1L), simplifyVector = FALSE)

  expect_match(result$statusBefore, "No region drawn")
  expect_identical(result$drawingPressed, "true")
  expect_match(result$statusWhileDrawing, "4 points")
  expect_match(result$statusAfterClose, "1 shape drawn")

  ## The clicks were placed on the screen positions of four points drawn with
  ## a 30 degree rotation and a 1.5 scale; the shape is those points in raw
  ## coordinates.
  expect_identical(result$applied$action, "apply")
  expect_identical(result$applied$viewKey, "view-a")
  polygon <- result$applied$polygons[[1L]]
  expect_equal(
    unlist(polygon$x),
    vapply(result$rawPoints, `[[`, numeric(1), "x"),
    tolerance = 1e-6
  )
  expect_equal(
    unlist(polygon$y),
    vapply(result$rawPoints, `[[`, numeric(1), "y"),
    tolerance = 1e-6
  )

  expect_match(result$statusAfterUndo, "1 point")
  expect_identical(result$eventsAfterShortApply, 0L)

  expect_match(result$statusStored, "Region: 1,250 of 5,020 cells")
  expect_true(result$clearEnabled)
  expect_identical(result$clearEvent$action, "clear")
  expect_identical(result$clearAllEvent$action, "clear_all")

  ## Only the overlay of one section has raw coordinates to draw on.
  expect_identical(result$drawingInSeparate, "false")
  expect_match(result$statusSeparate, "All ROIs")
  expect_true(result$drawDisabledInSeparate)
  expect_true(result$drawDisabledInRoi)
  expect_identical(result$separateEvents, 0L)
  expect_true(result$tooltipHiddenWhileDrawing)
  expect_match(result$statusReplacingStored, "replace the stored region")
  expect_match(result$statusAfterEscape, "Region: 1,250 of 5,020 cells")
  expect_identical(result$eventsAfterEscape, 0L)
  expect_identical(result$doubleClickVertexCount, 3L)
  expect_identical(result$drawingBeforeUndo, "false")
  expect_identical(result$drawingAfterUndo, "true")
  expect_match(result$statusAfterReopenUndo, "3 points")
  expect_true(isTRUE(result$applyDisabledAfterUndoEscape))

  expect_length(result$clearOfDraft, 0L)
  expect_identical(result$clearWhileWaiting, list("apply", "clear"))
  expect_match(result$statusDrawingOn, "2 points")
  expect_match(result$statusAppliedBack, "Region: 3 of 4 cells")
  expect_match(result$statusWhileCutting, "^Counting the cells")
  expect_match(result$statusDrawingWhileCutting, "^1 shape drawn. Click")
  expect_match(result$statusAfterFailedCut, "^1 shape drawn. Choose")
  ## Three kept cells, whatever the rotation and the scale.
  expect_identical(result$previewInside, rep(list(3L), 6L))
  expect_identical(result$pointsWhileDrawingAgain, 7L)
  expect_identical(result$sectionWhileDrawingAgain, "slice1")
  expect_identical(result$rowsInNewList, 1L)
  expect_identical(
    result$sectionsAfterSwitch,
    list("slice1", "spatial", "__subset__:slice1")
  )
  expect_identical(result$sourceRequested, "slice1")
  expect_identical(result$subsetAfterSwitchingBack, "__subset__:slice1")
  expect_identical(result$pointsOutsideFrameWithDraft, 0L)
})

test_that("a cut Trekker payload is still a valid Viewer payload", {
  payload <- .builder_content_spatial_demo_payload()
  evidence_cells <- vapply(payload$evidence, function(entry) entry$cell, 1L)
  keep <- payload$barcodes[sort(unique(c(2L, evidence_cells + 1L)))]
  expect_lt(length(keep), length(payload$barcodes))

  cut <- builder_region_subset_trekker(payload, keep)
  result <- builder_profile_trekker_payload(
    cut,
    builder_content_spatial_trekker_context(cut)
  )
  expect_true(result$valid, info = paste(result$diagnostics, collapse = ", "))
  expect_identical(result$normalized$cell_count, length(keep))
  ## The slide-wide figure keeps counting the whole slide.
  expect_gt(cut$meta$n_cells_full, cut$meta$n_cells)
  expect_identical(cut$barcodes, payload$barcodes[payload$barcodes %in% keep])
  expect_identical(
    vapply(cut$evidence, `[[`, "", "bc"),
    cut$barcodes[vapply(cut$evidence, `[[`, 1L, "cell") + 1L]
  )
})

test_that("a Viewer app keeps the full slide and adds the drawn regions", {
  skip_if_not_installed("png")
  object <- trekker_object()
  ## Tables of an earlier analysis must not stop the Build.
  object@misc$marker_genes <- list(
    cerebro_seurat = list(
      tissue_id = data.frame(
        tissue_id = factor(c("T1", "T2")),
        gene = c("G1", "G2")
      )
    )
  )
  record <- list(
    id = "trekker_region_app",
    label = "Trekker region app",
    make = function() list(object = object, format = "Built-in example")
  )
  entry <- builder_e2e_entry(record)
  root <- withr::local_tempdir()
  entry$snapshot <- builder_snapshot_seurat(
    object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  sections <- list(
    SPATIAL = list(polygons = list(region_of_tissue(object, "T2", "SPATIAL"))),
    slice1 = list(polygons = list(region_of_tissue(object, "T4")))
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- tolower(entry$snapshot$object_md5)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))
  ## Preserve the original section's rotated picture in the Viewer app.
  photo <- file.path(root, "photo.png")
  png::writePNG(array(0.5, dim = c(20L, 20L, 3L)), photo)
  cells <- builder_region_section_coordinates(object, "slice1")
  pictured <- object
  pictured@misc$cerebro_source_images <- list(
    slice1 = list(
      photo = list(
        histology_image = paste0(
          "data:image/png;base64,",
          jsonlite::base64_enc(readBin(photo, "raw", file.size(photo)))
        ),
        histology_image_bounds = c(
          xmin = min(cells$x),
          xmax = max(cells$x),
          ymin = min(cells$y),
          ymax = max(cells$y)
        ),
        image_label = "photo"
      )
    )
  )
  entry$settings$images <- builder_source_image_settings(
    builder_source_image_payload(pictured),
    file.path(root, "pictures")
  )
  entry$settings$images$slice1$photo$rotation <- 5
  appearance <- list(point_opacity = 0.5, point_size = 9)
  entry$settings$spatial_point_appearance <- list(slice1 = appearance)

  plan <- builder_freeze_plan(
    list(entry),
    file.path(root, "release"),
    make_app = TRUE,
    app_options = list(
      initial_dataset = entry$id,
      initial_page = "data_info",
      launch_browser = FALSE
    ),
    app_auth = list(enabled = FALSE, account_count = 0L, timeout_minutes = 15L)
  )
  expect_null(plan$error)
  handle <- builder_coordinator_prepare(plan, "region-app")
  result <- builder_execute_plan(
    plan,
    handle$stage,
    stats::setNames(list(entry$snapshot), entry$id)
  )
  expect_identical(result$state, "success", info = format(result$error))
  result$build_id <- handle$build_id
  published <- builder_coordinator_publish(handle, result)
  expect_true(isTRUE(published$published))
  expect_true(dir.exists(published$app_dir))
  config <- readRDS(file.path(published$app_dir, "cerebro_config.rds"))
  ## The added section is drawn like its source.
  points <- config$viewer_content[[1L]]$spatial_point_appearance
  expect_equal(points$slice1_subset_1, appearance)
  images <- config$spatial_images[[entry$id]]
  original <- file.path(published$app_dir, images$slice1$photo$path)
  cropped <- file.path(published$app_dir, images$slice1_subset_1$photo$path)
  expect_identical(
    unname(tools::md5sum(original)),
    unname(tools::md5sum(photo))
  )
  crop <- png::readPNG(cropped)
  expect_lt(prod(dim(crop)[1:2]), 20L * 20L)
  expect_true(any(crop[,, 4L] == 0) && any(crop[,, 4L] > 0))
  crb <- readCerebro(published$built[[1L]])
  expect_length(crb$getCellNames(), as.integer(ncol(object)))
  expect_setequal(
    crb$availableSpatial(),
    c("SPATIAL", "slice1", "SPATIAL_subset_1", "slice1_subset_1")
  )
  for (section in names(sections)) {
    expect_setequal(
      rownames(crb$getSpatialData(section)$coordinates),
      builder_region_section_coordinates(object, section)$cell_barcode
    )
    expect_setequal(
      rownames(crb$getSpatialData(paste0(section, "_subset_1"))$coordinates),
      cells_in_box(object, sections[[section]]$polygons[[1L]], section)
    )
  }
  expect_length(crb$marker_genes, 0L)

  ## This CRB, reused from a Project, holds every cell: CRB files alone would
  ## silently contain more than the region.
  reused <- entry
  reused$load_state <- "artifact_ready"
  reused$project_artifact <- list(plan_item = plan$items[[1L]])
  expect_identical(
    .builder_plan_region_error(reused)$error_code,
    "region_subset_reuses_full_crb"
  )
  expect_null(.builder_plan_region_error(reused, make_app = TRUE))
  review_cells <- function(entry) {
    .builder_review_item_from_entry(
      entry,
      list(),
      1L,
      1L,
      make_app = TRUE
    )$cell_count
  }
  expect_identical(review_cells(reused), as.integer(ncol(object)))
  ## A cropped CRB stays cropped in an app, and Review says so.
  reused$project_artifact$plan_item$spatial_subset_sections <- NULL
  expect_identical(review_cells(reused), as.integer(resolved$kept))
})

test_that("an open Project reuses a CRB only for the kind it was built for", {
  object <- trekker_object()
  entry <- builder_e2e_entry(list(
    id = "project_region",
    label = "Project region",
    make = function() list(object = object, format = "Built-in example")
  ))
  entry$revision <- 1L
  root <- withr::local_tempdir()
  entry$snapshot <- builder_snapshot_seurat(
    object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  cells <- builder_region_section_coordinates(object, "slice1")
  middle <- stats::median(cells$x)
  sections <- list(
    slice1 = list(
      polygons = list(square(
        min(cells$x) - 1,
        middle,
        min(cells$y) - 1,
        max(cells$y) + 1
      ))
    )
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- tolower(entry$snapshot$object_md5)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))
  ## The section is turned, so its picture is cut with the turned region.
  entry$settings$spatial_coordinate_transforms <- list(
    slice1 = list(schema_version = 1L, rotation_degrees = 30, scale = 1.5)
  )
  photo <- file.path(root, "photo.png")
  png::writePNG(array(0.5, dim = c(60L, 60L, 3L)), photo)
  pictured <- object
  pictured@misc$cerebro_source_images <- list(
    slice1 = list(
      photo = list(
        histology_image = paste0(
          "data:image/png;base64,",
          jsonlite::base64_enc(readBin(photo, "raw", file.size(photo)))
        ),
        histology_image_bounds = c(
          xmin = min(cells$x) - 500,
          xmax = max(cells$x) + 500,
          ymin = min(cells$y) - 500,
          ymax = max(cells$y) + 500
        ),
        image_label = "photo"
      )
    )
  )
  entry$settings$images <- builder_source_image_settings(
    builder_source_image_payload(pictured),
    file.path(root, "pictures")
  )
  freeze <- function(entry, name, make_app) {
    builder_freeze_plan(
      list(entry),
      file.path(root, name),
      make_app = make_app,
      app_options = list(
        initial_dataset = entry$id,
        initial_page = "data_info",
        launch_browser = FALSE
      ),
      app_auth = list(
        enabled = FALSE,
        account_count = 0L,
        timeout_minutes = 15L
      )
    )
  }
  build <- function(plan, name) {
    handle <- builder_coordinator_prepare(plan, name)
    result <- builder_execute_plan(
      plan,
      handle$stage,
      stats::setNames(list(entry$snapshot), entry$id)
    )
    expect_identical(result$state, "success", info = format(result$error))
    images <- lapply(result$spatial_images[[1L]], function(section) {
      lapply(section, function(image) image[grepl("bounds", names(image))])
    })
    result$build_id <- handle$build_id
    published <- builder_coordinator_publish(handle, result)
    list(result = result, published = published, images = images)
  }
  project <- file.path(root, "project")
  dir.create(project)
  plan <- freeze(entry, "app", TRUE)
  expect_null(plan$error)
  app <- build(plan, "project-region-app")
  expect_true("slice1_subset_1" %in% names(app$images))
  registered <- app$result
  registered$built <- stats::setNames(
    as.list(app$published$built),
    entry$id
  )
  artifacts <- builder_project_prepare_build_artifacts(
    list(items = plan$items),
    registered,
    project,
    list(),
    list(entry)
  )
  expect_null(artifacts$error)
  for_build <- function(artifacts, make_app) {
    builder_project_entries_for_build(
      list(entry),
      artifacts,
      project,
      make_app = make_app
    )[[1L]]
  }

  ## Another app reuses the app's CRB and gets the same cut picture.
  reused <- for_build(artifacts$artifacts, TRUE)
  expect_identical(reused$load_state, "artifact_ready")
  plan <- freeze(reused, "again", TRUE)
  expect_null(plan$error)
  again <- build(plan, "project-region-again")
  expect_identical(names(again$images), names(app$images))
  expect_equal(again$images, app$images)
  ## CRB files alone are built from the loaded source.
  expect_identical(for_build(artifacts$artifacts, FALSE), entry)

  ## A CRB cut down to the region is reused for CRB files, not for an app.
  cut <- artifacts$artifacts
  item <- jsonlite::unserializeJSON(cut[[1L]]$plan_payload)
  item$spatial_subset_sections <- NULL
  cut[[1L]]$plan_payload <- jsonlite::serializeJSON(item, digits = NA)
  expect_identical(for_build(cut, FALSE)$load_state, "artifact_ready")
  expect_identical(for_build(cut, TRUE), entry)

  ## The Project prepares this CRB without an app or its login. Pictures inside
  ## the CRB stay there when an app reuses it.
  entry$settings$spatial_image_storage <- "embedded"
  entry$settings$spatial_coordinate_transforms <- list()
  freeze_cache <- function(entry, full_regions) {
    builder_freeze_plan(
      list(entry),
      file.path(root, "cache"),
      full_regions = full_regions
    )
  }
  followed <- entry
  followed$settings$included_trajectories <- list(monocle2 = "lineage")
  expect_match(freeze_cache(followed, FALSE)$error, "keeps a region")
  expect_no_match(
    paste0("error: ", freeze_cache(followed, TRUE)$error),
    "keeps a region"
  )
  plan <- freeze_cache(entry, TRUE)
  expect_null(plan$error)
  expect_false(plan$make_app)
  expect_identical(plan$items[[1L]]$cell_count, as.integer(ncol(object)))
  handle <- builder_coordinator_prepare(plan, "project-region-cache")
  cached <- builder_execute_plan(
    plan,
    handle$stage,
    stats::setNames(list(entry$snapshot), entry$id)
  )
  expect_identical(cached$state, "success", info = format(cached$error))
  embedded <- builder_project_prepare_build_artifacts(
    list(items = plan$items),
    cached,
    project,
    list(),
    list(entry)
  )
  expect_null(embedded$error)
  reused <- for_build(embedded$artifacts, TRUE)
  expect_identical(reused$load_state, "artifact_ready")
  plan <- freeze(reused, "embedded", TRUE)
  expect_null(plan$error)
  app <- build(plan, "project-region-embedded")
  spatial <- readCerebro(app$published$built[[1L]])$spatial
  expect_length(spatial$slice1_subset_1$histology_images, 1L)
})

test_that("an app with a region on a Trekker slide is cut down to it", {
  ## The slide is no spatial section, so there is no section to add one to.
  object <- trekker_object()
  object@images <- list()
  object@reductions$SPATIAL <- NULL
  payload <- .builder_content_spatial_demo_payload()
  cells <- colnames(object)[seq_along(payload$barcodes)]
  payload$evidence <- lapply(payload$evidence, function(entry) {
    entry$bc <- cells[match(entry$bc, payload$barcodes)]
    entry
  })
  payload$barcodes <- cells
  for (index in seq_along(payload$moran)) {
    payload$moran[[index]]$gene <- rownames(object)[[index]]
  }
  object@misc$trekker <- payload
  entry <- builder_e2e_entry(list(
    id = "trekker_slide_region",
    label = "Trekker slide region",
    make = function() list(object = object, format = "Built-in example")
  ))
  root <- withr::local_tempdir()
  entry$snapshot <- builder_snapshot_seurat(
    object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  reach <- diff(range(payload$x)) * 0.3
  sections <- list(
    trekker = list(
      polygons = list(square(
        payload$x[[1L]] - reach,
        payload$x[[1L]] + reach,
        payload$y[[1L]] - reach,
        payload$y[[1L]] + reach
      ))
    )
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  expect_lt(resolved$kept, ncol(object))
  resolved$source_md5 <- tolower(entry$snapshot$object_md5)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))
  plan <- builder_freeze_plan(
    list(entry),
    file.path(root, "release"),
    make_app = TRUE,
    app_options = list(
      initial_dataset = entry$id,
      initial_page = "data_info",
      launch_browser = FALSE
    ),
    app_auth = list(enabled = FALSE, account_count = 0L, timeout_minutes = 15L)
  )
  expect_null(plan$error)
  expect_identical(plan$items[[1L]]$cell_count, as.integer(resolved$kept))
  handle <- builder_coordinator_prepare(plan, "trekker-slide-region")
  result <- builder_execute_plan(
    plan,
    handle$stage,
    stats::setNames(list(entry$snapshot), entry$id)
  )
  expect_identical(result$state, "success", info = format(result$error))
})

test_that("a region leaves the share of cells an app draws alone", {
  ## An app keeps every cell, so a small region in a large dataset must not
  ## make the overview draw all of them.
  region <- list(
    sections = list(slice1 = list()),
    resolved = list(kept = 1251L)
  )
  entry <- list(
    id = "ds",
    profile = list(n_cells = 1000000L),
    dataset_profile = list(spatial = list(section_names = "slice1")),
    settings = list(
      overview_percentage_cells_to_show = builder_default_percentage_cells_to_show(
        1000000
      )
    )
  )
  drawn <- builder_region_subset_set(entry, region)
  expect_identical(drawn$settings$spatial_region_subset, region)
  expect_identical(
    drawn$settings$overview_percentage_cells_to_show,
    entry$settings$overview_percentage_cells_to_show
  )
  cleared <- builder_region_subset_set(drawn, list())
  expect_identical(cleared$settings$spatial_region_subset, list())

  ## A region on a Trekker slide cuts the app down to fewer cells.
  names(region$sections) <- "trekker"
  cut <- builder_region_subset_set(entry, region)
  expect_identical(cut$settings$overview_percentage_cells_to_show, 100)
  expect_identical(
    builder_region_subset_set(
      cut,
      list()
    )$settings$overview_percentage_cells_to_show,
    entry$settings$overview_percentage_cells_to_show
  )
})

test_that("overlapping regions that leave no cells fail with a clear error", {
  object <- trekker_object()
  ## slice1 and SPATIAL hold the same cells; keeping T1 in slice1 and T3 in
  ## SPATIAL leaves zero cells in common.
  disjoint <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T1", "slice1"))),
    SPATIAL = list(polygons = list(region_of_tissue(object, "T3", "SPATIAL")))
  )
  expect_error(
    builder_region_subset_cells(object, disjoint),
    "leave no cells to keep"
  )
  expect_error(
    builder_region_subset_trekker(object@misc$trekker, "NOT_A_CELL"),
    "leave no Trekker cells to keep"
  )
})

test_that("preflight blocks combining a region with immune repertoire tables", {
  object <- trekker_object()
  record <- list(
    id = "trekker_region_immune",
    label = "Trekker immune",
    make = function() list(object = object, format = "Built-in example")
  )
  entry <- builder_e2e_entry(record)
  entry$snapshot <- list(object_md5 = strrep("e", 32L))
  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T2")))
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- strrep("e", 32L)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))

  immune_manifest <- list(
    immune_repertoire = list(disposition = "preserved")
  )
  expect_identical(
    .builder_plan_region_error(entry, manifest = immune_manifest)$error_code,
    "region_subset_with_immune_repertoire"
  )
  motif_manifest <- list(
    hla_tcr_motifs = list(disposition = "attached")
  )
  expect_identical(
    .builder_plan_region_error(entry, manifest = motif_manifest)$error_code,
    "region_subset_with_immune_repertoire"
  )
  filtered_manifest <- list(
    immune_repertoire = list(disposition = "filtered")
  )
  expect_null(.builder_plan_region_error(entry, manifest = filtered_manifest))
})

test_that("a rotated and scaled section keeps its pre-cut pivot after cutting", {
  object <- trekker_object()
  record <- list(
    id = "trekker_region_rotated",
    label = "Trekker rotated",
    make = function() list(object = object, format = "Built-in example")
  )
  entry <- builder_e2e_entry(record)
  root <- withr::local_tempdir()
  entry$snapshot <- builder_snapshot_seurat(
    object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T2")))
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- tolower(entry$snapshot$object_md5)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))
  entry$settings$spatial_coordinate_transforms <- list(
    slice1 = list(schema_version = 1L, rotation_degrees = 30, scale = 1.5)
  )

  raw_full <- builder_region_section_coordinates(object, "slice1")
  rownames(raw_full) <- raw_full$cell_barcode
  full_pivot <- c(
    x = (min(raw_full$x) + max(raw_full$x)) / 2,
    y = (min(raw_full$y) + max(raw_full$y)) / 2
  )
  transformed_full <- .spx_apply_coordinate_transform(
    raw_full,
    list(rotation_degrees = 30, scale = 1.5)
  )

  plan <- builder_freeze_plan(
    list(entry),
    file.path(root, "release"),
    make_app = FALSE
  )
  expect_null(plan$error)
  handle <- builder_coordinator_prepare(plan, entry$id)
  result <- builder_execute_plan(
    plan,
    handle$stage,
    stats::setNames(list(entry$snapshot), entry$id)
  )
  expect_identical(result$state, "success", info = format(result$error))
  result$build_id <- handle$build_id
  published <- builder_coordinator_publish(handle, result)
  expect_true(isTRUE(published$published))

  crb <- readCerebro(published$built[[1L]])
  spatial <- crb$getSpatialData("slice1")
  expect_equal(spatial$coordinate_transform$pivot, full_pivot)
  coords <- spatial$coordinates
  coords_barcodes <- coords$cell_barcode %||% rownames(coords)
  matched <- match(coords_barcodes, transformed_full$cell_barcode)
  expect_identical(length(matched), nrow(coords))
  expect_false(anyNA(matched))
  expect_equal(coords$x, transformed_full$x[matched], tolerance = 1e-8)
  expect_equal(coords$y, transformed_full$y[matched], tolerance = 1e-8)

  inverted <- .spx_invert_coordinate_transform(
    coords,
    spatial$coordinate_transform
  )
  expect_equal(inverted$x, raw_full$x[matched], tolerance = 1e-8)
  expect_equal(inverted$y, raw_full$y[matched], tolerance = 1e-8)
})

test_that("precomputed whole-slide analyses are cleared when a region is kept", {
  object <- trekker_object()
  object@misc$marker_genes <- list(
    cerebro_seurat = list(
      tissue_id = data.frame(
        tissue_id = factor(c("T1", "T2")),
        gene = c("G1", "G2"),
        stringsAsFactors = FALSE
      )
    )
  )
  object@misc$most_expressed_genes <- list(
    tissue_id = data.frame(
      tissue_id = factor(c("T1", "T2")),
      gene = c("G1", "G2"),
      pct = c(10, 20),
      stringsAsFactors = FALSE
    )
  )
  object@misc$enriched_pathways <- list(
    cerebro_GSVA = list(tissue_id = data.frame(name = "P1"))
  )
  object@misc$mean_expression <- list(tissue_id = data.frame(gene = "G1"))
  object@misc$trees <- list(tissue_id = list(tip.label = c("T1", "T2")))

  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T2")))
  )
  cut_obj <- builder_region_subset_apply(object, list(sections = sections))
  expect_null(cut_obj@misc$marker_genes)
  expect_null(cut_obj@misc$most_expressed_genes)
  expect_null(cut_obj@misc$enriched_pathways)
  expect_null(cut_obj@misc$mean_expression)
  expect_null(cut_obj@misc$trees)

  ## Fresh analyses selected in the Builder still run on the kept cells, while
  ## stale whole-slide marker genes are dropped from the built CRB and manifest.
  record <- list(
    id = "trekker_region_analyses",
    label = "Trekker analyses",
    make = function() list(object = object, format = "Built-in example")
  )
  entry <- builder_e2e_entry(record)
  root <- withr::local_tempdir()
  entry$snapshot <- builder_snapshot_seurat(
    object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- tolower(entry$snapshot$object_md5)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))
  entry$settings$analyses <- "most_expressed"

  state <- builder_dataset_state(entry)
  expect_identical(state$manifest$marker_genes$status, "not_applicable")
  expect_identical(state$manifest$most_expressed_genes$disposition, "generated")

  plan <- builder_freeze_plan(
    list(entry),
    file.path(root, "release"),
    make_app = FALSE
  )
  expect_null(plan$error)
  handle <- builder_coordinator_prepare(plan, entry$id)
  result <- builder_execute_plan(
    plan,
    handle$stage,
    stats::setNames(list(entry$snapshot), entry$id)
  )
  expect_identical(result$state, "success", info = format(result$error))
  result$build_id <- handle$build_id
  published <- builder_coordinator_publish(handle, result)
  expect_true(isTRUE(published$published))

  crb <- readCerebro(published$built[[1L]])
  expect_length(crb$marker_genes, 0L)
  expect_true(length(crb$most_expressed_genes) > 0L)
})

test_that("trekker subsetting handles high double indices and NULL slots cleanly", {
  n <- 100005L
  barcodes <- paste0("C", seq_len(n))
  trekker <- list(
    barcodes = barcodes,
    x = as.numeric(seq_len(n)),
    y = as.numeric(seq_len(n)),
    conf = NULL,
    fields = NULL,
    evidence = list(
      list(cell = 100000, bc = barcodes[[100001L]]),
      list(cell = 2, bc = barcodes[[3L]])
    ),
    meta = list(n_cells = n)
  )
  cut <- builder_region_subset_trekker(
    trekker,
    c(barcodes[[100001L]], barcodes[[100002L]])
  )
  expect_null(cut$conf)
  expect_null(cut$fields)
  expect_length(cut$evidence, 1L)
  expect_identical(cut$evidence[[1L]]$cell, 0L)
  expect_identical(cut$evidence[[1L]]$bc, barcodes[[100001L]])
  expect_identical(cut$meta$n_cells, 2L)
})

test_that("region subset normalization rejects non-record section counts", {
  expect_error(
    builder_region_subset_normalize(list(
      sections = list(
        slice1 = list(polygons = list(list(x = c(0, 1, 1), y = c(0, 0, 1))))
      ),
      resolved = list(
        source_md5 = strrep("a", 32L),
        cells = list(schema_version = 2L, count = 1, md5 = strrep("a", 32L)),
        kept = 1L,
        total = 2L,
        group_levels = list(),
        sections = list(slice1 = "not_a_record")
      )
    )),
    "section counts must be a named list of records"
  )
})

test_that("deferred h5ad streaming is disabled when a region subset is active", {
  fake_file <- tempfile(fileext = ".h5ad")
  writeLines("placeholder", fake_file)
  on.exit(unlink(fake_file), add = TRUE)
  info <- file.info(fake_file)
  object <- trekker_object()
  object@misc$.cerebro_deferred_h5ad <- list(
    file = fake_file,
    source = list(size = info$size, modified = info$mtime),
    n_cells = ncol(object),
    n_genes = nrow(object),
    layer_sources = list(data = "X")
  )
  item <- list(
    expression_backend = "h5",
    analyses = list(),
    has_trekker = FALSE,
    layer = "data",
    spatial_region_subset = list(
      sections = list(
        slice1 = list(polygons = list(list(x = c(0, 1, 1), y = c(0, 0, 1))))
      )
    )
  )
  expect_null(.builder_build_deferred_h5ad_stream(object, item))
})

test_that("freeze drops custom color overrides for levels removed by a region", {
  object <- trekker_object()
  record <- list(
    id = "region_color_overrides",
    label = "Region color overrides",
    make = function() list(object = object, format = "Built-in example")
  )
  entry <- builder_e2e_entry(record)
  root <- withr::local_tempdir()
  entry$snapshot <- builder_snapshot_seurat(
    object,
    file.path(root, "snapshot"),
    available_bytes = 2^40
  )
  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(object, "T2")))
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- tolower(entry$snapshot$object_md5)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))
  entry$settings$group_color_overrides <- list(
    tissue_id = c(T1 = "#112233", T2 = "#445566")
  )
  plan <- builder_freeze_plan(
    list(entry),
    file.path(root, "release"),
    make_app = FALSE
  )
  expect_null(plan$error)
  item <- plan$items[[1L]]
  expect_identical(item$group_color_overrides$tissue_id, c(T2 = "#445566"))
  expect_identical(item$color_custom_count, 1L)
})

test_that("legacy SlideSeq @images missing misc slot are upgraded for region subsetting", {
  skip_if_not_installed("Seurat")
  skip_if_not_installed("SeuratObject")
  object <- trekker_object()
  ## Strip the `misc` slot from a SlideSeq image to reproduce legacy vendor
  ## Trekker RDS objects saved under older SeuratObject releases.
  img <- object@images$slice1
  attr(img, "misc") <- NULL
  expect_false(isTRUE(methods::validObject(img, test = TRUE)))
  object@images$slice1 <- img

  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(rds), add = TRUE)
  saveRDS(object, rds)

  loaded <- builder_read_object(rds)
  expect_null(loaded$error)
  norm <- attr(loaded$object, "builder_image_normalization")
  expect_identical(norm$repaired, "slice1")
  expect_length(norm$dropped, 0L)
  expect_true(isTRUE(methods::validObject(
    loaded$object@images$slice1,
    test = TRUE
  )))

  sections <- list(
    slice1 = list(polygons = list(region_of_tissue(loaded$object, "T2")))
  )
  cut_direct <- builder_region_subset_apply(object, list(sections = sections))
  cut_loaded <- builder_region_subset_apply(
    loaded$object,
    list(sections = sections)
  )
  expect_identical(colnames(cut_direct), colnames(cut_loaded))
  expect_gt(ncol(cut_loaded), 0L)
  expect_lt(ncol(cut_loaded), ncol(object))
})

test_that("un-upgradable @images entries are isolated in memory with provenance", {
  skip_if_not_installed("Seurat")
  skip_if_not_installed("SeuratObject")
  object <- trekker_object()
  broken <- structure(list(bad = TRUE), class = "BrokenLegacyImage")
  object@images$corrupt <- broken
  expect_warning(
    res <- builder_normalize_legacy_seurat_images(object),
    "corrupt"
  )
  expect_identical(res$dropped, "corrupt")
  expect_false("corrupt" %in% names(res$object@images))
  expect_true("slice1" %in% names(res$object@images))
  expect_true(nzchar(res$dropped_reasons$corrupt))
  ## The page names it from here; the import worker's warning is not shown.
  profile <- builder_dataset_profile(
    res$object,
    list(type = "file", location = "legacy.rds")
  )
  expect_identical(profile$spatial$skipped_sections, "corrupt")
})

test_that("builder_region_crop_images crops and masks background images to the drawn polygon", {
  skip_if_not_installed("png")
  tmp <- tempfile("region-crop-")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  img_path <- file.path(tmp, "tissue.png")
  arr <- array(0.5, dim = c(100L, 100L, 3L))
  arr[56L, 61L, 1L] <- 1
  png::writePNG(arr, img_path)
  rec <- list(
    source_path = img_path,
    source_content_md5 = tolower(unname(as.character(tools::md5sum(img_path)))),
    bytes = unname(file.size(img_path)),
    mime = "image/png",
    width = 100L,
    height = 100L,
    base_bounds = list(xmin = 0, xmax = 100, ymin = 0, ymax = 100),
    dx = 0,
    dy = 0,
    scale = 1,
    rotation = 0,
    flip_x = TRUE,
    flip_y = TRUE,
    image_label = "tissue.png",
    source = list(name = "tissue.png", type = "image/png")
  )
  images <- list(slice1 = list("tissue.png" = rec))
  region_subset <- list(
    sections = list(
      slice1 = list(
        polygons = list(list(x = c(20, 60, 40), y = c(30, 30, 80)))
      )
    )
  )
  cropped <- builder_region_crop_images(
    images,
    region_subset,
    file.path(tmp, "out")
  )
  res <- cropped[["slice1"]][["tissue.png"]]
  expect_identical(res$width, 40L)
  expect_identical(res$height, 50L)
  expect_equal(res$base_bounds$xmin, 20)
  expect_equal(res$base_bounds$xmax, 60)
  expect_equal(res$base_bounds$ymin, 30)
  expect_equal(res$base_bounds$ymax, 80)
  out_arr <- png::readPNG(res$source_path)
  expect_identical(dim(out_arr), c(50L, 40L, 4L))
  ## Top-left corner of the triangle's bounding box is outside the triangle (transparent).
  expect_equal(out_arr[1L, 1L, 4L], 0)
  ## Center of the triangle is inside (opaque).
  expect_equal(out_arr[35L, 20L, 4L], 1)
  expect_equal(out_arr[25L, 20L, 1L], 1)
  expect_false(res$flip_x || res$flip_y)

  ## Grey with transparency is cut like any other picture.
  png::writePNG(arr[,, 1:2], img_path)
  grey <- builder_region_crop_images(
    images,
    region_subset,
    file.path(tmp, "out")
  )
  expect_equal(grey$slice1$tissue.png$base_bounds, res$base_bounds)

  ## A picture that cannot be cut stays whole, and the Build says so.
  writeLines("not a picture", img_path)
  expect_warning(
    whole <- builder_region_crop_images(
      images,
      region_subset,
      file.path(tmp, "out")
    ),
    "could not be read to cut it: slice1/tissue.png",
    fixed = TRUE
  )
  expect_identical(whole$slice1$tissue.png$source_path, img_path)
  png::writePNG(arr, img_path)
  region_subset$sections$slice1$polygons <- list(square(200, 260, 30, 80))
  expect_warning(
    builder_region_crop_images(images, region_subset, file.path(tmp, "out")),
    "lies outside the region: slice1/tissue.png",
    fixed = TRUE
  )
})
