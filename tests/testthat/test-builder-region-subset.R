## Slow Builder integration tests (app sourcing, worker processes): CI only.
skip_on_cran()

## Keeping only the cells inside regions drawn on a spatial section: the pure
## geometry, the stored settings, the plan identity and a real build.
builder_e2e_source_runtime(environment())
builder_repo_source("review.R", local = environment())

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
      sections = list(slice1 = list(kept = 3L, total = 10L)),
      locked = list(SPATIAL = "slice1")
    )
  ))
  expect_identical(subset$resolved$locked, list(SPATIAL = "slice1"))
  stored <- jsonlite::toJSON(
    subset,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA
  )
  restored <- jsonlite::fromJSON(as.character(stored), simplifyVector = FALSE)
  expect_equal(builder_region_subset_normalize(restored), subset)
  ## A Project of an older version does not say which sections are locked.
  restored$resolved$locked <- NULL
  expect_length(builder_region_subset_normalize(restored)$resolved$locked, 0L)
})

test_that("a region locks the sections that show the same cells, no others", {
  object <- trekker_object()
  ## Two slides with different cells; the SPATIAL reduction holds all of them.
  slide <- function(tissues, key) {
    frame <- builder_region_section_coordinates(object, "slice1")
    frame <- frame[
      frame$cell_barcode %in%
        colnames(object)[object$tissue_id %in% tissues],
    ]
    methods::new(
      "SlideSeq",
      coordinates = data.frame(
        x = frame$x,
        y = frame$y,
        cells = frame$cell_barcode,
        row.names = frame$cell_barcode
      ),
      assay = "RNA",
      key = key
    )
  }
  slide_a <- slide(c("T1", "T2"), "slidea_")
  slide_b <- slide(c("T3", "T4"), "slideb_")
  twin <- slide(c("T1", "T2"), "trekker_")
  region_a <- region_of_tissue(object, "T1")
  region_b <- region_of_tissue(object, "T3")
  object[["slice1"]] <- NULL
  object[["slide_a"]] <- slide_a
  object[["slide_b"]] <- slide_b

  expect_identical(
    builder_region_locked_sections(object, "slide_a"),
    list(SPATIAL = "slide_a")
  )
  expect_identical(
    builder_region_locked_sections(object, c("slide_a", "slide_b")),
    list(SPATIAL = c("slide_a", "slide_b"))
  )
  expect_identical(
    builder_region_locked_sections(object, "SPATIAL"),
    list(slide_a = "SPATIAL", slide_b = "SPATIAL")
  )
  ## Each slide can be cut by itself; cells in no slide stay.
  resolved <- builder_region_subset_resolve(
    object,
    list(
      slide_a = list(polygons = list(region_a)),
      slide_b = list(polygons = list(region_b))
    )
  )
  expect_identical(resolved$sections$slide_a$kept, 1250L)
  expect_identical(resolved$sections$slide_b$kept, 1250L)
  expect_identical(
    resolved$kept,
    2500L + sum(object$tissue_id == "outlier")
  )
  expect_identical(resolved$locked, list(SPATIAL = c("slide_a", "slide_b")))

  # Section exclusions and circles count each rejected cell once.
  polygons <- list(slide_a = list(polygons = list(region_a)))
  scoped <- builder_region_subset_resolve(
    object, polygons, excluded_sections = "slide_b"
  )
  expect_identical(scoped$kept, 1250L)
  selected <- builder_region_subset_resolve(object, polygons, inside_only = TRUE)
  expect_identical(selected$cells, scoped$cells)
  expect_identical(selected$excluded_by_section, 0L)
  selected$source_md5 <- strrep("a", 32L)
  strict <- builder_region_subset_normalize(list(
    sections = polygons, resolved = selected, inside_only = TRUE
  ))
  expect_true(strict$inside_only)
  strict_crop <- builder_region_subset_apply(object, strict, expected = selected$cells)
  expect_true(all(strict_crop$tissue_id == "T1"))
  expect_identical(
    scoped$excluded_by_section,
    as.integer(ncol(object) - length(SeuratObject::Cells(slide_a)))
  )
  expect_identical(scoped$total - scoped$kept - scoped$excluded_by_section, 1250L)
  cropped <- builder_region_subset_apply(
    object,
    list(sections = polygons, excluded_sections = "slide_b"),
    expected = scoped$cells
  )
  expect_identical(names(cropped@images), "slide_a")
  expect_true(all(cropped$tissue_id == "T1"))

  ## The worker refuses a second region on the same cells, which the page can
  ## still send while the first one is being cut.
  region_all <- region_of_tissue(object, "T1", section = "SPATIAL")
  both <- list(
    slide_a = list(polygons = list(region_a)),
    SPATIAL = list(polygons = list(region_all))
  )
  expect_error(
    builder_region_subset_resolve(object, both, added = "SPATIAL"),
    "already cut in slide_a. To draw here instead, clear that region first",
    fixed = TRUE
  )
  ## An older Project can have such regions; they stay, and can be redrawn.
  expect_identical(
    builder_region_subset_resolve(object, both, added = character())$sections,
    builder_region_subset_resolve(object, both)$sections
  )
  expect_identical(
    builder_region_subset_resolve(
      object,
      list(
        slide_a = list(polygons = list(region_a)),
        slide_b = list(polygons = list(region_b))
      ),
      added = "slide_b"
    )$kept,
    resolved$kept
  )

  ## An image can have the name of the Trekker section.
  object[["trekker"]] <- twin
  locations <- builder_region_section_coordinates(object, "slide_a")
  object@misc$trekker <- list(
    barcodes = locations$cell_barcode,
    x = locations$x,
    y = locations$y
  )
  expect_identical(
    builder_region_locked_sections(object, "slide_b"),
    list(SPATIAL = "slide_b")
  )
  object[["trekker"]] <- NULL
  expect_error(
    builder_region_subset_resolve(
      object,
      list(
        trekker = list(polygons = list(region_a)),
        slide_a = list(polygons = list(region_a))
      ),
      added = "slide_a"
    ),
    "already cut in Trekker physical space",
    fixed = TRUE
  )
})

test_that("the canvas draws regions in raw coordinates and sends them", {
  skip_if(Sys.which("node") == "", "node not on PATH")
  skip_if_not_installed("jsonlite")
  output <- tryCatch(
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
      stdout = TRUE,
      stderr = TRUE
    ),
    error = function(error) NULL
  )
  skip_if(is.null(output), "node cannot be launched from this R test process")
  expect_identical(attr(output, "status") %||% 0L, 0L, info = output)
  result <- jsonlite::fromJSON(tail(output, 1L), simplifyVector = FALSE)

  expect_match(result$statusBefore, "All cells are kept")
  expect_identical(result$drawingPressed, "true")
  expect_match(result$statusWhileDrawing, "4 points")
  expect_match(result$statusAfterClose, "confirm this draft")

  ## The clicks were placed on the screen positions of four points drawn with
  ## a 30 degree rotation and a 1.5 scale; the shape is those points in raw
  ## coordinates.
  expect_identical(result$applied$action, "apply")
  expect_identical(result$applied$viewKey, "view-a")
  expect_lt(result$previewDraftPoints, result$fullDraftPoints)
  expect_true(result$draftHasTint)
  expect_false(result$previewHasTint)
  expect_true(result$previewHasDashedOutline)
  expect_identical(result$previewPressed, "true")
  expect_identical(result$restoredDraftPoints, result$fullDraftPoints)
  expect_identical(result$eventsDuringPreview, 0L)
  expect_gt(result$draftPreviewZoom, 1)
  expect_equal(result$restoredPreviewZoom, 1)
  expect_identical(result$modeAfterUndoFromPreview, "drawing")
  expect_identical(result$shapeAfterUndoFromPreview, "Add shape")
  expect_identical(result$modeAfterUndoLastPreviewShape, "idle")
  expect_true(result$previewHiddenAfterUndo)
  expect_true(result$drawEnabledAfterUndo)
  expect_identical(result$draftInvalidationOnSwitch, "discard_draft")
  expect_identical(result$draftModeAfterReturn, "idle")
  expect_true(result$confirmedBlocksDrawing)
  expect_identical(result$confirmedMode, "confirmed")
  expect_true(result$confirmedAllowsClearing)
  expect_identical(result$closedTwice, 2L)
  expect_identical(result$remainingAfterUndo, 1L)
  expect_true(result$discardVisibleWithSeveralPoints)
  expect_true(result$discardHiddenWithOneShape)
  expect_true(result$discardVisibleWithTwoShapes)
  expect_true(result$discardHiddenAfterUndo)
  expect_identical(result$shapeWhileDrawing, "Close shape")
  expect_identical(result$shapeAfterExplicitClose, "Add shape")
  expect_true(result$emptyDraftActionsHidden)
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

  expect_match(result$statusStored, "Keeping 1,250 of 5,020 cells")
  expect_true(result$clearEnabled)
  expect_true(result$clearAllHiddenForOne)
  expect_true(result$clearAllShownForSeveral)
  expect_true(result$singleElsewhereHasOneClear)
  expect_identical(result$clearSingleElsewhereAction, "clear_all")
  expect_true(result$multipleElsewhereHasClearAll)
  expect_identical(result$clearEvent$action, "clear")
  expect_identical(result$clearAllEvent$action, "clear_all")

  ## Only the overlay of one section has raw coordinates to draw on.
  expect_identical(result$drawingInSeparate, "false")
  expect_match(result$statusSeparate, "All ROIs")
  expect_true(result$drawDisabledInSeparate)
  expect_true(result$drawDisabledInRoi)
  expect_identical(result$separateEvents, 0L)
  expect_true(result$tooltipHiddenWhileDrawing)
  expect_match(result$statusReplacingStored, "confirm this draft")
  expect_match(result$statusAfterEscape, "Keeping 1,250 of 5,020 cells")
  expect_identical(result$eventsAfterEscape, 1L)
  expect_identical(result$doubleClickVertexCount, 3L)
  expect_identical(result$drawingBeforeUndo, "false")
  expect_identical(result$drawingAfterUndo, "false")
  expect_identical(result$undoClosedAction, "discard_draft")
  expect_true(result$confirmDisabledAfterUndoEscape)

  expect_identical(result$clearOfDraft, list("apply", "discard_draft"))
  expect_identical(result$clearWhileWaiting, list("apply", "discard_draft"))
  expect_identical(result$confirmedNonce, result$expectedConfirmedNonce)
  expect_match(result$statusDrawingOn, "2 points")
  expect_match(result$statusAppliedBack, "Keeping 3 of 4 cells")
  expect_match(result$statusWhileCutting, "confirm this draft")
  ## Three kept cells, whatever the rotation and the scale.
  expect_identical(result$previewInside, rep(list(3L), 6L))
  expect_identical(result$pointsWhileDrawingAgain, 7L)
  expect_identical(result$sectionWhileDrawingAgain, "slice1")
  ## A stored region stays in the section menu, below its own section, while
  ## another section is shown.
  menu <- list("slice1", "__subset__:slice1", "spatial")
  expect_identical(result$subsetLabel, "\u21b3 Subset of slice1")
  expect_identical(result$menuInOtherSection, menu)
  expect_identical(
    result$choosingFromOtherSection,
    list(value = "slice1", reachesShiny = TRUE)
  )
  expect_identical(result$shownAfterSwitchingBack, "__subset__:slice1")
  expect_identical(result$pointsAfterSwitchingBack, 1L)
  expect_identical(result$menuWithoutPreview, menu)
  expect_identical(result$menuAfterClearing, list("slice1", "spatial"))
  expect_true(result$drawEnabledInOtherSection)
  ## A section that shows the same cells offers no second region, says where the
  ## region is, and can clear it.
  expect_identical(
    result$statusElsewhere,
    paste(
      "Keeping 3 of 7 cells. These cells are already cut in slice1 and slice9.",
      "To draw here instead, choose \"Clear\" first."
    )
  )
  expect_true(result$drawDisabledElsewhere)
  expect_identical(
    result$drawTitleElsewhere,
    "These cells are already cut in slice1 and slice9."
  )
  expect_identical(result$drawTitleAfterClearing, "Draw a region")
  expect_identical(result$drawingElsewhere, "false")
  expect_true(result$clearEnabledElsewhere)
  expect_identical(result$eventsElsewhere, list("clear"))
  expect_true(result$drawEnabledAfterClearing)
  expect_identical(
    result$menuWithoutItsSection,
    list(values = list("elsewhere"), selected = "elsewhere")
  )

  ## The menu names what is on screen: one point is inside the region, and all
  ## of them belong to the section.
  region <- list("__subset__:slice1", 1L)
  section <- list("slice1", 4L)
  expect_identical(result$askedForSection, "")
  expect_identical(result$askedForRegion, "slice1")
  expect_identical(result$secondChoiceWins, region)
  expect_identical(result$menuInSeparateRois, "slice1")
  expect_false(result$subsetFromSeparateRois)
  expect_identical(result$switchesToAllRois, list("", 1L))
  expect_identical(result$afterAllRois, region)
  expect_identical(result$plainSectionStays, section)
  expect_identical(result$asksForAllRoisAtOnce, 1L)
  expect_identical(result$regionStillComing, "slice1")
  expect_identical(result$regionAfterLoading, region)
  expect_identical(result$regionAfterSeparateRois, region)
  expect_identical(result$sectionAfterSingleRoi, section)
  expect_identical(
    result$sentRois,
    list("__separate__", "__separate__", "R1", "")
  )
  expect_identical(result$thirdChoiceWins, region)
  expect_identical(result$allCellsStay, section)
  expect_identical(result$sectionOpenedAnew, section)
  expect_identical(result$regionChosenTwice, region)
  expect_identical(result$regionAfterOtherDataset, region)
  expect_identical(result$regionAfterRefusal, region)
  expect_identical(
    result$trekkerNames,
    list(
      "\u21b3 Subset of Trekker physical space",
      "These cells are already cut in Trekker physical space.",
      "Remove the subset of Trekker physical space"
    )
  )
  expect_identical(result$clearTitleAgain, "Remove Subset of slice1")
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

test_that("a kept region builds into a generated Viewer app", {
  skip_if_not_installed("png")
  object <- trekker_object()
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
    slice1 = list(polygons = list(region_of_tissue(object, "T4")))
  )
  resolved <- builder_region_subset_resolve(object, sections, entry$levels)
  resolved$source_md5 <- tolower(entry$snapshot$object_md5)
  entry$settings$spatial_region_subset <- builder_region_subset_normalize(list(
    sections = sections,
    resolved = resolved
  ))
  ## A rotated picture is not cut, and the result has to say so.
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
  expect_match(
    published$warnings,
    "Keeping the full rotated image: slice1/photo",
    fixed = TRUE
  )
  expect_true(dir.exists(published$app_dir))
  crb <- readCerebro(published$built[[1L]])
  expect_identical(length(crb$getCellNames()), resolved$kept)
})

test_that("the default overview share follows the cells a region keeps", {
  stored <- function(kept) {
    list(
      sections = list(
        slice1 = list(polygons = list(square(0, 1, 0, 1)))
      ),
      resolved = list(
        source_md5 = strrep("a", 32L),
        cells = list(schema_version = 2L, count = kept, md5 = strrep("a", 32L)),
        kept = kept,
        total = 1000000L,
        group_levels = list(),
        sections = list()
      )
    )
  }
  entry_with <- function(percentage) {
    list(
      id = "ds",
      profile = list(n_cells = 1000000L),
      settings = list(overview_percentage_cells_to_show = percentage)
    )
  }
  full_default <- builder_default_percentage_cells_to_show(1000000)
  kept_default <- builder_default_percentage_cells_to_show(1251)
  expect_gt(kept_default, full_default)

  ## The default becomes the one of a dataset of the kept size, and goes back
  ## to the full-size default when the region is cleared.
  entry <- builder_region_subset_set(entry_with(full_default), stored(1251L))
  expect_identical(
    entry$settings$overview_percentage_cells_to_show,
    builder_default_percentage_cells_to_show(1251)
  )
  expect_identical(entry$settings$spatial_region_subset, stored(1251L))
  ## A new region with another size moves it again.
  entry <- builder_region_subset_set(entry, stored(2500L))
  expect_identical(
    entry$settings$overview_percentage_cells_to_show,
    builder_default_percentage_cells_to_show(2500)
  )
  entry <- builder_region_subset_set(entry, list())
  expect_identical(
    entry$settings$overview_percentage_cells_to_show,
    full_default
  )
  expect_identical(entry$settings$spatial_region_subset, list())

  ## A value the user chose is never replaced.
  chosen <- builder_region_subset_set(entry_with(35), stored(1251L))
  expect_identical(chosen$settings$overview_percentage_cells_to_show, 35)
  chosen <- builder_region_subset_set(chosen, list())
  expect_identical(chosen$settings$overview_percentage_cells_to_show, 35)

  ## Nothing is invented for a dataset without the setting.
  bare <- builder_region_subset_set(
    list(id = "ds", profile = list(n_cells = 1000000L), settings = list()),
    stored(1251L)
  )
  expect_null(bare$settings$overview_percentage_cells_to_show)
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
