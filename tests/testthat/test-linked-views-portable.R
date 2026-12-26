test_that("current Linked views state round-trips through the JSON validator", {
  root <- system.file("viewer", package = "CerebroNexus")
  helpers <- new.env(parent = globalenv())
  sys.source(file.path(root, "coordinated_views", "config.R"), envir = helpers)
  cells <- c("cell-1", "cell-2")

  config <- list(
    schema = "cerebronexus-linked-view",
    version = 1L,
    created_at = "2026-08-27T12:00:00Z",
    dataset = list(
      cell_count = 2L,
      cell_fingerprint = helpers$cv_config_cell_fingerprint(cells)
    ),
    selection = list(
      cells = "cell-1",
      source = "umap",
      geometry = list(
        space = "projection::umap",
        mode = "box",
        polygon = list(c(0.1, 0.1), c(0.5, 0.1), c(0.5, 0.5), c(0.1, 0.5))
      )
    ),
    view = list(
      colour = list(
        mode = "__gene_panels__",
        genes = "CD3D",
        gene = NULL,
        rgb_genes = character(),
        clip = 0.05
      ),
      projections = "umap",
      spatial_sections = character(),
      active_spatial = NULL,
      filters = structure(list(), names = character()),
      hidden_levels = list(list(group = "cell_type", levels = "T cells")),
      display = list(
        percentage_cells = 100,
        point_size = 3,
        point_opacity = 0.8,
        group_labels = TRUE,
        cell_borders = TRUE,
        background_images = FALSE,
        selection_mode = "box",
        clone_layout = "stack",
        keep_square = TRUE
      ),
      focus_space = "projection::umap",
      lenses = list(list(
        space = "projection::umap",
        viewport = list(cx = 0.5, cy = 0.5, span = 1),
        rotation = NULL
      )),
      spatial_backgrounds = list(),
      trekker = list(
        dissolve_percentage = 0,
        evidence = FALSE,
        niche_radius = 250
      )
    )
  )

  plan <- list(version = 1L, fields = "reported_aa", chains = "TRB")
  scoped <- helpers$cv_config_prepare(
    config,
    cells = cells,
    receptor_plan = plan
  )
  expect_error(
    helpers$cv_config_decode(scoped$json, cells = cells),
    "receptor definition"
  )
  expect_silent(helpers$cv_config_decode(
    scoped$json,
    cells = cells,
    receptor_plan = plan
  ))
  indexed <- helpers$cv_config_prepare(
    config,
    cells = cells[1L],
    population = 2L,
    fingerprint = config$dataset$cell_fingerprint
  )
  expect_identical(
    helpers$cv_config_decode(indexed$json, cells)$selection$cells,
    cells[1L]
  )
  expect_error(
    helpers$cv_config_prepare(
      config,
      cells = cells[2L],
      population = 2L,
      fingerprint = config$dataset$cell_fingerprint
    ),
    "not in this data set"
  )
  expect_error(
    helpers$cv_config_prepare(
      config,
      cells = cells[1L],
      population = 3L,
      fingerprint = config$dataset$cell_fingerprint
    ),
    "different cell population"
  )
  prepared <- helpers$cv_config_prepare(config, cells = cells)
  restored <- helpers$cv_config_decode(prepared$json, cells = rev(cells))

  expect_true(restored$view$display$keep_square)
  expect_true(restored$view$display$cell_borders)
  expect_false(restored$view$display$background_images)
  config$view$display$background_images <- NULL
  legacy <- helpers$cv_config_decode(
    helpers$cv_config_prepare(config, cells = cells)$json,
    cells = cells
  )
  expect_true(legacy$view$display$background_images)
  config$view$display$background_images <- "off"
  expect_error(
    helpers$cv_config_prepare(config, cells = cells),
    "background_images"
  )
  expect_identical(restored$view$colour$genes, "CD3D")
  expect_identical(restored$view$focus_space, "projection::umap")
  expect_identical(restored$view$hidden_levels[[1]]$levels, "T cells")
  expect_match(prepared$json, '"genes": ["CD3D"]', fixed = TRUE)

  # Version 1 reaches the browser as version 1, which converts its background
  # alignments; version 2 is current; later versions are refused.
  expect_identical(restored$version, 1L)
  config$view$display$background_images <- TRUE
  config$version <- 2L
  expect_identical(
    helpers$cv_config_decode(
      helpers$cv_config_prepare(config, cells = cells)$json,
      cells = cells
    )$version,
    2L
  )
  config$version <- 3L
  expect_error(
    helpers$cv_config_prepare(config, cells = cells),
    "version is not supported"
  )
})

test_that("Linked views round-trip without a selection geometry", {
  root <- system.file("viewer", package = "CerebroNexus")
  helpers <- new.env(parent = globalenv())
  sys.source(file.path(root, "coordinated_views", "config.R"), envir = helpers)
  cells <- c("cell-1", "cell-2")
  config <- list(
    schema = "cerebronexus-linked-view",
    version = 1L,
    created_at = "2026-08-27T12:00:00Z",
    dataset = list(
      cell_count = 2L,
      cell_fingerprint = helpers$cv_config_cell_fingerprint(cells)
    ),
    selection = list(cells = "cell-1", source = "umap", geometry = NULL),
    view = list(
      colour = list(
        mode = "cell_type",
        genes = character(),
        gene = NULL,
        rgb_genes = character(),
        clip = 0.05
      ),
      projections = "umap",
      spatial_sections = character(),
      active_spatial = NULL,
      filters = structure(list(), names = character()),
      hidden_levels = list(),
      display = list(
        percentage_cells = 100,
        point_size = 3,
        point_opacity = 0.8,
        group_labels = TRUE,
        cell_borders = FALSE,
        selection_mode = "lasso",
        clone_layout = "stack",
        keep_square = FALSE
      ),
      focus_space = "projection::umap",
      lenses = list(list(
        space = "projection::umap",
        viewport = list(cx = 0.5, cy = 0.5, span = 1),
        rotation = NULL
      )),
      spatial_backgrounds = list(),
      trekker = list(
        dissolve_percentage = 0,
        evidence = FALSE,
        niche_radius = 250
      )
    )
  )

  prepared <- helpers$cv_config_prepare(config, cells = cells)
  restored <- helpers$cv_config_decode(prepared$json, cells = cells)

  expect_null(restored$selection$geometry)
})

test_that("view JSON uploads validate metadata and actual file size", {
  root <- system.file("viewer", package = "CerebroNexus")
  helpers <- new.env(parent = globalenv())
  sys.source(file.path(root, "coordinated_views", "config.R"), envir = helpers)
  text <- '{"schema":"test"}'
  upload <- list(
    name = "view.json",
    size = nchar(text, type = "bytes"),
    text = text
  )
  error_code <- function(expr) {
    tryCatch(
      {
        force(expr)
        NA_character_
      },
      cv_config_error = function(error) error$code
    )
  }

  expect_identical(helpers$cv_config_read_upload(upload), text)
  expect_identical(
    error_code(helpers$cv_config_read_upload(upload["name"])),
    "invalid_file"
  )
  expect_identical(
    error_code(helpers$cv_config_read_upload(modifyList(
      upload,
      list(name = "view.txt")
    ))),
    "invalid_file"
  )
  expect_identical(
    error_code(helpers$cv_config_read_upload(
      modifyList(upload, list(size = 1)),
      max_bytes = nchar(text) - 1L
    )),
    "too_large"
  )
  expect_identical(
    error_code(helpers$cv_config_read_upload(
      modifyList(upload, list(size = nchar(text) + 1L)),
      max_bytes = nchar(text)
    )),
    "too_large"
  )
  expect_identical(
    helpers$cv_config_read_upload(upload, max_bytes = nchar(text)),
    text
  )
  expect_identical(
    error_code(helpers$cv_config_read_upload(modifyList(
      upload,
      list(size = -1)
    ))),
    "too_large"
  )
  expect_identical(
    error_code(helpers$cv_config_read_upload(modifyList(
      upload,
      list(size = "17")
    ))),
    "invalid_file"
  )
})

test_that("cell identity validation is unique and order-independent", {
  root <- system.file("viewer", package = "CerebroNexus")
  helpers <- new.env(parent = globalenv())
  sys.source(file.path(root, "coordinated_views", "bundle.R"), envir = helpers)
  sys.source(file.path(root, "coordinated_views", "config.R"), envir = helpers)

  expect_error(helpers$cv_cell_ids(c("cell-1", "cell-1")), "duplicate")
  expect_error(helpers$cv_cell_ids(c("cell-1", "")), "missing")
  expect_identical(
    helpers$cv_config_cell_fingerprint(c("cell-2", "cell-1")),
    helpers$cv_config_cell_fingerprint(c("cell-1", "cell-2"))
  )
})

test_that("stored cell fingerprints bypass runtime hashing", {
  root <- system.file("viewer", package = "CerebroNexus")
  helpers <- new.env(parent = globalenv())
  sys.source(file.path(root, "coordinated_views", "config.R"), envir = helpers)
  stored <- paste0("md5-cell-set-v1:", paste(rep("a", 32L), collapse = ""))

  expect_identical(
    helpers$cv_config_dataset_fingerprint(c("cell-1", "cell-2"), stored),
    stored
  )
  expect_identical(
    helpers$cv_config_dataset_fingerprint(c("cell-2", "cell-1"), NULL),
    helpers$cv_config_cell_fingerprint(c("cell-1", "cell-2"))
  )
})

test_that("specialist configuration is validated and round-trips", {
  root <- system.file("viewer", package = "CerebroNexus")
  helpers <- new.env(parent = globalenv())
  sys.source(file.path(root, "coordinated_views", "config.R"), envir = helpers)

  config <- list(
    schema = "cerebronexus-specialist-view",
    version = 1L,
    page = list(
      id = "overview_projection",
      label = "Projection",
      tab = "overview",
      engine = "canvas"
    ),
    selection = list(
      cells = c("cell-1"),
      geometry = list(
        mode = "lasso",
        panel = 0L,
        polygon = list(c(0.1, 0.2), c(0.4, 0.2), c(0.3, 0.5))
      )
    ),
    view = list(
      viewport = NULL,
      rotation = list(x = 0, y = 0),
      mode = "lasso",
      zoomed = FALSE,
      hidden_groups = character()
    ),
    controls = list(list(
      id = "overview_projection_select_projection",
      value_type = "string",
      multiple = FALSE,
      values = "umap"
    ))
  )

  prepared <- helpers$cv_config_prepare(
    config,
    cells = c("cell-1", "cell-2"),
    now = as.POSIXct("2026-08-27 12:00:00", tz = "UTC")
  )
  restored <- helpers$cv_config_decode(
    prepared$json,
    cells = c("cell-2", "cell-1")
  )

  expect_identical(restored$schema, "cerebronexus-specialist-view")
  expect_identical(restored$selection$cells, "cell-1")
  expect_identical(restored$page$id, "overview_projection")

  unzoomed <- config
  unzoomed$view["viewport"] <- list(NULL)
  expect_null(
    helpers$cv_config_prepare(
      unzoomed,
      cells = c("cell-1", "cell-2")
    )$config$view$viewport
  )

  zoomed <- config
  zoomed$view$viewport <- list(cx = 0.5, cy = 0.4, span = 0.75)
  zoomed$view$zoomed <- TRUE
  expect_identical(
    helpers$cv_config_prepare(
      zoomed,
      cells = c("cell-1", "cell-2")
    )$config$view$viewport,
    list(cx = 0.5, cy = 0.4, span = 0.75)
  )

  corner_form <- zoomed
  corner_form$view$viewport <- list(x0 = 0, x1 = 1, y0 = 0, y1 = 1)
  expect_error(
    helpers$cv_config_prepare(corner_form, cells = c("cell-1", "cell-2")),
    class = "cv_config_error"
  )

  hla <- config
  hla$page <- list(
    id = "hla_motif_network",
    label = "HLA & TCR Motifs",
    tab = "hla_tcr_motifs",
    engine = "canvas"
  )
  hla$controls[[1]]$id <- "hla_motifs_chain"
  prepared_hla <- helpers$cv_config_prepare(
    hla,
    cells = c("cell-1", "cell-2")
  )$config
  expect_identical(prepared_hla$page$engine, "canvas")
  expect_null(prepared_hla$view$viewport)

  legacy_hla <- hla
  legacy_hla$page$engine <- "network"
  expect_error(
    helpers$cv_config_prepare(
      legacy_hla,
      cells = c("cell-1", "cell-2")
    ),
    "page identity is invalid"
  )

  spatial <- config
  spatial$page <- list(
    id = "spatial_projection",
    label = "Spatial",
    tab = "spatial",
    engine = "canvas"
  )
  spatial$controls[[1]]$id <- "spatial_projection_select_projection"
  expect_identical(
    helpers$cv_config_prepare(
      spatial,
      cells = c("cell-1", "cell-2")
    )$config$page$engine,
    "canvas"
  )
  expect_error(
    helpers$cv_config_prepare(
      within(config, controls[[1]]$id <- "hla_motifs_chain"),
      cells = c("cell-1", "cell-2")
    ),
    "not allowed"
  )
})
