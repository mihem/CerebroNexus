test_that("a data set's Group colours are checked by one rule", {
  valid <- CerebroNexus:::.cerebroValidGroupColors
  expect_identical(
    valid(c(A = "#111111", B = "#abcdef")),
    c(A = "#111111", B = "#abcdef")
  )
  ## unusable as a whole
  expect_null(valid(c("#111111", "#222222")))
  expect_null(valid(c(A = "red", B = "#222222")))
  expect_null(valid(c(A = "#111111", B = NA)))
  expect_null(valid(character()))
  expect_null(valid(list(A = "#111111")))
  ## a repeated level keeps its first colour, a nameless entry is dropped
  expect_identical(
    valid(c(A = "#111111", B = "#222222", A = "#444444")),
    c(A = "#111111", B = "#222222")
  )
  expect_identical(
    valid(stats::setNames(c("#111111", "#222222"), c("A", ""))),
    c(A = "#111111")
  )
})

test_that("the exporter keeps the colours the Builder offers", {
  object <- SeuratObject::pbmc_small
  object@misc$group_colors <- list(
    letter.idents = c(A = "#111111", B = "#222222", A = "#444444")
  )
  path <- tempfile(fileext = ".crb")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(suppressWarnings(
    exportFromSeurat(
      object = object,
      assay = "RNA",
      slot = "counts",
      file = path,
      experiment_name = "colours",
      organism = "hg",
      groups = "letter.idents",
      nUMI = "nCount_RNA",
      nGene = "nFeature_RNA",
      verbose = FALSE
    )
  ))
  expect_identical(
    readCerebro(path)$getTechnicalInfo()$group_colors$letter.idents,
    c(A = "#111111", B = "#222222")
  )
})

test_that("a palette past a couple of thousand levels cycles", {
  base <- c("#111111", "#333333")
  extend <- CerebroNexus:::.cerebroExtendPalette
  max_distinct <- CerebroNexus:::.runtimeShared()$.cerebro_palette_max_distinct
  colors <- extend(base, max_distinct + 5L)
  expect_length(colors, max_distinct + 5L)
  expect_false(anyDuplicated(colors[seq_len(max_distinct)]) > 0L)
  expect_identical(colors[max_distinct + 1:5], colors[1:5])
})

test_that("an App without CerebroNexus draws a Group past the 40 colours", {
  ## cerebro_group_colors() called the package's generator, so a Group with
  ## more than 40 levels stopped Spatial and every other page of an exported
  ## App with "there is no package called 'CerebroNexus'".
  skip_if_not_installed("callr")
  root <- withr::local_tempdir("standalone-colours-")
  viewer <- viewer_test_path()
  standalone <- callr::r(
    function(viewer) {
      scope <- new.env(parent = globalenv())
      ## as shiny_server.R loads them, without a session: color_setup.R's
      ## reactives are not needed for the palette
      sys.source(file.path(viewer, "core", "runtime_shared.R"), scope)
      sys.source(file.path(viewer, "core", "viewer_pack.R"), scope)
      for (expr in parse(file.path(viewer, "color_setup.R"))) {
        if (
          is.call(expr) &&
            identical(expr[[1L]], as.name("<-")) &&
            as.character(expr[[2L]]) %in%
              c(
                "colorset_dutch",
                "colorset_spanish",
                "default_colorset_base",
                "cerebro_group_colors"
              )
        ) {
          eval(expr, scope)
        }
      }
      cells <- as.matrix(expand.grid(x = 1:300, y = 1:300))
      list(
        package = "CerebroNexus" %in% loadedNamespaces(),
        installed = nzchar(system.file(package = "CerebroNexus")),
        base = scope$default_colorset_base,
        colors = scope$cerebro_group_colors(338L),
        point_size = scope$viewerPackSpatialPointSize(NULL, "a", cells),
        threads = scope$viewerRuntimeShared(".cerebroReadThreads")()
      )
    },
    args = list(viewer = normalizePath(viewer)),
    libpath = privacy_hermetic_library(root)
  )
  expect_false(standalone$package)
  expect_false(standalone$installed)
  ## the package's colours, all different
  expect_identical(
    standalone$colors,
    CerebroNexus:::.cerebroExtendPalette(standalone$base, 338L)
  )
  expect_false(anyDuplicated(standalone$colors) > 0L)
  ## and the package's point size and read threads, not the fallbacks
  cells <- as.matrix(expand.grid(x = 1:300, y = 1:300))
  expect_identical(
    standalone$point_size,
    CerebroNexus:::.viewerPackSpatialPointSize(cells)
  )
  expect_identical(standalone$threads, CerebroNexus:::.cerebroReadThreads())
})
