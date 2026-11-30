## getMarkerGenes() on the bundled PBMC example.

skip_if_not_installed("Seurat")

test_that("getMarkerGenes runs without an organism", {
  pbmc <- readRDS(system.file(
    "extdata/examples/pbmc_seurat.rds",
    package = "CerebroNexus"
  ))
  messages <- character()

  ## `organism` defaults to NULL, which used to fail in `if (logical(0))`.
  ## The Viewer helpers loaded for other tests define their own
  ## getMarkerGenes(), hence the namespace.
  withCallingHandlers(
    result <- suppressWarnings(CerebroNexus::getMarkerGenes(
      object = pbmc,
      groups = "seurat_clusters",
      min_pct = 0.1,
      thresh_p_val = 1,
      verbose = FALSE
    )),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_true(any(grepl(
    "No information about genes on cell surface",
    messages,
    fixed = TRUE
  )))
  markers <- result@misc$marker_genes$cerebro_seurat$seurat_clusters
  expect_s3_class(markers, "data.frame")
  expect_identical(colnames(markers)[1:2], c("seurat_clusters", "gene"))
  expect_false("on_cell_surface" %in% colnames(markers))
})

test_that("getMarkerGenes marks cell-surface genes without network access", {
  pbmc <- readRDS(system.file(
    "extdata/examples/pbmc_seurat.rds",
    package = "CerebroNexus"
  ))
  ## The list ships with the package, so the lookup works offline; a proxy
  ## that cannot connect makes any network request fail.
  withr::local_envvar(
    http_proxy = "http://127.0.0.1:9",
    https_proxy = "http://127.0.0.1:9"
  )
  result <- suppressWarnings(suppressMessages(CerebroNexus::getMarkerGenes(
    object = pbmc,
    organism = "hg",
    groups = "seurat_clusters",
    min_pct = 0.1,
    thresh_p_val = 1,
    verbose = FALSE
  )))
  markers <- result@misc$marker_genes$cerebro_seurat$seurat_clusters
  expect_type(markers$on_cell_surface, "logical")
  surface <- CerebroNexus:::cell_surface_genes$hg
  expect_identical(markers$on_cell_surface, markers$gene %in% surface)
  ## Well-known cell-surface genes are on the list, for both organisms (only
  ## genes annotated to GO:0009986 itself, not to its child terms).
  expect_true(all(c("CD14", "CD44", "PTPRC", "ITGAM", "CD40") %in% surface))
  expect_true(all(
    c("Cd14", "Cd44", "Ptprc", "Itgam", "Cd40") %in%
      CerebroNexus:::cell_surface_genes$mm
  ))
})
