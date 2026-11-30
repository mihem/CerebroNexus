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
  expect_true(any(markers$on_cell_surface))
  expect_false(all(markers$on_cell_surface))
})

test_that("the shipped cell-surface lists hold common surface markers only", {
  human <- CerebroNexus:::cell_surface_genes$hg
  mouse <- CerebroNexus:::cell_surface_genes$mm
  ## Surface markers that the Gene Ontology list used until 8.5.10 missed
  ## (CD79A, CD19, CD3E, CD8A, FCGR3A), mouse genes that come only from the
  ## human orthologs (Fasl, Fcer2a) and genes that exist only in mouse (H2-Aa,
  ## Ly6a).
  expect_true(all(
    c("CD79A", "CD19", "CD3E", "CD8A", "FCGR3A", "MS4A1", "PTPRC", "CD34") %in%
      human
  ))
  expect_true(all(
    c("Cd79a", "Cd19", "Cd3e", "Cd3d", "Fasl", "Fcer2a", "H2-Aa", "Ly6a") %in%
      mouse
  ))
  ## Intracellular and secreted markers are not, nor secreted paralogs that
  ## share an ortholog group with a surface gene of the other species.
  expect_false(any(
    c(
      "ACTB",
      "GAPDH",
      "MKI67",
      "FOXP3",
      "GFAP",
      "LYZ",
      "GZMB",
      "C1QA",
      "LILRA3",
      "LAIR2",
      "PSG1",
      "FOLR3"
    ) %in%
      human
  ))
  expect_false(any(
    c(
      "Actb",
      "Gapdh",
      "Mki67",
      "Foxp3",
      "Gfap",
      "Lyz2",
      "Gzmb",
      "C1qa",
      "Psg22",
      "Ceacam10"
    ) %in%
      mouse
  ))
  expect_named(
    CerebroNexus:::cell_surface_genes$source,
    c("definition", "uniprot_release", "mgi_orthologs", "retrieved")
  )
})
