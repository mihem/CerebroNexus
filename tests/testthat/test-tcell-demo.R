## The T-cell demo's TCR table becomes clone calls of the CRB's cells.

tcell_env <- function() {
  root <- testthat::test_path("..", "..", "data-raw", "external")
  script <- file.path(root, "datasets", "tcell_zheng.R")
  testthat::skip_if_not(file.exists(script), "repository-only demo scripts")
  env <- new.env(parent = globalenv())
  sys.source(file.path(root, "helpers.R"), envir = env)
  sys.source(script, envir = env)
  env
}

test_that("T-cell batches use the most detected row per symbol before filtering", {
  skip_if_not_installed("SingleCellExperiment")
  env <- tcell_env()
  x <- Matrix::Matrix(rbind(c(0, 3), c(2, 1), c(4, 5), c(1, 0)), sparse = TRUE)
  sce <- SingleCellExperiment::SingleCellExperiment(
    assays = list(norm_exprs = x),
    rowData = data.frame(display.name = c("B", "B", "ENSG12", "A")),
    colData = data.frame(cellID.uniq = c("a", "b"))
  )
  file <- withr::local_tempfile()
  saveRDS(sce, file)
  batch <- env$.tcell_extract_matrix(file)
  other <- Matrix::Matrix(
    c(6, 8),
    2,
    1,
    sparse = TRUE,
    dimnames = list(c("B", "A"), "c")
  )
  merged <- env$.tcell_combine(list(batch, other), c("c", "a", "b"), 2L)
  expect_identical(rownames(merged), c("A", "B"))
  expect_equal(unname(as.matrix(merged)), rbind(c(8, 1, 0), c(6, 2, 1)))
})

test_that("TCR rows name the atlas's unique cells and become clone calls", {
  env <- tcell_env()
  tcr <- data.frame(
    Cell_Name = c("a1", "b1", "b2", "b3"),
    dataset.old = "ds1",
    CDR3.A1 = c("CAAF", NA, NA, "CXXF"),
    CDR3.A2 = c(NA, "CDDF", NA, NA),
    CDR3.B1 = c("CBBF", "CEEF", NA, NA),
    CDR3.B2 = NA_character_,
    Identifier.A1 = c("TRAV1_AAA(T)CC_TRAJ2", NA, NA, "TRAV9_G_TRAJ1"),
    Identifier.A2 = c(NA, "TRAV3_TTT_TRAJ4", NA, NA),
    Identifier.B1 = c("TRBV5-1_GGG_TRBJ2-3", "TRBV6_CCC_TRBJ1-1", NA, NA),
    Identifier.B2 = NA_character_,
    stringsAsFactors = FALSE
  )
  cells <- env$.tcell_tcr_cells(tcr)
  expect_identical(cells, paste0("ds1.", c("a1", "b1", "b2", "b3")))

  repertoire <- env$.tcell_repertoire(tcr, cells)
  expect_named(repertoire, c("barcode", "CTgene", "CTnt", "CTaa", "CTstrict"))
  ## b2 carries no chain at all and is dropped.
  expect_identical(repertoire$barcode, cells[c(1, 2, 4)])
  expect_identical(
    repertoire$CTgene,
    c("TRAV1.TRAJ2_TRBV5-1.TRBJ2-3", "TRAV3.TRAJ4_TRBV6.TRBJ1-1", "TRAV9.TRAJ1")
  )
  expect_identical(repertoire$CTaa, c("CAAF_CBBF", "CDDF_CEEF", "CXXF"))
  ## "_" only separates the chains, also in the nucleotide-level call.
  expect_identical(
    repertoire$CTnt[[1]],
    "TRAV1:AAA(T)CC:TRAJ2_TRBV5-1:GGG:TRBJ2-3"
  )
  expect_identical(repertoire$CTstrict[[3]], "TRAV9.TRAJ1;TRAV9:G:TRAJ1")
  expect_false(any(grepl("NA", unlist(repertoire[-1]), fixed = TRUE)))

  meta <- data.frame(
    cell_barcode = paste0("ds1.", c("a1", "b1", "b2", "b3")),
    patient = c("P1", "P2", "P2", "P2"),
    tissue = c("T", "T", "T", "P")
  )
  samples <- env$.tcell_repertoire_by_sample(repertoire, meta)
  expect_identical(names(samples), c("P1 (T)", "P2 (P)", "P2 (T)"))
  expect_identical(samples[["P2 (T)"]]$barcode, "ds1.b1")
  expect_identical(samples[["P2 (P)"]]$barcode, "ds1.b3")
  expect_identical(rownames(samples[["P1 (T)"]]), "1")

  ## The CRB names cells the other way: no silent empty repertoire.
  meta$cell_barcode <- c("a1", "b1", "b2", "b3")
  expect_error(
    env$.tcell_repertoire_by_sample(repertoire, meta),
    "match a cell of the CRB"
  )
  meta$cell_barcode <- paste0("ds1.", c("a1", "b1", "b2", "b3"))
  expect_error(
    env$.tcell_repertoire_by_sample(repertoire[c(1, 1, 2, 3), ], meta),
    "names a cell twice"
  )
})

test_that("10x TCR identifiers give the same clone calls as Smart-seq2 ones", {
  env <- tcell_env()
  expect_identical(
    env$.tcell_gene_pair(c(
      "TRAV38-2DV8|None|TRAJ42|TRAC|TGTGCTTTC",
      "TRBV20-1|TRBD1|TRBJ2-3|TRBC2|TGCAGTGCT",
      "TRAV26-1_AGAGC(TT)CAGGA_TRAJ45",
      "TRAV29_DV5_AAGCGT_TRAJ36",
      NA
    )),
    c(
      "TRAV38-2DV8.TRAJ42",
      "TRBV20-1.TRBJ2-3",
      "TRAV26-1.TRAJ45",
      "TRAV29.TRAJ36",
      NA
    )
  )
  ## "-" marks an absent 10x chain and never stands in for one.
  tcr <- data.frame(
    Cell_Name = c("t1", "t2", "s1"),
    CDR3.A1 = c("CAVF", "-", "CAAF"),
    CDR3.A2 = c("-", "CDDF", NA),
    CDR3.B1 = c("CASF", "CEEF", "CBBF"),
    CDR3.B2 = c("-", "-", NA),
    Identifier.A1 = c(
      "TRAV38-2DV8|None|TRAJ42|TRAC|TGTGCTTTC",
      "-",
      "TRAV1_AAA(T)CC_TRAJ2"
    ),
    Identifier.A2 = c("-", "TRAV3|None|TRAJ4|TRAC|TGTGAC", NA),
    Identifier.B1 = c(
      "TRBV20-1|TRBD1|TRBJ2-3|TRBC2|TGCAGTGCT",
      "TRBV6|None|TRBJ1-1|None|TGCGCC",
      "TRBV5-1_GGG_TRBJ2-3"
    ),
    Identifier.B2 = c("-", "-", NA),
    stringsAsFactors = FALSE
  )
  repertoire <- env$.tcell_repertoire(tcr, tcr$Cell_Name)
  expect_identical(
    repertoire$CTgene,
    c(
      "TRAV38-2DV8.TRAJ42_TRBV20-1.TRBJ2-3",
      "TRAV3.TRAJ4_TRBV6.TRBJ1-1",
      "TRAV1.TRAJ2_TRBV5-1.TRBJ2-3"
    )
  )
  expect_identical(
    repertoire$CTnt,
    c(
      "TRAV38-2DV8:TGTGCTTTC:TRAJ42_TRBV20-1:TGCAGTGCT:TRBJ2-3",
      "TRAV3:TGTGAC:TRAJ4_TRBV6:TGCGCC:TRBJ1-1",
      "TRAV1:AAA(T)CC:TRAJ2_TRBV5-1:GGG:TRBJ2-3"
    )
  )
  expect_identical(repertoire$CTaa, c("CAVF_CASF", "CDDF_CEEF", "CAAF_CBBF"))

  ## An assembler message in place of a CDR3 is no sequence: A2 stands in, or
  ## without a complete A2 the alpha chain is left out of every column.
  failed <- tcr[c(3, 3), ]
  failed$Cell_Name <- c("s1", "s2")
  failed$CDR3.A1 <- "Couldn't find FGXG"
  failed$Identifier.A2 <- c("TRAV3_TTT_TRAJ4", "-")
  failed$CDR3.A2 <- c("CDDF", "-")
  failed_calls <- env$.tcell_repertoire(failed, failed$Cell_Name)
  expect_identical(
    failed_calls$CTgene,
    c("TRAV3.TRAJ4_TRBV5-1.TRBJ2-3", "TRBV5-1.TRBJ2-3")
  )
  expect_identical(failed_calls$CTaa, c("CDDF_CBBF", "CBBF"))

  ## Factor columns give the same calls as character ones, not their codes.
  as_factors <- tcr
  as_factors[] <- lapply(as_factors, factor)
  expect_identical(
    env$.tcell_repertoire(as_factors, tcr$Cell_Name),
    repertoire
  )

  ## Any other layout with "|" stops instead of reaching CTnt raw.
  odd <- tcr[1, ]
  odd$Identifier.A1 <- "TRAV1|None|TRAJ1|TRAC"
  expect_error(env$.tcell_repertoire(odd, odd$Cell_Name), "unknown layout")
})
