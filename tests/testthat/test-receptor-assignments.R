test_that("source IDs, junctions and CDR3 remain distinct", {
  x <- data.frame(
    id = 1:3,
    locus = "TRB",
    junction_aa = c("CAF", "CAF", "C_F"),
    cdr3_aa = c("A", "A", "A"),
    junction = c("TGTGCTTTT", "TGCGCTTTT", "TGTGCTTTT"),
    v_call = c("V1", "V2", "V1"),
    j_call = "J1",
    CTgene = c("a_b", "a_b", "c")
  )
  run <- function(f, ch = "TRB") {
    resolveReceptorGroups(x, x, "id", ch, f, character())
  }
  expect_identical(run("CTgene", NULL)$records, x)
  expect_identical(run("CTgene", NULL)$assignments$group, x$CTgene)
  expect_equal(run("junction_aa")$denominator, 2)
  expect_equal(run("cdr3_aa")$denominator, 3)
  expect_length(unique(run("junction")$assignments$group), 2)
  expect_length(
    unique(run(c("v_call", "j_call", "cdr3_aa"))$assignments$group),
    2
  )
  expect_error(run("absent"), "Missing")
})
test_that("joins reject ambiguity and preserve donor boundaries", {
  cells <- data.frame(
    barcode = c("a", "a", "b", "c"),
    sample = c(1, 2, 2, 2),
    donor = c("d1", "d2", "d2", "d2")
  )
  x <- data.frame(
    cells,
    locus = "TRB",
    junction_aa = "CAF",
    productive = c("T", "T", "F", NA)
  )
  run <- function(a = x, keys = c("sample", "barcode"), ch = "TRB", p = TRUE) {
    resolveReceptorGroups(a, cells, keys, ch, "junction_aa", "donor", p)
  }
  expect_error(run(keys = "barcode"), "Ambiguous")
  expect_error(run(ch = c("TRB", "IGH")), "Incompatible")
  expect_error(run(x[0, ]), "No matched")
  expect_error(run(transform(x, sample = 4)), "No matched")
  expect_equal(run()$denominator, 2)
  expect_equal(run(p = FALSE)$denominator, 4)
  expect_equal(
    run()$record_status[3:4],
    c("nonproductive", "unknown productivity")
  )
  expect_false(run()$assignments$group[1] == run()$assignments$group[2])
  expect_identical(run(rbind(x[4:1, ], x))$assignments, run()$assignments)
  y <- rbind(x, transform(x[1, ], junction_aa = "CEF"))
  expect_equal(run(y)$assignments$status[1], "ambiguous")
  expect_identical(run(y)$assignments, run(y[5:1, ])$assignments)
  expect_equal(run(ch = c("TRA", "TRB"))$denominator, 0)
  expect_equal(
    run(
      rbind(x, transform(x, locus = "TRA")),
      ch = c("TRA", "TRB")
    )$denominator,
    2
  )
})

test_that("equivalent wide, AIRR and 10x fields preserve members", {
  x <- data.frame(
    cell_id = c("a", "b", "c", "d"),
    beta = c("CASS", "CASS", "CASF", NA)
  )
  wide <- receptorRecords(x, mapping = c(TRB = "beta"), field = "junction_aa")
  airr <- receptorRecords(wide[c("cell_id", "locus", "junction_aa")], "airr")
  ten <- data.frame(
    barcode = x$cell_id,
    chain = "TRB",
    cdr3 = x$beta,
    cdr3_nt = NA
  )
  expect_error(
    resolveReceptorGroups(
      ten,
      ten,
      "barcode",
      "TRB",
      "cdr3",
      character(),
      locus = "chain"
    ),
    "Map 10x"
  )
  contigs <- receptorRecords(ten, "tenx")
  contigs$cell_id <- contigs$barcode
  run <- function(z, field = "junction_aa") {
    resolveReceptorGroups(
      z,
      x,
      "cell_id",
      "TRB",
      field,
      character()
    )$assignments
  }
  expect_identical(run(wide), run(airr))
  expect_identical(run(wide), run(contigs, "tenx_aa"))
  expect_identical(run(airr), run(rbind(airr, transform(airr, locus = "IGH"))))
  expect_equal(
    run(transform(airr, junction_aa = "-"))$status,
    rep("incomplete", 4)
  )
  expect_equal(
    run(transform(airr, junction_aa = c("AAA", "CCC", "GGG", "TTT")))$group,
    c("AAA", "CCC", "GGG", "TTT")
  )
  expect_error(
    receptorRecords(x, mapping = c(TRA = "beta", TRB = "beta")),
    "Invalid chain"
  )
})

test_that("automatic grouping is conservative across receptor families and scopes", {
  x <- data.frame(
    TRA = c("CAV_AA", NA),
    TRB = c(NA, "CASRASNEQFF"),
    patient_id = 1:2
  )
  expect_identical(.detectReceptorMapping(x)$modes, c("second", "first"))
  expect_identical(.detectReceptorMapping(x)$scope, "patient_id")
  expect_null(.detectReceptorMapping(transform(x, IGH = TRA)))
  expect_null(.detectReceptorMapping(transform(x, donor = 1)))
  expect_null(.detectReceptorMapping(transform(x, TRB = 1)))
  expect_null(.detectReceptorMapping(transform(x, TRB = "ACGTACGT")))
  expect_null(.detectReceptorMapping(transform(x, CTaa = TRB)))
  expect_identical(
    .detectReceptorMapping(data.frame(IGH = "CARDYY", IGL = "CYGSAA"))$pair,
    "hl"
  )
  expect_identical(
    .detectReceptorMapping(data.frame(TRD = "CATDYY"))$pair,
    "gd"
  )
})

test_that("wide BCR exports respect donor scope, missing calls and explicit opt-out", {
  x <- new.env(parent = emptyenv())
  x$meta_data <- data.frame(
    cell_barcode = letters[1:4],
    donor = c("A", "B", "A", "B"),
    IGH = c("CARDYY", "CARDYY", "CARDYY", NA),
    IGK = c("CLGYY", NA, "CLGYY", NA)
  )
  x$getParameters <- function() x$params
  x$addParameters <- function(k, v) x$params[[k]] <- v
  x$getMetaData <- function() x$meta_data
  .exportReceptorGroups(x, mapping = FALSE)
  expect_null(x$params)
  .exportReceptorGroups(x)
  plans <- x$params$receptor_group_options
  expect_identical(plans[[1]]$receptor, "BCR")
  expect_identical(plans[[1]]$groups, 2L)
  expect_equal(vapply(plans, function(p) p$denominator, integer(1)), c(3, 2, 2))
  expect_identical(
    x$meta_data$receptor_status_3,
    c("assigned", "incomplete", "assigned", "incomplete")
  )
  expect_identical(x$meta_data$receptor_group[1], x$meta_data$receptor_group[3])
  expect_false(identical(
    x$meta_data$receptor_group[1],
    x$meta_data$receptor_group[2]
  ))
})
