test_that("mapped receptor groups preserve canonical rows and exact identities", {
  scope <- ir_scope("ir_encode_mapped", "explicit_groups.R")
  md <- data.frame(receptor_group_2 = factor(c("b", NA, "a", "b")))
  for (family in c("TCR", "BCR")) {
    plan <- list(
      field = "receptor_group_2",
      receptor = family,
      total = 4L,
      denominator = 3L
    )
    enc <- scope$ir_encode_mapped(md, plan)
    expect_identical(enc$cell, c(1L, 3L, 4L))
    expect_identical(names(enc$clones), plan$field)
    expect_identical(enc$clones[[plan$field]]$both, c(1L, 2L, 1L))
    expect_identical(enc$names[[plan$field]]$both, c("b", "a"))
    expect_identical(unique(enc$receptor), if (family == "TCR") 1L else 2L)
    expect_length(enc$samples, 1L)
    plan$denominator <- 4L
    expect_error(scope$ir_encode_mapped(md, plan))
  }
})
