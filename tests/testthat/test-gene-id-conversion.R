gene_id_env <- function() {
  env <- new.env(parent = asNamespace("shiny"))
  viewer_server_load(
    viewer_server_statements("gene_id_conversion", "server.R"),
    env,
    names = c(
      "gene_id_unversioned",
      "gene_id_parse_query",
      "gene_id_match",
      "gene_id_dataset_name",
      "gene_id_symbol_html"
    )
  )
  env
}

gene_id_reference <- function() {
  data.frame(
    gencode = c("ENSG00000167286.10", "ENSG00000105374.9", "ENSG00000090382.6"),
    ensembl = c("ENSG00000167286", "ENSG00000105374", "ENSG00000090382"),
    havana = c("OTTHUMG00000166342.2", "", "OTTHUMG00000169861.1"),
    symbol = c("CD3D", "NKG7", "LYZ"),
    type = "protein_coding",
    stringsAsFactors = FALSE
  )
}

test_that("a pasted list splits on lines, commas and spaces, each term once", {
  env <- gene_id_env()
  expect_identical(env$gene_id_parse_query(NULL), character())
  expect_identical(env$gene_id_parse_query("  \n "), character())
  expect_identical(
    env$gene_id_parse_query("CD3D\nnkg7, \"LYZ\";\tcd3d  'NKG7'\r\n"),
    c("CD3D", "nkg7", "LYZ")
  )
})

test_that("terms match by symbol, Ensembl, Gencode or Havana ID", {
  env <- gene_id_env()
  table <- gene_id_reference()
  terms <- c(
    "cd3d", # symbol, any case
    "ENSG00000105374", # Ensembl
    "ENSG00000090382.6", # Gencode with version
    "ENSG00000090382.99", # another version of the same gene
    "OTTHUMG00000166342.2", # Havana
    "OTTHUMG00000169861", # Havana without version
    "NOTAGENE"
  )
  expect_identical(
    env$gene_id_match(table, terms),
    c(1L, 2L, 3L, 3L, 1L, 3L, NA)
  )
  ## A symbol wins over an ID that happens to look the same.
  expect_identical(env$gene_id_match(table, "LYZ"), 3L)
})

test_that("rows are tied to the name the data set uses", {
  env <- gene_id_env()
  table <- gene_id_reference()
  ## by symbol (other case), by Ensembl ID, by versioned Gencode ID; LYZ absent
  expect_identical(
    env$gene_id_dataset_name(table, c("Cd3d", "ENSG00000105374.3")),
    c("Cd3d", "ENSG00000105374.3", NA)
  )
  expect_identical(
    env$gene_id_dataset_name(table, character()),
    rep(NA_character_, 3L)
  )
})

test_that("a symbol links to Gene expression only when the data set has it", {
  env <- gene_id_env()
  html <- env$gene_id_symbol_html(
    c("CD3D", "<b>x</b>", "LYZ"),
    c("Cd3d", "a\"b", NA)
  )
  expect_match(html[[1]], 'class="cn-gid-gene" data-gene="Cd3d"', fixed = TRUE)
  expect_match(html[[1]], ">CD3D</a>", fixed = TRUE)
  ## Symbol and data set name are both escaped.
  expect_match(html[[2]], 'data-gene="a&quot;b"', fixed = TRUE)
  expect_match(html[[2]], "&lt;b&gt;x&lt;/b&gt;", fixed = TRUE)
  expect_identical(html[[3]], "LYZ")
})
