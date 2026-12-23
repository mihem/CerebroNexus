enrichr_url <- "https://example.invalid"
enrichr_table <- paste0(
  "Term\tOverlap\tP-value\tAdjusted P-value\tGenes\n",
  "Good\t1/2\t0.001\t0.01\tCD19\n",
  "Weak\t1/2\t0.5\t0.9\tCD19\n"
)

## Fakes the Enrichr service behind httr::RETRY() and records every request.
## `add_list` is the answer to `addList`, `export` a function that returns the
## answer for one library: text, or a number for an HTTP error.
local_enrichr_service <- function(
  export = function(database) enrichr_table,
  add_list = '{"shortId": "x", "userListId": 3000000000}',
  env = parent.frame()
) {
  service <- new.env()
  service$requests <- list()
  local_mocked_bindings(
    RETRY = function(verb, url, config, ..., body = NULL, query = NULL) {
      service$requests[[length(service$requests) + 1L]] <- list(
        verb = verb,
        url = url,
        body = body,
        query = query,
        timeout_ms = config$options$timeout_ms
      )
      answer <- if (endsWith(url, "/addList")) {
        add_list
      } else {
        export(query$backgroundType)
      }
      failed <- is.numeric(answer)
      structure(
        list(
          status_code = if (failed) as.integer(answer) else 200L,
          url = url,
          headers = list(`content-type` = "text/plain"),
          content = charToRaw(if (failed) "" else enc2utf8(answer))
        ),
        class = "response"
      )
    },
    .package = "httr",
    .env = env
  )
  service
}

markers <- function(group, levels = c("a", "b"), gene = "CD19") {
  stats::setNames(data.frame(levels, gene), c(group, "gene"))
}

## Runs getEnrichedPathways() on a tiny object and returns the stored results.
enriched <- function(marker_genes, databases = c("KEGG", "GO"), ...) {
  skip_if_not_installed("SeuratObject")
  skip_if_not_installed("future.apply")
  counts <- matrix(1:4, 2, dimnames = list(c("g1", "g2"), c("c1", "c2")))
  object <- SeuratObject::CreateSeuratObject(
    methods::as(counts * 1, "CsparseMatrix")
  )
  object@misc$marker_genes <- list(cerebro_seurat = marker_genes)
  ## a test helper loads the Viewer functions, one of which has the same name
  object <- suppressMessages(CerebroNexus::getEnrichedPathways(
    object,
    databases = databases,
    URL_API = enrichr_url,
    ...
  ))
  object@misc$enriched_pathways$cerebro_seurat_enrichr
}

test_that("Enrichr gets the gene list once and returns one table per library", {
  skip_if_not_installed("httr")
  service <- local_enrichr_service()
  result <- .queryEnrichr(c("CD19", "MS4A1"), c("KEGG", "GO"), enrichr_url)
  expect_named(result, c("KEGG", "GO"))
  expect_identical(result$KEGG$Adjusted.P.value, c(0.01, 0.9))

  requests <- service$requests
  expect_identical(vapply(requests, `[[`, "", "verb"), c("POST", "GET", "GET"))
  expect_identical(
    vapply(requests, `[[`, "", "url"),
    paste0(enrichr_url, c("/addList", "/export", "/export"))
  )
  expect_identical(requests[[1]]$body$list, "CD19\nMS4A1")
  expect_identical(requests[[2]]$query$userListId, "3000000000")
  expect_identical(requests[[2]]$query$backgroundType, "KEGG")
  expect_identical(requests[[3]]$query$backgroundType, "GO")
  expect_true(all(vapply(requests, `[[`, 0, "timeout_ms") == 60000))
})

test_that("Enrichr terms keep quotes, comment signs and Greek letters", {
  skip_if_not_installed("httr")
  terms <- c("5' end \"x\"", "MHC #2", "IKKε (IKBKE)")
  local_enrichr_service(function(database) {
    paste0(
      "Term\tAdjusted P-value\tGenes\n",
      paste0(terms, "\t0.1\tCD19\n", collapse = "")
    )
  })
  result <- .queryEnrichr("CD19", "KEGG", enrichr_url)
  expect_identical(result$KEGG$Term, terms)
})

test_that("a library without hits is an empty table, not a failure", {
  skip_if_not_installed("httr")
  local_enrichr_service(function(database) {
    "Term\tOverlap\tP-value\tAdjusted P-value\tGenes\n"
  })
  expect_identical(
    enriched(list(sample = markers("sample"))),
    list(sample = "no_pathways_found")
  )
})

test_that("answers that are not results are errors", {
  skip_if_not_installed("httr")
  page <- "<!DOCTYPE html>\n<html>\n<head>\n"
  for (answer in list(page, "{\n\"expired\": true\n}\n", "", 503)) {
    local_enrichr_service(function(database) {
      if (database == "GO") answer else enrichr_table
    })
    expect_error(
      .queryEnrichr("CD19", c("KEGG", "GO"), enrichr_url),
      "result table for GO|503.*results for GO"
    )
  }
  for (answer in list(page, '{"error": "busy"}', '"busy"')) {
    service <- local_enrichr_service(add_list = answer)
    expect_error(
      .queryEnrichr("CD19", "KEGG", enrichr_url),
      "did not return an ID"
    )
    expect_length(service$requests, 1)
  }
})

test_that("pathways are stored per group, group level and library", {
  skip_if_not_installed("httr")
  local_enrichr_service()
  result <- enriched(list(
    sample = markers("sample"),
    cluster = markers("cluster", c(10, 2), factor("CD19"))
  ))
  expect_named(result, c("sample", "cluster"))
  expect_identical(levels(result$sample$sample), c("a", "b"))
  expect_identical(levels(result$cluster$cluster), c("10", "2"))
  for (table in result) {
    expect_identical(levels(table$db), c("KEGG", "GO"))
    expect_identical(table$Term, rep("Good", 4))
  }
})

test_that("a skipped group does not get the pathways of the group before", {
  skip_if_not_installed("httr")
  local_enrichr_service()
  good <- markers("sample")
  for (bad in list("text", data.frame(cluster = "1"), good)) {
    expect_named(enriched(list(sample = good, cluster = bad)), "sample")
    expect_named(enriched(list(cluster = bad, sample = good)), "sample")
  }
})

test_that("a group level without gene names is left out", {
  skip_if_not_installed("httr")
  service <- local_enrichr_service()
  result <- enriched(list(
    sample = markers("sample", c("a", "b", "c", NA), c("CD19", NA, "", "CD19"))
  ))
  expect_identical(levels(result$sample$sample), "a")
  expect_length(service$requests, 3)
})

test_that("an Enrichr failure is not reported as 'no pathways found'", {
  skip_if_not_installed("httr")
  local_enrichr_service(function(database) 429)
  expect_error(
    enriched(list(sample = markers("sample"))),
    "Enrichr failed for subgroup `a` of group `sample`.*429"
  )
})
