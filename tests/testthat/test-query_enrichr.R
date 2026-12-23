## Fakes the Enrichr service: records every request, answers `addList` with an
## ID above 2^31 and `export` with `tsv`; request number `fail_at` gets a 503.
local_enrichr_service <- function(
  tsv = "Term\tAdjusted P-value\tGenes\nA\t0.1\tCD19\n",
  id = '{"shortId": "x", "userListId": 3000000000}',
  fail_at = Inf,
  env = parent.frame()
) {
  service <- new.env()
  service$requests <- list()
  answer <- function(url, ..., body = NULL, query = NULL) {
    configs <- Filter(function(x) inherits(x, "request"), list(...))
    service$requests[[length(service$requests) + 1L]] <- list(
      url = url,
      body = body,
      query = query,
      timeout_ms = unlist(lapply(configs, function(x) x$options$timeout_ms))
    )
    text <- if (endsWith(url, "/addList")) id else tsv
    structure(
      list(
        status_code = if (length(service$requests) == fail_at) 503L else 200L,
        url = url,
        headers = list(`content-type` = "text/plain"),
        content = charToRaw(enc2utf8(text))
      ),
      class = "response"
    )
  }
  local_mocked_bindings(
    POST = answer,
    GET = answer,
    .package = "httr",
    .env = env
  )
  service
}

test_that("Enrichr gets the gene list once and returns one table per library", {
  skip_if_not_installed("httr")
  service <- local_enrichr_service()
  result <- .queryEnrichr(
    c("CD19", NA, "", "MS4A1"),
    c("KEGG_2026", "GO_2026"),
    "https://example.invalid"
  )
  expect_named(result, c("KEGG_2026", "GO_2026"))
  expect_named(result$KEGG_2026, c("Term", "Adjusted.P.value", "Genes"))
  expect_identical(result$KEGG_2026$Adjusted.P.value, 0.1)

  requests <- service$requests
  expect_identical(
    vapply(requests, `[[`, "", "url"),
    paste0("https://example.invalid/", c("addList", "export", "export"))
  )
  expect_identical(requests[[1]]$body$list, "CD19\nMS4A1")
  expect_identical(requests[[2]]$query$userListId, "3000000000")
  expect_identical(requests[[2]]$query$backgroundType, "KEGG_2026")
  expect_identical(requests[[3]]$query$backgroundType, "GO_2026")
  expect_true(all(vapply(requests, `[[`, 0, "timeout_ms") == 60000))
})

test_that("Enrichr terms keep quotes, comment signs and Greek letters", {
  skip_if_not_installed("httr")
  terms <- c("5' end \"x\"", "MHC #2", "IKKε (IKBKE)")
  local_enrichr_service(
    tsv = paste0("Term\tGenes\n", paste0(terms, "\tCD19\n", collapse = ""))
  )
  result <- .queryEnrichr("CD19", "DB", "https://example.invalid")
  expect_identical(result$DB$Term, terms)
})

test_that("Enrichr failures stop before a result is read", {
  skip_if_not_installed("httr")
  for (index in 1:3) {
    service <- local_enrichr_service(fail_at = index)
    expect_error(
      .queryEnrichr("CD19", c("A", "B"), "https://example.invalid"),
      "503"
    )
    expect_length(service$requests, index)
  }
  service <- local_enrichr_service(id = '{"error": "busy"}')
  expect_error(
    .queryEnrichr("CD19", "A", "https://example.invalid"),
    "did not return an ID"
  )
  service <- local_enrichr_service()
  expect_error(
    .queryEnrichr(c("", NA), "A", "https://example.invalid"),
    "at least one gene"
  )
  expect_length(service$requests, 0)
})
