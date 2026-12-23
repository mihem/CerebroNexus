## Client for the Enrichr web service, written from its API documentation
## (https://maayanlab.cloud/Enrichr/help#api): `addList` stores a gene list and
## returns its ID, `export` returns the results of that list for one library as
## a tab-separated table.

## Query Enrichr with a character vector of gene names. Returns one data frame
## per library, named by library. Any failed request is an error.
.queryEnrichr <- function(genes, databases, URL_API) {
  genes <- genes[!is.na(genes) & nzchar(genes)]
  if (length(genes) == 0) {
    stop("Enrichr needs at least one gene name.", call. = FALSE)
  }

  submitted <- .enrichrText(
    httr::POST(
      paste0(URL_API, "/addList"),
      body = list(list = paste(genes, collapse = "\n")),
      encode = "multipart",
      httr::timeout(60)
    ),
    "submit the genes to Enrichr"
  )
  list_id <- jsonlite::fromJSON(submitted)$userListId
  if (is.null(list_id)) {
    stop("Enrichr did not return an ID for the gene list.", call. = FALSE)
  }
  ## IDs are large numbers: keep them out of scientific notation in the URL
  list_id <- format(list_id, scientific = FALSE)

  results <- lapply(databases, function(database) {
    tsv <- .enrichrText(
      httr::GET(
        paste0(URL_API, "/export"),
        query = list(
          userListId = list_id,
          filename = "enrichr",
          backgroundType = database
        ),
        httr::timeout(60)
      ),
      paste("download the Enrichr results for", database)
    )
    utils::read.delim(text = tsv, quote = "")
  })
  stats::setNames(results, databases)
}

## Body of an Enrichr response as UTF-8 text; HTTP errors stop with `task`.
.enrichrText <- function(response, task) {
  httr::stop_for_status(response, task)
  httr::content(response, as = "text", encoding = "UTF-8")
}
