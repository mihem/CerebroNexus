## Client for the Enrichr web service, written from its API documentation
## (https://maayanlab.cloud/Enrichr/help#api): `addList` stores a gene list and
## returns its ID, `export` returns the results of that list for one library as
## a tab-separated table.

## Query Enrichr with at least one gene name. Returns one data frame per
## library, named by library. Any request that fails for good is an error, so a
## result never stands for "Enrichr did not answer".
.queryEnrichr <- function(genes, databases, URL_API) {
  submitted <- .enrichrRequest(
    "POST",
    paste0(URL_API, "/addList"),
    "submit the genes to Enrichr",
    body = list(list = paste(genes, collapse = "\n")),
    encode = "multipart"
  )
  ## Enrichr can answer 200 with a web page instead of JSON
  list_id <- tryCatch(
    jsonlite::parse_json(submitted)$userListId,
    error = function(e) NULL
  )
  if (is.null(list_id)) {
    stop("Enrichr did not return an ID for the gene list.", call. = FALSE)
  }
  ## IDs are large numbers: keep them out of scientific notation in the URL
  list_id <- format(list_id, scientific = FALSE)

  results <- lapply(databases, function(database) {
    tsv <- .enrichrRequest(
      "GET",
      paste0(URL_API, "/export"),
      paste("download the Enrichr results for", database),
      query = list(
        userListId = list_id,
        filename = "enrichr",
        backgroundType = database
      )
    )
    if (!grepl("^Term\t([^\n]*\t)?Adjusted P-value\t", tsv)) {
      stop(
        "Enrichr did not return a result table for ",
        database,
        ".",
        call. = FALSE
      )
    }
    utils::read.delim(text = tsv, quote = "")
  })
  stats::setNames(results, databases)
}

## Body of an Enrichr response as UTF-8 text. Connection problems, server errors
## and "too many requests" are tried again after growing pauses (about half a
## minute in total); then the error is raised, with `task` for HTTP errors.
.enrichrRequest <- function(verb, url, task, ...) {
  response <- httr::RETRY(
    verb,
    url,
    ...,
    httr::timeout(60),
    times = 5,
    pause_base = 2,
    terminate_on = c(400, 403, 404)
  )
  httr::stop_for_status(response, task)
  httr::content(response, as = "text", encoding = "UTF-8")
}
