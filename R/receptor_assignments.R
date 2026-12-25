# Exact keys are length-prefixed. Raw values (including punctuation in
# author identifiers) never serve as delimiters or missing-value sentinels.
.cnx_key <- function(...) {
  do.call(paste0, lapply(list(...), function(x) paste0(nchar(x), ":", x)))
}

.cnx_fields <- function(x, fields) {
  if (
    !is.data.frame(x) ||
      anyDuplicated(names(x)) ||
      !length(fields) ||
      !is.character(fields) ||
      anyNA(fields) ||
      !all(fields %in% names(x))
  ) {
    stop(
      "Missing or ambiguous receptor fields: ",
      paste(fields, collapse = ", ")
    )
  }
  lapply(fields, function(f) as.character(x[[f]]))
}

#' Exact receptor groups for an explicit set of chains and fields
#'
#' Returns original records, the definition, per-record eligibility and one
#' assignment per input cell. Multiple distinct eligible values at a required
#' locus leave the cell unassigned. Exact groups are not inferred lineages.
#' @param records Data frame with one row per receptor record.
#' @param cells Cell table with unique keys, in desired output order.
#' @param keys Matching columns in both tables, including sample when needed.
#' @param chains Required loci, or NULL for a precomputed identifier.
#' @param fields Explicit sequence or identifier columns, in order.
#' @param scope Cell columns restricting sharing, e.g. "donor". Pass
#'   character(0) explicitly for pooled groups.
#' @param productive_only Require an explicitly productive record.
#' @param locus Column giving the locus of each record.
#' @export
resolveReceptorGroups <- function(
  records,
  cells,
  keys,
  chains,
  fields,
  scope,
  productive_only = FALSE,
  locus = "locus"
) {
  stopifnot(
    is.character(scope),
    is.logical(productive_only),
    length(productive_only) == 1L,
    !is.na(productive_only),
    !anyDuplicated(fields),
    !anyDuplicated(keys)
  )
  if ("cdr3_nt" %in% names(records) && "cdr3" %in% fields) {
    stop("Map 10x cdr3 and cdr3_nt separately with receptorRecords()")
  }
  valid <- function(v) {
    !is.na(v) & nzchar(trimws(v)) & !trimws(v) %in% c("-", "NA", "<NA>")
  }
  key <- function(x) {
    z <- .cnx_fields(x, keys)
    if (!all(Reduce("&", lapply(z, valid)))) {
      stop("Missing cell key")
    }
    do.call(.cnx_key, z)
  }
  if (!nrow(cells)) {
    stop("Empty cell table")
  }
  target <- key(cells)
  if (anyDuplicated(target)) {
    stop("Ambiguous cell key, include sample")
  }
  index <- if (nrow(records)) match(key(records), target) else integer()
  if (!any(!is.na(index))) {
    stop("No matched receptor records")
  }
  groups <- if (length(scope)) .cnx_fields(cells, scope) else list()
  if (length(groups) && !all(Reduce("&", lapply(groups, valid)))) {
    stop("Missing group scope")
  }
  if (is.null(chains)) {
    if (length(fields) != 1L) {
      stop("Select one predefined identifier")
    }
    requested <- "ID"
    chain <- rep("ID", nrow(records))
  } else {
    allowed <- list(
      c("TRA", "TRB"),
      c("TRG", "TRD"),
      c("IGH", "IGK"),
      c("IGH", "IGL")
    )
    if (
      !length(chains) ||
        anyDuplicated(chains) ||
        !any(vapply(allowed, function(v) all(chains %in% v), logical(1)))
    ) {
      stop("Incompatible receptor chains")
    }
    requested <- chains
    chain <- .cnx_fields(records, locus)[[1]]
  }
  value <- .cnx_fields(records, fields)
  eligible <- Reduce("&", lapply(value, valid))
  for (i in seq_along(fields)) {
    if (fields[i] %in% c("junction_aa", "cdr3_aa", "tenx_aa")) {
      eligible <- eligible & grepl("^[ACDEFGHIKLMNPQRSTVWY]+$", value[[i]])
    }
    if (fields[i] %in% c("junction", "cdr3", "tenx_nt")) {
      eligible <- eligible & grepl("^[ACGT]+$", value[[i]])
    }
  }
  reason <- rep("eligible", nrow(records))
  if (productive_only) {
    prod <- toupper(.cnx_fields(records, "productive")[[1]])
    reason[!prod %in% c("TRUE", "T", "1")] <- "unknown productivity"
    reason[prod %in% c("FALSE", "F", "0")] <- "nonproductive"
  }
  reason[!eligible] <- "missing or invalid field"
  reason[!chain %in% requested] <- "other locus"
  reason[is.na(index)] <- "unmatched"
  code <- if (length(value) == 1L) value[[1]] else do.call(.cnx_key, value)
  n <- nrow(cells)
  ambiguous <- missing <- logical(n)
  parts <- list()
  for (ch in requested) {
    take <- which(reason == "eligible" & chain == ch)
    unique_rows <- unique(data.frame(row = index[take], code = code[take]))
    ambiguous[unique_rows$row[duplicated(unique_rows$row)]] <- TRUE
    part <- unique_rows$code[match(seq_len(n), unique_rows$row)]
    missing <- missing | is.na(part)
    parts[[ch]] <- part
  }
  parts <- c(groups, unname(parts))
  id <- if (length(parts) == 1L) parts[[1]] else do.call(.cnx_key, parts)
  id[missing | ambiguous] <- NA_character_
  status <- ifelse(
    ambiguous,
    "ambiguous",
    ifelse(missing, "incomplete", "assigned")
  )
  list(
    definition = list(
      keys = keys,
      chains = chains,
      fields = fields,
      scope = scope,
      productive_only = productive_only,
      locus = locus
    ),
    records = records,
    record_status = reason,
    cell_index = index,
    assignments = data.frame(group = id, status = status),
    denominator = sum(!is.na(id))
  )
}
