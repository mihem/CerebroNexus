# Compile a per-cell mapping once at export. Keep the active assignment and
# alternate assignments aligned to canonical rows in the same CRB.
.attachMappedReceptors <- function(object, spec) {
  md <- object$getMetaData()
  pairs <- list(
    ab = c("TRA", "TRB"),
    gd = c("TRG", "TRD"),
    hk = c("IGH", "IGK"),
    hl = c("IGH", "IGL")
  )
  loci <- pairs[[spec$pair]]
  stopifnot(
    length(loci) == 2L,
    spec$type %in% c("reported_aa", "cdr3_aa", "cdr3", "author_id"),
    length(spec$modes) > 0L,
    !anyDuplicated(spec$modes),
    all(spec$modes %in% c("first", "second", "paired"))
  )
  fam <- if (loci[1] == "IGH") "BCR" else "TCR"
  ids <- as.character(md$cell_barcode)
  if (
    length(ids) != nrow(md) ||
      anyNA(ids) ||
      anyDuplicated(ids) ||
      any(trimws(ids) %in% c("", "-", "NA", "<NA>"))
  ) {
    stop("Invalid cell identities")
  }
  scope <- spec$scope
  columns <- c(spec$first, spec$second)
  if (spec$type == "author_id" && !identical(spec$modes, "first")) {
    stop("Author ID requires one field")
  }
  used <- which(c(
    any(spec$modes %in% c("first", "paired")),
    any(spec$modes %in% c("second", "paired"))
  ))
  if (
    anyDuplicated(columns[used]) || !all(c(columns[used], scope) %in% names(md))
  ) {
    stop("Check retained receptor columns and scope")
  }
  if (!length(scope) && !identical(spec$scope, character())) {
    stop("Explicitly select the grouping scope")
  }
  cells <- md[, c("cell_barcode", scope), drop = FALSE]
  # Wide input already has one row per cell. Resolve only rows carrying
  # calls, then scatter assignments back into the original row order.
  for (field in scope) {
    v <- cells[[field]]
    if (
      anyNA(v) || any(trimws(as.character(v)) %in% c("", "-", "NA", "<NA>"))
    ) {
      stop("Missing group scope")
    }
  }
  names(columns) <- loci
  plans <- list()
  for (i in seq_along(spec$modes)) {
    mode <- spec$modes[i]
    ix <- switch(mode, first = 1L, second = 2L, paired = 1:2)
    map <- columns[ix]
    rows <- which(Reduce("|", lapply(unname(map), function(f) !is.na(md[[f]]))))
    if (!length(rows)) {
      stop("No eligible cells for this definition")
    }
    subset <- cells[rows, , drop = FALSE]
    if (spec$type == "author_id") {
      records <- md[rows, c("cell_barcode", unname(map)), drop = FALSE]
      r <- resolveReceptorGroups(
        records,
        subset,
        "cell_barcode",
        NULL,
        unname(map),
        scope
      )
      label <- paste(fam, "author ID", unname(map))
    } else {
      records <- receptorRecords(
        md[rows, c("cell_barcode", unname(map)), drop = FALSE],
        mapping = map,
        field = spec$type
      )
      r <- resolveReceptorGroups(
        records,
        subset,
        "cell_barcode",
        names(map),
        spec$type,
        scope
      )
      label <- paste(
        paste(names(map), collapse = "+"),
        switch(
          spec$type,
          reported_aa = "reported amino acid",
          cdr3_aa = "CDR3 AA",
          cdr3 = "CDR3 NT"
        )
      )
    }
    omitted <- nrow(md) - length(rows)
    if (omitted) {
      group <- rep(NA_character_, nrow(md))
      status <- rep("incomplete", nrow(md))
      group[rows] <- r$assignments$group
      status[rows] <- r$assignments$status
      r$assignments <- data.frame(group, status)
    }
    r$definition$mapping <- as.list(map)
    plan <- receptorGroupPlan(r, fam, label)
    if (omitted) {
      key <- "missing or invalid field"
      count <- plan$records[[key]]
      plan$records[[key]] <- (if (is.null(count)) 0L else count) +
        omitted * length(map)
    }
    suffix <- if (i == 1L) "" else paste0("_", i)
    plan$field <- paste0("receptor_group", suffix)
    plan$status_field <- paste0("receptor_status", suffix)
    if (any(c(plan$field, plan$status_field) %in% names(md))) {
      stop("Reserved receptor columns already present")
    }
    md[[plan$field]] <- r$assignments$group
    md[[plan$status_field]] <- r$assignments$status
    plans[[i]] <- plan
  }
  object$meta_data <- md
  object$addParameters("receptor_group_plan", plans[[1]])
  object$addParameters("receptor_group_options", plans)
  invisible(object)
}

# Only exact locus names and plausible per-cell amino-acid calls qualify.
# No expression matrix reads, contig inference or heuristic splitting.
.detectReceptorMapping <- function(md) {
  pairs <- list(
    ab = c("TRA", "TRB"),
    gd = c("TRG", "TRD"),
    hk = c("IGH", "IGK"),
    hl = c("IGH", "IGL")
  )
  fields <- names(md)
  loci <- intersect(fields, unique(unlist(pairs)))
  if (
    !length(loci) ||
      anyDuplicated(fields) ||
      any(c("CTaa", "CTgene", "CTstrict", "CTnt") %in% fields) ||
      any(grepl("^receptor_(group|status)($|_)", fields))
  ) {
    return(NULL)
  }
  matches <- names(Filter(function(x) all(loci %in% x), pairs))
  if (!length(matches)) {
    return(NULL)
  }
  pair <- matches[1L]
  scope <- fields[
    tolower(gsub("[._-]", "", fields)) %in%
      c(
        "donor",
        "donorid",
        "patient",
        "patientid",
        "subject",
        "subjectid",
        "individual",
        "individualid",
        "participant",
        "participantid"
      )
  ]
  if (!length(scope)) {
    scope <- fields[
      tolower(gsub("[._-]", "", fields)) %in%
        c("sample", "sampleid", "origident", "libraryid")
    ]
  }
  if (
    length(scope) == 1L &&
      identical(scope, "orig.ident") &&
      length(unique(md[[scope]])) == 1L
  ) {
    scope <- character()
  }
  if (length(scope) > 1L) {
    first <- as.character(md[[scope[1L]]])
    if (
      !all(vapply(
        scope[-1L],
        function(f) identical(as.character(md[[f]]), first),
        logical(1)
      ))
    ) {
      return(NULL)
    }
    scope <- scope[1L]
  }
  if (length(scope)) {
    v <- md[[scope]]
    if (
      !is.atomic(v) ||
        anyNA(v) ||
        any(trimws(as.character(v)) %in% c("", "-", "NA", "<NA>"))
    ) {
      return(NULL)
    }
  }
  present <- list()
  for (ch in loci) {
    v <- md[[ch]]
    if (!is.character(v) && !is.factor(v)) {
      return(NULL)
    }
    v <- as.character(v)
    ok <- !is.na(v) & !trimws(v) %in% c("", "-", "NA", "<NA>")
    calls <- unique(v[ok])
    if (!length(calls)) {
      next
    }
    if (
      !all(grepl("^[ACDEFGHIKLMNPQRSTVWYX_*]{5,150}$", calls)) ||
        any(grepl("^[ACGT_]+$", calls))
    ) {
      return(NULL)
    }
    present[[ch]] <- ok
  }
  if (!length(present)) {
    return(NULL)
  }
  x <- pairs[[pair]]
  has <- x %in% names(present)
  modes <- c("first", "second")[has]
  if (all(has) && any(present[[1L]] & present[[2L]])) {
    modes <- c(modes, "paired")
  }
  if (pair == "ab") {
    modes <- intersect(c("second", "paired", "first"), modes)
  }
  list(
    pair = pair,
    type = "reported_aa",
    first = if (has[1]) x[1] else "",
    second = if (has[2]) x[2] else "",
    scope = scope,
    modes = modes
  )
}

.exportReceptorGroups <- function(export, plan = NULL, mapping = NULL) {
  if (!is.null(export$getParameters()[["receptor_group_plan"]])) {
    return(invisible(NULL))
  }
  if (!is.null(plan)) {
    md <- export$getMetaData()
    if (
      !identical(plan$version, 1L) ||
        !identical(plan$field, "receptor_group") ||
        !all(c(plan$field, "receptor_status") %in% names(md)) ||
        !identical(nrow(md), plan$total) ||
        !identical(sum(!is.na(md[[plan$field]])), plan$denominator) ||
        length(unique(md[[plan$field]][!is.na(md[[plan$field]])])) !=
          plan$groups
    ) {
      stop("Stale receptor grouping. Recompute before exporting.")
    }
    export$addParameters("receptor_group_plan", plan)
  } else if (
    is.list(mapping) &&
      (length(export$immune_repertoire) ||
        length(export$immune_repertoire_backend))
  ) {
    stop("Choose one receptor source before export.")
  } else if (
    !identical(mapping, FALSE) &&
      !length(export$immune_repertoire) &&
      !length(export$immune_repertoire_backend)
  ) {
    if (is.null(mapping)) {
      mapping <- .detectReceptorMapping(export$getMetaData())
    }
    if (!is.null(mapping)) .attachMappedReceptors(export, mapping)
  }
  invisible(NULL)
}
