# Additional validation after run-demo.R --check-immune. No expression matrix required.
pkgload::load_all(quiet = TRUE, helpers = FALSE)
d <- file.path(commandArgs(TRUE)[1], "immune-checks")
paths <- list.files(file.path(d, "source"), full.names = TRUE, recursive = TRUE)
for (path in paths) {
  if (endsWith(path, "tsv")) {
    z <- receptorRecords(read.delim(path, colClasses = "character"), "airr")
    id <- z$cell_id
  } else {
    x <- read.csv(path, comment.char = "#", colClasses = "character")
    if ("Cell_Index" %in% names(x)) {
      id <- x$Cell_Index
      z <- data.frame(
        id = id,
        locus = ifelse(x$Chain_Type == "BCR_Heavy", "IGH", NA),
        productive = x$Productive,
        reported_aa = x[[grep("^CDR3_Translation", names(x), value = TRUE)]]
      )
      chain <- "IGH"
    } else {
      x <- receptorRecords(x, "tenx")
      id <- x$barcode
      z <- data.frame(
        id = id,
        locus = x$locus,
        productive = x$productive,
        reported_aa = x$tenx_aa
      )
      chain <- if ("TRB" %in% z$locus) "TRB" else "IGH"
    }
    cells <- unique(z["id"])
    a <- resolveReceptorGroups(
      z,
      cells,
      "id",
      chain,
      "reported_aa",
      character(),
      TRUE
    )
    # Independent per-cell reference, retaining one distinct productive call.
    keep <- which(
      z$locus == chain &
        toupper(z$productive) == "TRUE" &
        !is.na(z$reported_aa) &
        !z$reported_aa %in% c("", "None", "NA", "-")
    )
    expected <- vapply(
      split(z$reported_aa[keep], z$id[keep]),
      function(v) {
        u <- unique(v)
        if (length(u) == 1) u else NA_character_
      },
      character(1)
    )
    stopifnot(identical(unname(expected[cells$id]), a$assignments$group))
    write.csv(
      cbind(cells, a$assignments),
      file.path(d, "reference", paste0(basename(path), ".groups.csv")),
      row.names = FALSE
    )
    message(basename(path), " eligible=", a$denominator)
  }
  counts <- read.csv(
    file.path(d, "reference", paste0(basename(path), ".cells.csv")),
    colClasses = "character"
  )
  stopifnot(
    setequal(names(table(id)), counts$cell),
    all(as.integer(table(id)[counts$cell]) == as.integer(counts$records))
  )
}
