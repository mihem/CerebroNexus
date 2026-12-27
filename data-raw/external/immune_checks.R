# Independent input baselines. Do not mix contig counts and cell counts.
check_immune_inputs <- function(root, demos_dir, force = FALSE) {
  manifest <- read.csv(file.path(demos_dir, "immune_checks.csv"))
  base <- paste0(
    "https://raw.githubusercontent.com/scverse/scirpy/",
    "c4d3d9a3f92a1a746487f3ac386b9828abf452ed/src/scirpy/tests/data/"
  )
  folder <- file.path(root, "immune-checks")
  out <- file.path(folder, "reference")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_len(nrow(manifest))) {
    spec <- as.list(manifest[i, ])
    spec$url <- paste0(base, spec$path)
    path <- demo_download_file(
      spec,
      file.path(folder, "source", spec$path),
      force
    )
    stopifnot(demo_validate_file(path, spec, checksum = TRUE))
    x <- read.table(
      path,
      header = TRUE,
      sep = if (endsWith(path, ".tsv")) "\t" else ",",
      comment.char = if (startsWith(spec$path, "bd/")) "#" else "",
      colClasses = "character",
      check.names = FALSE,
      na.strings = NULL
    )
    field <- intersect(c("barcode", "cell_id", "Cell_Index"), names(x))
    stopifnot(length(field) == 1L)
    ids <- x[[field]]
    counts <- table(ids[nzchar(ids)])
    stopifnot(nrow(x) == spec$rows, length(counts) == spec$cells)
    write.csv(
      data.frame(cell = names(counts), records = as.integer(counts)),
      file.path(out, paste0(basename(path), ".cells.csv")),
      row.names = FALSE
    )
    message(spec$path, "  rows=", nrow(x), " cells=", length(counts))
  }
  check_local_repertoires(root, out)
}

# Source-only references, intentionally independent of the app's assignment code.
check_local_repertoires <- function(root, out) {
  st <- file.path(root, "slide-tags-melanoma")
  src <- file.path(st, "source", "41586_2023_6837_MOESM12_ESM.csv")
  if (file.exists(src)) {
    x <- read.csv(src)
    stopifnot(!anyDuplicated(x[[1]]), nrow(x) == 1020)
    for (pair in c(FALSE, TRUE)) {
      valid <- !is.na(x$beta) & (!pair | !is.na(x$alpha))
      target <- x$beta %in%
        "CASRASNEQFF" &
        (!pair | x$alpha %in% "CAEWYNQGGKLIF")
      tab <- table(x$cell_type_2_lobe[valid], target[valid])
      ft <- fisher.test(tab)
      stopifnot(
        all(
          as.vector(tab) ==
            if (pair) c(151, 177, 2, 28) else c(347, 331, 11, 72)
        ),
        abs(ft$p.value / (if (pair) 9.62594e-6 else 1.14006309e-11) - 1) < 1e-5
      )
      ids <- sort(x[[1]][target])
      selected <- file.path(st, "selected.csv")
      if (!pair && file.exists(selected)) {
        stopifnot(identical(ids, sort(read.csv(selected)$cell_barcode)))
      }
      writeLines(ids, file.path(out, if (pair) "paired.txt" else "beta.txt"))
      message(
        "Slide-tags n=",
        length(ids),
        " OR=",
        ft$estimate,
        " P=",
        ft$p.value
      )
    }
  }
  path <- file.path(root, "tcell/builder/tcr.rds")
  if (file.exists(path)) {
    z <- readRDS(path)
    stopifnot(
      !anyDuplicated(z$Cell_Name),
      sum(z$CDR3.A2 == "-", na.rm = TRUE) == 132789,
      sum(z$CDR3.B2 == "-", na.rm = TRUE) == 141316
    )
    write.csv(
      z[, c("Cell_Name", "patient", "cloneID", "CDR3.A2", "CDR3.B2")],
      file.path(out, "zheng.csv"),
      row.names = FALSE
    )
  }
  for (id in c("pbmc-tcr-bcr", "hla-dextramer")) {
    path <- file.path(root, "content-inputs", id, "immune.rds")
    if (!file.exists(path)) {
      next
    }
    a <- do.call(rbind, readRDS(path))
    stopifnot(
      !anyDuplicated(a$barcode),
      all(
        sapply(a[-1], function(v) length(unique(na.omit(v)))) ==
          if (id == "hla-dextramer") {
            c(817, 864, 835, 877)
          } else {
            c(914, 927, 927, 927)
          }
      )
    )
    write.csv(a, file.path(out, paste0(id, ".csv")), row.names = FALSE)
  }
  for (r in c("TCR", "BCR")) {
    path <- file.path(
      root,
      "ren/source",
      sprintf("GSE158055_covid19_%s_vdjnt_pclone.tsv", tolower(r))
    )
    if (!file.exists(path)) {
      next
    }
    a <- data.table::fread(
      path,
      select = c(1, 2, 3, 8, 14, 16),
      colClasses = "character",
      nThread = 2
    )
    stopifnot(
      !anyDuplicated(a[[1]]),
      length(unique(a[[3]])) == if (r == "TCR") 136 else 115
    )
    keep <- grepl("^[A-Z]{5,}$", a[[4]]) & grepl("^[A-Z]{5,}$", a[[5]])
    key <- paste(a[[4]][keep], a[[5]][keep])
    message(
      r,
      " paired strings observed across donors: ",
      sum(table(unique(data.frame(key, donor = a[[3]][keep]))$key) > 1)
    )
    data.table::fwrite(a, file.path(out, paste0("ren-", r, ".csv")))
  }
}
