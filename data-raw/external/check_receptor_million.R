# Requires the original Ren H5 demo and --check-immune references.
pkgload::load_all(quiet = TRUE, helpers = FALSE)
d <- normalizePath(commandArgs(TRUE)[1], mustWork = TRUE)
out <- file.path(d, "immune-checks", "million")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
o <- readCerebro(file.path(d, "ren/viewer/h5/cerebro_COVID19_ALL.crb"))
md <- o$getMetaData()
x <- data.table::fread(
  file.path(d, "immune-checks/reference/ren-TCR.csv"),
  colClasses = "character",
  nThread = 2
)
idx <- match(x$cellBarcode, md$cell_barcode)
stopifnot(
  nrow(md) == 1462702L,
  !anyNA(idx),
  !anyDuplicated(idx),
  all(x$PatientID == md$PatientID[idx]),
  all(x$sampleID == md$sampleID[idx])
)
md$TRA <- x$TCRA_cdr3aa[match(seq_len(nrow(md)), idx)]
md$TRB <- x$TCRB_cdr3aa[match(seq_len(nrow(md)), idx)]
o$meta_data <- md
t <- system.time(.attachMappedReceptors(
  o,
  list(
    pair = "ab",
    type = "cdr3_aa",
    first = "TRA",
    second = "TRB",
    scope = "PatientID",
    modes = c("second", "paired")
  )
))
print(t)
# Confirm one-to-one group equivalence by independent tuple grouping.
for (i in 1:2) {
  p <- o$getParameters()$receptor_group_options[[i]]
  id <- o$meta_data[[p$field]]
  fields <- c("PatientID", "TCRB_cdr3aa", if (i == 2) "TCRA_cdr3aa")
  good <- Reduce(
    "&",
    lapply(fields[-1], function(f) grepl("^[ACDEFGHIKLMNPQRSTVWY]+$", x[[f]]))
  )
  ref <- x[good, ..fields]
  stopifnot(setequal(which(!is.na(id)), idx[good]))
  ref$observed <- id[idx[good]]
  stopifnot(
    data.table::uniqueN(ref) == data.table::uniqueN(ref, by = fields),
    data.table::uniqueN(ref) == data.table::uniqueN(ref$observed)
  )
  message(p$label, " eligible=", p$denominator, " groups=", p$groups)
}
# Thin CRBs refer to sibling files by basename. Isolate both from the original.
for (suffix in c(".immune.qs2", ".h5")) {
  path <- file.path(d, "ren/viewer/h5", paste0("cerebro_COVID19_ALL", suffix))
  target <- file.path(out, basename(path))
  if (!file.exists(target)) {
    stopifnot(file.copy(path, target))
  }
  stopifnot(identical(
    unname(tools::md5sum(path)),
    unname(tools::md5sum(target))
  ))
}
dest <- file.path(out, "cerebro_COVID19_ALL.crb")
print(system.time(saveCerebro(o, dest, viewer_binary = "always")))
stopifnot(validateViewerPack(dest, full = TRUE)$valid)
message("Validated ", dest)
