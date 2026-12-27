#' Read receptor records with explicit field semantics
#'
#' @param x Data frame, named scRepertoire list, Seurat object or H5AD path.
#' @param format Source layout. Use airr for AIRR data frames, tenx for
#'   Cell Ranger contigs and wide with an explicit chain map.
#' @param mapping Named character vector of source columns named by locus.
#' @param field Field name for wide values, e.g. reported_aa or junction_aa.
#' @param obsm Optional H5AD awkward-array entry name, otherwise read obs.
#' @return A data frame for resolveReceptorGroups. Original wide columns are
#'   retained. Use explicit sample and cell keys when barcodes recur.
#' @export
receptorRecords <- function(
  x,
  format = c("wide", "tenx", "airr", "scRepertoire"),
  mapping = NULL,
  field = "reported_aa",
  obsm = NULL
) {
  format <- match.arg(format)
  add_id <- function(frame, id) {
    if (
      "cell_id" %in%
        names(frame) &&
        !identical(as.character(frame$cell_id), as.character(id))
    ) {
      stop("Conflicting cell_id")
    }
    frame$cell_id <- id
    frame
  }
  if (inherits(x, "Seurat")) {
    x <- x[[]]
    x <- add_id(x, rownames(x))
  } else if (is.character(x) && length(x) == 1L) {
    ctx <- .h5adContext(x)
    obs <- .h5adReadDataFrame(ctx, "obs")
    if (is.null(obsm)) {
      x <- add_id(as.data.frame(obs$columns, check.names = FALSE), obs$index)
    } else {
      a <- .h5adReadAwkwardChains(ctx, paste0("obsm/", obsm))
      stopifnot(a$n == length(obs$index))
      x <- add_id(a$chains, obs$index[a$chains$row])
    }
  }
  if (format == "scRepertoire") {
    if (
      !is.list(x) ||
        is.data.frame(x) ||
        !length(x) ||
        is.null(names(x)) ||
        anyNA(names(x)) ||
        any(!nzchar(names(x))) ||
        anyDuplicated(names(x))
    ) {
      stop("Expected unique sample names")
    }
    return(do.call(
      rbind,
      lapply(names(x), function(s) {
        z <- x[[s]]
        .cnx_fields(z, "barcode")
        if ("source_sample" %in% names(z)) {
          stop("Reserved source_sample column")
        }
        z$source_sample <- rep(s, nrow(z))
        z
      })
    ))
  }
  stopifnot(is.data.frame(x), !anyDuplicated(names(x)))
  if (format == "tenx") {
    .cnx_fields(x, c("barcode", "chain", "cdr3", "cdr3_nt"))
    if (any(c("locus", "tenx_aa", "tenx_nt") %in% names(x))) {
      stop("Conflicting 10x fields")
    }
    x$locus <- x$chain
    names(x)[match(c("cdr3", "cdr3_nt"), names(x))] <- c("tenx_aa", "tenx_nt")
  } else if (format == "airr") {
    .cnx_fields(x, "cell_id")
  } else if (!is.null(mapping)) {
    .cnx_fields(x, mapping)
    if (
      is.null(names(mapping)) ||
        anyDuplicated(names(mapping)) ||
        anyDuplicated(mapping) ||
        !all(
          names(mapping) %in% c("TRA", "TRB", "TRG", "TRD", "IGH", "IGK", "IGL")
        ) ||
        length(field) != 1L ||
        !nzchar(field) ||
        any(c(field, "locus") %in% names(x))
    ) {
      stop("Invalid chain mapping")
    }
    x <- do.call(
      rbind,
      lapply(names(mapping), function(ch) {
        z <- x
        z$locus <- rep(ch, nrow(z))
        z[[field]] <- as.character(z[[mapping[[ch]]]])
        z
      })
    )
  }
  x
}
