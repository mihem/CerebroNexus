#' Summarise exact receptor grouping before publication
#'
#' @param result Output of resolveReceptorGroups.
#' @param receptor Receptor family for the declared group.
#' @param label Short description of the group definition.
#' @return A bounded description for Builder and Viewer.
#' @export
receptorGroupPlan <- function(result, receptor, label) {
  stopifnot(
    receptor %in% c("TCR", "BCR"),
    length(receptor) == 1L,
    is.character(label),
    length(label) == 1L,
    !is.na(label),
    nzchar(trimws(label)),
    nchar(label) <= 100L
  )
  def <- result$definition
  family <- if (receptor == "TCR") {
    c("TRA", "TRB", "TRG", "TRD")
  } else {
    c("IGH", "IGK", "IGL")
  }
  if (!all(def$chains %in% family)) {
    stop("Receptor family and chains disagree")
  }
  a <- result$assignments
  if (!nrow(a) || !any(!is.na(a$group))) {
    stop("No eligible cells for this definition")
  }
  list(
    version = 1L,
    receptor = receptor,
    label = label,
    field = "receptor_group",
    definition = def,
    denominator = sum(!is.na(a$group)),
    total = nrow(a),
    groups = length(unique(a$group[!is.na(a$group)])),
    exclusions = as.list(table(a$status[a$status != "assigned"])),
    records = as.list(table(result$record_status))
  )
}

#' Attach one explicit receptor definition to a Seurat input or Cerebro object
#'
#' @param object A Seurat input for Builder or a Cerebro object (updated by reference).
#' @param result Output of resolveReceptorGroups.
#' @param cell_ids Unique cell names in assignment order.
#' @param receptor,label See receptorGroupPlan.
#' @return The updated object. Store the source records separately.
#' @export
attachReceptorGroups <- function(object, result, cell_ids, receptor, label) {
  plan <- receptorGroupPlan(result, receptor, label)
  seurat <- inherits(object, "Seurat")
  md <- if (seurat) object[[]] else object$getMetaData()
  target <- if (seurat) rownames(md) else as.character(md$cell_barcode)
  if (
    length(cell_ids) != plan$total ||
      anyNA(cell_ids) ||
      anyDuplicated(cell_ids) ||
      anyDuplicated(target) ||
      !setequal(target, cell_ids)
  ) {
    stop("Cell identities do not match")
  }
  if (any(c(plan$field, "receptor_status") %in% names(md))) {
    stop("Receptor metadata already present")
  }
  idx <- match(target, cell_ids)
  md[[plan$field]] <- result$assignments$group[idx]
  md$receptor_status <- result$assignments$status[idx]
  if (seurat) {
    object@meta.data <- md
    object@misc$cerebro_receptor_plan <- plan
  } else {
    object$meta_data <- md
    object$addParameters("receptor_group_plan", plan)
  }
  object
}

#' Preview candidate definitions on the actual records
#' @param records,cells See resolveReceptorGroups.
#' @param definitions Named list of argument lists for resolveReceptorGroups.
#' @return A data frame with eligible counts or a diagnostic per definition.
#' @export
previewReceptorGroups <- function(records, cells, definitions) {
  if (
    !length(definitions) ||
      is.null(names(definitions)) ||
      anyNA(names(definitions)) ||
      any(!nzchar(names(definitions))) ||
      anyDuplicated(names(definitions))
  ) {
    stop("Name every definition uniquely")
  }
  do.call(
    rbind,
    lapply(names(definitions), function(label) {
      z <- tryCatch(
        do.call(
          resolveReceptorGroups,
          c(list(records = records, cells = cells), definitions[[label]])
        ),
        error = identity
      )
      ok <- !inherits(z, "error")
      data.frame(
        definition = label,
        eligible = if (ok) z$denominator else NA_integer_,
        ambiguous = if (ok) {
          sum(z$assignments$status == "ambiguous")
        } else {
          NA_integer_
        },
        unmatched = if (ok) {
          sum(z$record_status == "unmatched")
        } else {
          NA_integer_
        },
        diagnostic = if (!ok) {
          conditionMessage(z)
        } else if (!z$denominator) {
          "No eligible cells"
        } else {
          ""
        }
      )
    })
  )
}
