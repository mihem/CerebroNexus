## Categorical colours shared by the Viewer and the Builder. The palette
## generator (.cerebroExtendPalette()) is defined in
## inst/viewer/core/runtime_shared.R, so an exported App draws a Group with
## more than 40 levels without the package.

#' The usable part of a data set's colours for one Group, or NULL.
#'
#' One rule for the exporter (which writes the colours into the CRB) and the
#' Builder (which offers them as "From the data set"): a named character vector
#' level -> "#RRGGBB". Colours that are not all valid hex colours make the whole
#' vector unusable; an entry without a level name is dropped, and when a level
#' name repeats the first colour is kept.
#' @noRd
.cerebroValidGroupColors <- function(colors) {
  if (
    !is.character(colors) ||
      is.null(names(colors)) ||
      !length(colors) ||
      anyNA(colors) ||
      !all(grepl("^#[0-9A-Fa-f]{6}$", colors))
  ) {
    return(NULL)
  }
  keep <- !is.na(names(colors)) &
    nzchar(names(colors)) &
    !duplicated(names(colors))
  colors <- colors[keep]
  if (length(colors)) colors else NULL
}
