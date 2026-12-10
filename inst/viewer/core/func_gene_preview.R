## A gene's values over the plotted cells as a small sample, for the preview
## card of a gene in the Gene(s) list: every `step`-th cell in the order of the
## plot (the browser draws the same cells from its own coordinates), at most
## about `max` of them.
expression_gene_preview_sample <- function(value, max = 6000L) {
  n <- length(value)
  if (!is.numeric(value) || !n) {
    return(NULL)
  }
  step <- max(1L, as.integer(ceiling(n / max)))
  sampled <- value[seq.int(1L, n, by = step)]
  sampled[!is.finite(sampled)] <- 0
  list(
    n = n,
    step = step,
    v = round(sampled, 2),
    max = max(sampled, 0)
  )
}

## The same for a section of the Spatial page: its positions and the gene's
## values over them, a spread of at most `max` cells (those with a position
## only), so the card can draw the section from the sample alone.
spatial_gene_preview_sample <- function(coordinates, value, max = 6000L) {
  if (
    !is.data.frame(coordinates) ||
      !is.numeric(value) ||
      nrow(coordinates) != length(value) ||
      !is.numeric(coordinates[["x"]]) ||
      !is.numeric(coordinates[["y"]])
  ) {
    return(NULL)
  }
  x <- coordinates[["x"]]
  y <- coordinates[["y"]]
  keep <- which(is.finite(x) & is.finite(y))
  if (length(keep) > max) {
    keep <- keep[unique(round(seq(1, length(keep), length.out = max)))]
  }
  if (!length(keep)) {
    return(NULL)
  }
  v <- value[keep]
  v[!is.finite(v)] <- 0
  v <- round(v, 2)
  list(
    x = signif(x[keep], 6L),
    y = signif(y[keep], 6L),
    v = v,
    max = max(v, 0)
  )
}
