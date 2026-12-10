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
## only, chosen by spatial_section_preview_points()), so the card can draw the
## section from the sample alone.
spatial_gene_preview_sample <- function(coordinates, value, max = 6000L) {
  if (
    !is.data.frame(coordinates) ||
      !is.numeric(value) ||
      nrow(coordinates) != length(value)
  ) {
    return(NULL)
  }
  points <- spatial_section_preview_points(coordinates, max)
  if (is.null(points)) {
    return(NULL)
  }
  v <- value[points$rows]
  v[!is.finite(v)] <- 0
  v <- round(v, 2)
  list(x = points$x, y = points$y, v = v, max = max(v, 0))
}
