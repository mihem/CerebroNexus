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
