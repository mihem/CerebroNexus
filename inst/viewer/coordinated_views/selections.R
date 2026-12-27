# Membership is always in the canonical order used by Linked views.
# Inputs are data, never R expressions. Missing values match no comparison.
cv_selection_eval <- function(rule, n, metadata, gene) {
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  if (
    !is.list(rule) ||
      !scalar(rule$mode) ||
      !rule$mode %in% c("all", "any") ||
      !is.list(rule$terms) ||
      !length(rule$terms) ||
      length(rule$terms) > 32L
  ) {
    stop("Provide 1 to 32 conditions and choose All or Any.")
  }
  every <- rule$mode == "all"
  result <- rep(every, n)
  for (term in rule$terms) {
    if (
      !is.list(term) ||
        !all(vapply(
          c("kind", "field", "value", "op"),
          function(k) scalar(term[[k]]),
          logical(1)
        )) ||
        !nzchar(term$field)
    ) {
      stop("Each condition needs a field, operator and value.")
    }
    x <- switch(
      term$kind,
      meta = metadata(term$field),
      gene = gene(term$field),
      NULL
    )
    if (is.null(x) || length(x) != n || !is.atomic(x) || !is.null(dim(x))) {
      stop("Unknown or unavailable field: ", term$field)
    }
    op <- term$op
    value <- term$value
    if (is.numeric(x)) {
      value <- suppressWarnings(as.numeric(value))
      if (!is.finite(value)) stop("Enter a number for ", term$field)
    } else {
      if (!op %in% c("==", "!=")) {
        stop("Use = or ≠ for categorical fields.")
      }
      if (is.factor(x) && value %in% levels(x)) {
        value <- match(value, levels(x))
        x <- as.integer(x)
      } else {
        x <- as.character(x)
      }
    }
    match <- switch(
      op,
      "==" = x == value,
      "!=" = x != value,
      ">" = x > value,
      ">=" = x >= value,
      "<" = x < value,
      "<=" = x <= value,
      stop("Unsupported comparison.")
    )
    match[is.na(match)] <- FALSE
    result <- if (every) result & match else result | match
  }
  result
}

cv_selection_bits <- function(mask) {
  padded <- c(as.raw(mask), raw((-length(mask)) %% 8L))
  base64enc::base64encode(packBits(padded, type = "raw"))
}
