##----------------------------------------------------------------------------##
## Projection inspector: summaries of the cells the projection shows. Pure
## functions; the reactives in obj_inspector.R feed them.
##----------------------------------------------------------------------------##

## Math.imul(x, 2654435761) >>> 0 of cell_views.js for whole numbers `x`
## below 2^32, exactly: the factors are split into 16-bit halves so that no
## partial product reaches 2^53 (a plain double product does past 3.39
## million cells).
projectionInspectorImul <- function(x) {
  x <- as.numeric(x)
  k_hi <- 40503 # 2654435761 %/% 65536
  k_lo <- 31153 # 2654435761 %% 65536
  x_hi <- x %/% 65536
  x_lo <- x %% 65536
  cross <- (x_hi * k_lo + x_lo * k_hi) %% 65536
  (x_lo * k_lo + cross * 65536) %% 4294967296
}

## Which of `n` frame rows the browser keeps at "% of cells" `percentage`
## when it samples the frame itself: percentageMask() in cell_views.js, a
## stable hash of the 0-based row i, (Math.imul(i + 1, 2654435761) >>> 0) /
## 2^32 below percentage / 100.
projectionInspectorPercentageMask <- function(n, percentage) {
  n <- as.integer(n)
  if (!length(n) || is.na(n) || n < 1L) {
    return(logical())
  }
  if (!length(percentage) || is.na(percentage) || percentage >= 100) {
    return(rep(TRUE, n))
  }
  projectionInspectorImul(seq_len(n)) / 4294967296 < percentage / 100
}

##----------------------------------------------------------------------------##
## Card markup, from the shared blocks of core/inspector_cards.R. Every name
## goes through htmltools tags.
##----------------------------------------------------------------------------##

projectionInspectorViewCard <- function(view) {
  row <- function(label, ...) {
    htmltools::div(
      class = "cn-insp-def",
      htmltools::span(class = "cn-insp-def-label", label),
      htmltools::span(class = "cn-insp-def-value", ...)
    )
  }
  number <- function(x) {
    if (length(x) == 1L && is.numeric(x) && !is.na(x)) {
      inspectorNum(format(x, trim = TRUE))
    }
  }
  htmltools::tagList(inspectorCard(
    "view",
    "View",
    htmltools::div(
      class = "cn-insp-defs",
      if (length(view$projection)) row("Projection", view$projection),
      if (length(view$axes) >= 2L) {
        row(
          "Axes",
          inspectorNum(do.call(
            htmltools::tagList,
            as.list(utils::head(as.vector(rbind(view$axes, " \u00d7 ")), -1L))
          ))
        )
      },
      ## One row for the cells drawn: the "% of cells" setting only shows
      ## beside the count when it leaves cells out (at 100 % the count says
      ## all of it).
      if (length(view$n_shown) && length(view$n_total)) {
        row(
          "Cells shown",
          inspectorNum(projectionInspectorCount(view$n_shown)),
          " / ",
          inspectorNum(projectionInspectorCount(view$n_total)),
          if (length(view$percentage) && view$percentage < 100) {
            htmltools::span(
              class = "cn-insp-muted-inline",
              " \u00b7 ",
              inspectorNum(sprintf("%g%%", view$percentage)),
              " sampled"
            )
          }
        )
      } else if (length(view$percentage)) {
        row(
          "% of cells",
          inspectorNum(sprintf("%g%%", view$percentage))
        )
      },
      if (!is.null(number(view$point_size))) {
        row("Point size", number(view$point_size))
      },
      if (!is.null(number(view$point_opacity))) {
        row("Opacity", number(view$point_opacity))
      },
      if (length(view$gpu) == 1L && !is.na(view$gpu)) {
        row(
          "GPU acceleration",
          if (isTRUE(view$gpu)) "On (WebGPU / WebGL)" else "Off (CPU)",
          ## Shown by custom.css when cell_points_gpu.js finds no GPU.
          htmltools::span(
            class = "cn-insp-no-gpu-note",
            " \u00b7 no GPU in this browser"
          )
        )
      }
    )
  ))
}
