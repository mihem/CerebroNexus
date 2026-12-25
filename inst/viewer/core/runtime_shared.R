## Pure helpers shared by the package and the Viewer runtime: the package loads
## this file into its own environment (.runtimeShared() in R/runtime_shared.R),
## the Viewer once per process. They must not need CerebroNexus, so that an App
## exported by createShinyApp() runs where the package is not installed.

## ---- Group colours ------------------------------------------------------ ##
## A palette that runs out of colours is extended, not stretched: its own
## colours stay where they are, and every further level gets the candidate
## colour farthest (in CIELAB) from all the colours chosen so far. Stretching
## with colorRampPalette() squeezed in-between shades that neighbouring levels
## could not be told apart by, and moved every level's colour whenever a level
## was added.

## sRGB (a matrix of red, green, blue in 0-255) to CIELAB (D65).
.cerebroSrgbToLab <- function(rgb) {
  linear <- rgb / 255
  linear <- ifelse(
    linear <= 0.04045,
    linear / 12.92,
    ((linear + 0.055) / 1.055)^2.4
  )
  xyz <- linear %*%
    t(matrix(
      c(
        0.4124564,
        0.3575761,
        0.1804375,
        0.2126729,
        0.7151522,
        0.0721750,
        0.0193339,
        0.1191920,
        0.9503041
      ),
      nrow = 3L,
      byrow = TRUE
    ))
  scaled <- sweep(xyz, 2L, c(0.95047, 1, 1.08883), "/")
  f <- ifelse(
    scaled > 216 / 24389,
    scaled^(1 / 3),
    (24389 / 27 * scaled + 16) / 116
  )
  cbind(
    L = 116 * f[, 2L] - 16,
    a = 500 * (f[, 1L] - f[, 2L]),
    b = 200 * (f[, 2L] - f[, 3L])
  )
}

.cerebro_palette_cache <- new.env(parent = emptyenv())

.cerebro_palette_max_distinct <- 2000L

## `n` colours: the first `n` of `base`, then as many more as needed, each the
## candidate farthest from all the colours chosen so far.
##
## The candidates are a grid over sRGB without the very dark, very light and
## grey colours, so an added colour is never lost against the white background.
## The result depends only on `base` and `n`, and is cached: the Viewer asks for
## a palette every time it draws a Group, and 1,201 levels take about 0.2 s.
.cerebroExtendPalette <- function(base, n) {
  n <- max(0L, as.integer(n))
  base <- as.character(base)
  if (n <= length(base)) {
    return(base[seq_len(n)])
  }
  ## Past a couple of thousand levels more colours do not help the eye, and the
  ## candidate grid (about 12,000 colours) would run out: cycle instead.
  if (n > .cerebro_palette_max_distinct) {
    return(rep_len(
      .cerebroExtendPalette(base, .cerebro_palette_max_distinct),
      n
    ))
  }
  key <- paste(c(base, n), collapse = " ")
  cached <- .cerebro_palette_cache[[key]]
  if (!is.null(cached)) {
    return(cached)
  }
  steps <- seq(0, 255, length.out = 24L)
  grid <- as.matrix(expand.grid(r = steps, g = steps, b = steps))
  lab <- .cerebroSrgbToLab(grid)
  keep <- lab[, 1L] >= 25 &
    lab[, 1L] <= 92 &
    sqrt(lab[, 2L]^2 + lab[, 3L]^2) >= 20
  grid <- grid[keep, , drop = FALSE]
  lab <- lab[keep, , drop = FALSE]
  distance_to <- function(point) {
    (lab[, 1L] - point[[1L]])^2 +
      (lab[, 2L] - point[[2L]])^2 +
      (lab[, 3L] - point[[3L]])^2
  }
  nearest <- rep(Inf, nrow(lab))
  if (length(base)) {
    chosen <- .cerebroSrgbToLab(t(grDevices::col2rgb(base)))
    for (i in seq_len(nrow(chosen))) {
      nearest <- pmin(nearest, distance_to(chosen[i, ]))
    }
  }
  added <- character(n - length(base))
  for (i in seq_along(added)) {
    best <- which.max(nearest)
    added[[i]] <- grDevices::rgb(
      grid[best, 1L],
      grid[best, 2L],
      grid[best, 3L],
      maxColorValue = 255
    )
    nearest <- pmin(nearest, distance_to(lab[best, ]))
  }
  out <- c(base, added)
  if (length(ls(.cerebro_palette_cache)) > 200L) {
    rm(list = ls(.cerebro_palette_cache), envir = .cerebro_palette_cache)
  }
  .cerebro_palette_cache[[key]] <- out
  out
}

## ---- CRB and Viewer Pack reads --------------------------------------- ##
## The number of threads qs2 reads a CRB or a Viewer Pack asset on.
.cerebroReadThreads <- function(
  requested = qs2::qopt("nthreads"),
  cores = parallel::detectCores(),
  limit = Sys.getenv("_R_CHECK_LIMIT_CORES_", "")
) {
  threads <- suppressWarnings(as.integer(requested))
  if (length(threads) != 1L || is.na(threads) || threads < 1L) {
    threads <- 1L
  }
  ## When the user has not set qopt("nthreads") (its default is one), read on
  ## up to eight threads: a 1.3 million cell CRB takes ~3 s on one thread and
  ## under a second on eight (the decompression is parallel, the R object is
  ## built the same either way).
  if (threads == 1L) {
    threads <- 8L
  }
  cores <- suppressWarnings(as.integer(cores))
  if (length(cores) == 1L && !is.na(cores) && cores >= 1L) {
    threads <- min(threads, cores)
  }
  if (nzchar(limit) && !identical(toupper(limit), "FALSE")) {
    threads <- min(threads, 2L)
  }
  threads
}

## A qs2 built without TBB cannot read on several threads. qs2 0.1.1 to 0.1.5
## stop with "nthreads > 1 requires TBB"; from 0.1.6 on it only warns and reads
## on one thread itself. The first such condition is remembered for the session
## and, after the error, the read is repeated on one thread, which every build
## supports. The condition is recognised by its message, because qs2's own
## check_TBB() is not exported and using it would add an R CMD check NOTE.
.runtimeQs2State <- new.env(parent = emptyenv())

.runtimeQs2Read <- function(
  file,
  read = qs2::qs_read,
  threads = .cerebroReadThreads(),
  state = .runtimeQs2State
) {
  if (threads > 1L && !isTRUE(state$no_tbb)) {
    no_tbb <- function(condition) {
      grepl("TBB", conditionMessage(condition), fixed = TRUE)
    }
    result <- tryCatch(
      withCallingHandlers(
        list(value = read(file, nthreads = threads)),
        warning = function(warning) {
          if (no_tbb(warning)) {
            state$no_tbb <- TRUE
            invokeRestart("muffleWarning")
          }
        }
      ),
      error = function(error) if (no_tbb(error)) NULL else stop(error)
    )
    if (!is.null(result)) {
      return(result$value)
    }
    state$no_tbb <- TRUE
  }
  read(file, nthreads = 1L)
}

## ---- Spatial point size ------------------------------------------------ ##
## The point size (in CSS pixels) that suits a section's cells in a panel of
## `panel` pixels, written to the Pack when it is built: about the spacing of
## the points on screen (the tissue's area in the panel, its plot area times
## the share of the section's bounding box its cells occupy, over the number of
## cells, as a side), times 1.3, from 1 to 4. The Viewer scales it to the
## panels it draws and lets any size an author or a reader sets win. NA for a
## section without usable coordinates.
.viewerPackSpatialPointSize <- function(
  coordinates,
  panel = c(300, 250),
  padding = 20,
  lattice = 64L
) {
  x <- suppressWarnings(as.numeric(coordinates[, 1L]))
  y <- suppressWarnings(as.numeric(coordinates[, 2L]))
  keep <- is.finite(x) & is.finite(y)
  x <- x[keep]
  y <- y[keep]
  if (!length(x)) {
    return(NA_real_)
  }
  width <- diff(range(x))
  height <- diff(range(y))
  if (!(width > 0) || !(height > 0)) {
    return(NA_real_)
  }
  available <- panel - padding
  scale <- min(available[[1L]] / width, available[[2L]] / height)
  area <- (width * scale) * (height * scale)
  cell <- function(v, low, span) {
    pmin(lattice - 1L, floor((v - low) / span * lattice))
  }
  share <- length(unique(
    cell(x, min(x), width) * lattice + cell(y, min(y), height)
  )) /
    lattice^2
  size <- 1.3 * sqrt(area * share / length(x))
  max(1, min(4, round(size, 1L)))
}

# Linked views draws cells with a finite pair of planar coordinates.
.viewerProjectionCount <- function(x) {
  if (is.null(ncol(x)) || ncol(x) < 2L) {
    return(0L)
  }
  sum(is.finite(x[, 1L]) & is.finite(x[, 2L]))
}
