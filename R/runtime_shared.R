## Pure helpers shared with the Viewer runtime (inst/viewer/core/
## runtime_shared.R): an App exported by createShinyApp() runs without the
## package, so the Viewer cannot call them in its namespace. Load the file once
## per R process.
.runtimeShared <- local({
  shared <- NULL
  function() {
    if (is.null(shared)) {
      ## Cache only after the file has been sourced: a failed load must not
      ## leave an empty environment behind for later calls.
      loaded <- new.env(parent = baseenv())
      sys.source(
        .cerebroPackageResource("viewer", "core", "runtime_shared.R"),
        loaded
      )
      shared <<- loaded
    }
    shared
  }
})

## `n` colours: the first `n` of `base`, then each further one as far as it can
## be from all the others.
.cerebroExtendPalette <- function(base, n) {
  .runtimeShared()$.cerebroExtendPalette(base, n)
}

## The number of threads qs2 reads a CRB on.
.cerebroReadThreads <- function(...) {
  .runtimeShared()$.cerebroReadThreads(...)
}

## The point size that suits a section's cells, written to the Viewer Pack.
.viewerPackSpatialPointSize <- function(coordinates, ...) {
  .runtimeShared()$.viewerPackSpatialPointSize(coordinates, ...)
}

## Builder source mode loads the implementation directly from runtime_shared.R.
.runtimeQs2Read <- function(file, read, threads, state) {
  .runtimeShared()$.runtimeQs2Read(file, read, threads, state)
}

.viewerProjectionCount <- function(x) {
  .runtimeShared()$.viewerProjectionCount(x)
}
