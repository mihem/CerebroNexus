# Rscript --vanilla check_viewer_launch.R path/to/thin.crb
library(CerebroNexus)
path <- normalizePath(commandArgs(TRUE)[[1L]], mustWork = TRUE)
root <- system.file("viewer", package = "CerebroNexus", mustWork = TRUE)
e <- new.env(parent = globalenv())
for (f in c(
  "core/runtime_shared.R",
  "plotting_functions.R",
  "core/viewer_pack.R",
  "core/crb_contract.R",
  "msigdb.R",
  "crb_cache.R",
  "ui_rgb_fields.R",
  "ui_background_image_editor.R",
  "ui_point_size.R",
  "utility_functions.R"
)) {
  sys.source(file.path(root, f), e)
}
measure <- function(label, expr) {
  elapsed <- system.time(value <- force(expr))[["elapsed"]]
  cat(label, elapsed, "seconds\n")
  value
}
index <- measure("prepare", prepareViewerLaunch(path))
cat("bytes", file.size(index), file.size(path), "\n")
reads <- 0L
reader <- e$read_cerebro_file
e$read_cerebro_file <- function(file) {
  reads <<- reads + 1L
  reader(file)
}
obj <- measure("indexed", e$viewerReadLaunch(path))
stopifnot(!is.null(obj))
expected <- as.integer(any(attr(obj, "viewer_launch")$dimensions > 3L))
obj <- e$.attachExternalExpression(obj, path)
metadata <- measure("metadata", obj$meta_data)
stopifnot(reads == 0L)
axes <- measure("raw", obj$projections)
stopifnot(
  reads == expected,
  identical(axes, obj$projections),
  reads == expected
)
ref <- e$.attachExternalExpression(reader(path), path)
stopifnot(identical(metadata, ref$meta_data), identical(axes, ref$projections))
print(vapply(axes, ncol, integer(1)))
cat(
  "Exact metadata and all projection dimensions verified. Full reads:",
  reads,
  "\n"
)
