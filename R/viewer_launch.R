#' Prepare a private launch index for an existing thin Viewer Pack
#'
#' Keeps the original CRB and Pack unchanged. The local index contains
#' metadata and the displayed axes of canonical projections. Treat it as
#' sensitive data. It requires a trusted local cache and a trusted CRB.
#' Set CEREBRO_VIEWER_INDEX_DIR before preparing and launching to use a
#' different cache root. Remove the returned file to disable the index.
#' @param file A thin HDF5 CRB with a Viewer Pack and categorical main group.
#' @return The index path, invisibly.
#' @export
prepareViewerLaunch <- function(file) {
  file <- normalizePath(file, mustWork = TRUE)
  env <- new.env(parent = baseenv())
  sys.source(.cerebroPackageResource("viewer", "core", "viewer_pack.R"), env)
  pack <- env$viewerPackOpen(file)
  if (is.null(pack)) {
    stop("A matching Viewer Pack is required.")
  }
  destination <- env$viewerLaunchIndexPath(pack)
  obj <- .readCerebroPayload(file)
  .crbContract()$.assertCurrentRuntimeCrb(obj, file)
  schema <- obj$crb_schema
  m <- pack$manifest
  group <- obj$getParameters()$main_group
  if (
    !is.list(schema) ||
      !identical(schema$version, 5L) ||
      !identical(obj$expression_backend$type, "h5") ||
      !identical(schema$n_cells, pack$cell_count) ||
      !identical(names(obj$meta_data), m$metadata_names) ||
      !length(obj$projections) ||
      !identical(names(obj$projections), m$projection_names) ||
      !setequal(names(obj$projections), schema$projection_rownames) ||
      !is.character(group) ||
      length(group) != 1L ||
      !group %in% names(obj$meta_data)
  ) {
    stop("Requires a thin CRB with canonical projections and a main group.")
  }
  cells <- env$viewerPackCellBarcodes(pack)
  if (
    is.null(cells) ||
      !.crbContract()$.runtimeCellNamesMatch(cells, schema$cell_names_hash) ||
      !identical(
        env$viewerPackCellOrderFingerprint(cells),
        m$cell_order_fingerprint
      ) ||
      !identical(obj$meta_data[[group]], env$viewerLaunchGroup(pack, group))
  ) {
    stop("Pack cell order or main group does not match the CRB.")
  }
  dimensions <- vapply(obj$projections, ncol, integer(1))
  obj$projections <- lapply(obj$projections, function(p) {
    if (!is.data.frame(p) || nrow(p) != pack$cell_count || ncol(p) < 2L) {
      stop("Invalid projection shape.")
    }
    if (ncol(p) > 3L) p[seq_len(3L)] else p
  })
  obj$meta_data[[group]] <- NULL
  header <- list(
    version = 1L,
    dataset = m$dataset_fingerprint,
    order = m$cell_order_fingerprint,
    group = group,
    dimensions = dimensions,
    object = obj
  )
  dir.create(
    dirname(destination),
    recursive = TRUE,
    showWarnings = FALSE,
    mode = "0700"
  )
  stage <- tempfile(tmpdir = dirname(destination))
  on.exit(unlink(stage), add = TRUE)
  .cerebroQs2Save(header, stage)
  if (
    !identical(env$viewerLaunchIndexPath(pack), destination) ||
      !identical(
        paste0("md5-crb-v1:", unname(tools::md5sum(file))),
        header$dataset
      )
  ) {
    stop("Source changed during preparation.")
  }
  if (!file.rename(stage, destination)) {
    stop("Cannot publish launch index.")
  }
  invisible(destination)
}
