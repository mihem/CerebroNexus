# From the checkout root after run-demo.R --check-immune and Slide-tags builder.
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L)
pkgload::load_all(quiet = TRUE, helpers = FALSE)
root <- normalizePath(args[[1]], mustWork = TRUE)
out <- file.path(root, "immune-checks", "validation")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
source("inst/builder/build.R")
source("inst/viewer/clone_contract.R")
source("inst/viewer/coordinated_views/bundle.R")
`%||%` <- function(a, b) if (is.null(a)) b else a
.builder_viewer_pack_options <- list(mode = "always", threshold = 100000L)
path <- file.path(root, "slide-tags-melanoma/builder/slide_tags_melanoma.h5ad")
rd <- function(key) as.vector(rhdf5::h5read(path, key))
md <- receptorRecords(path)
ids <- md$cell_id
genes <- rd("var/_index")
mat <- Matrix::sparseMatrix(
  i = rd("X/indices"),
  p = rd("X/indptr"),
  x = rd("X/data"),
  dims = c(length(genes), length(ids)),
  index1 = FALSE,
  dimnames = list(genes, ids)
)
# Preserve normalized X as data, not as counts.
obj <- SeuratObject::CreateSeuratObject(
  counts = SeuratObject::CreateAssay5Object(data = mat),
  assay = "RNA"
)
rownames(md) <- ids
obj <- SeuratObject::AddMetaData(obj, md)
emb <- t(rhdf5::h5read(path, "obsm/X_umap"))
dimnames(emb) <- list(ids, c("UMAP_1", "UMAP_2"))
obj[["umap"]] <- SeuratObject::CreateDimReducObject(
  embeddings = emb,
  key = "UMAP_",
  assay = "RNA"
)
records <- receptorRecords(obj, mapping = c(TRA = "TRA", TRB = "TRB"))
for (label in c("beta", "paired")) {
  chains <- if (label == "beta") "TRB" else c("TRA", "TRB")
  r <- resolveReceptorGroups(
    records,
    md,
    "cell_id",
    chains,
    "reported_aa",
    character()
  )
  object <- attachReceptorGroups(
    obj,
    r,
    ids,
    "TCR",
    paste(paste(chains, collapse = "+"), "reported AA")
  )
  item <- list(
    name = paste("Slide-tags", label),
    organism = "hg",
    assay = "RNA",
    layer = "data",
    included_groups = "cell_type",
    default_group = "cell_type",
    nUMI = "nUMI",
    nGene = "nGene",
    included_projections = "umap",
    expression_backend = "h5",
    analyses = character(),
    metadata_policy = list(
      included = c(
        "TRA",
        "TRB",
        "compartment",
        "receptor_group",
        "receptor_status"
      )
    ),
    manifest = list(
      immune_repertoire = list(
        evidence = list(
          normalized = list(receptor_plan = object@misc$cerebro_receptor_plan)
        )
      )
    )
  )
  dest <- file.path(out, paste0(label, ".crb"))
  .builder_build_export(object, item, dest)
  saved <- readCerebro(dest)
  actual <- saved$getMetaData()
  ref <- readLines(file.path(
    root,
    "immune-checks/reference",
    paste0(label, ".txt")
  ))
  group <- actual$receptor_group[match(ref[1], actual$cell_barcode)]
  selected <- actual[which(actual$receptor_group == group), ]
  stopifnot(
    setequal(selected$cell_barcode, ref),
    validateViewerPack(dest, full = TRUE)$valid
  )
  bundle <- cv_build_clone(saved, seq_along(ids), length(ids), TRUE)$bundle
  code <- match(group, bundle$label) - 1L
  stopifnot(setequal(
    actual$cell_barcode[bundle$index[bundle$code == code] + 1L],
    ref
  ))
  write.csv(
    selected,
    file.path(out, paste0(label, "-export.csv")),
    row.names = FALSE
  )
  message(label, " verified ", nrow(selected), "/", r$denominator)
}

# Exercise the GUI's field mapping through the actual Builder exporter.
source("inst/builder/ui/core_stage/specialized.R")
mapping <- builder_receptor_mapping(
  "ab",
  "reported_aa",
  "TRA",
  "TRB",
  ".pooled",
  "second",
  names(obj[[]])
)
item$manifest$immune_repertoire$evidence$normalized <- list(
  receptor_mapping = mapping
)
item$metadata_policy$included <- c("TRA", "TRB", "compartment")
dest <- file.path(out, "mapped.crb")
.builder_build_export(obj, item, dest)
saved <- readCerebro(dest)
choices <- saved$getParameters()$receptor_group_options
stopifnot(
  identical(
    as.integer(vapply(choices, function(p) p$denominator, numeric(1))),
    c(761L, 419L, 358L)
  ),
  validateViewerPack(dest, full = TRUE)$valid
)
message("Mapped Builder export and Pack verified")

item$manifest$immune_repertoire$evidence$normalized <- list(
  receptor_mapping = .detectReceptorMapping(obj[[]])
)
dest <- file.path(out, "automatic.crb")
.builder_build_export(obj, item, dest)
actual <- readCerebro(dest)
choices <- actual$getParameters()$receptor_group_options
stopifnot(
  identical(
    vapply(choices, function(p) p$denominator, integer(1)),
    c(761L, 358L, 419L)
  ),
  sum(actual$getMetaData()$receptor_group %in% "CASRASNEQFF") == 83L,
  validateViewerPack(dest, full = TRUE)$valid
)
message("Automatic Builder export and Pack verified")
