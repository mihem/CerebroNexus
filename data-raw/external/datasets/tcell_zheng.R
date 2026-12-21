## Pan-cancer T-cell atlas (Zheng et al., Science 374:abe6474, 2021):
## 397,810 T cells across 316 patients and 21 cancer types, with TCR repertoire
## and published CD8 exhaustion pseudotime.
##
## Pipeline:
##   source/  -> 3 Zenodo tar.gz archives (expression, metaInfo, tcr)
##   builder/ -> tcell_zheng.h5ad (merged matrix, metadata, Harmony UMAP) + TCR/pseudotime
##   viewer/  -> h5/ via CerebroNexus::convertH5adToCerebro() + TCR & trajectory

.tcell_base_url <- "https://zenodo.org/api/records/5461803/files/"

.tcell_file_specs <- function() {
  list(
    expression = list(
      name = "data.expression.tar.gz",
      url = paste0(.tcell_base_url, "data.expression.tar.gz/content"),
      size = 14004090334,
      md5 = "e4abd31e6a8dfe8b9b33b6f22b264b3f"
    ),
    metainfo = list(
      name = "data.metaInfo.tar.gz",
      url = paste0(.tcell_base_url, "data.metaInfo.tar.gz/content"),
      size = 60547827,
      md5 = "be18bdf0f2a6ac7cd54d8d7ce64dc2a8"
    ),
    tcr = list(
      name = "data.tcr.tar.gz",
      url = paste0(.tcell_base_url, "data.tcr.tar.gz/content"),
      size = 16783417,
      md5 = "63b1633d6d7558ef0ec04503f9a39060"
    )
  )
}

download_tcell <- function(data_dir = NULL, overwrite = FALSE) {
  src <- demo_source_dir("tcell", data_dir)
  specs <- .tcell_file_specs()
  paths <- vapply(
    names(specs),
    function(nm) {
      demo_download_file(
        specs[[nm]],
        file.path(src, specs[[nm]]$name),
        overwrite = overwrite
      )
    },
    character(1)
  )
  invisible(paths)
}

.tcell_untar <- function(archive, members, exdir, wildcards = FALSE) {
  dir.create(exdir, recursive = TRUE, showWarnings = FALSE)
  tar <- Sys.which("tar")
  if (!nzchar(tar)) {
    stop("T-cell preparation requires `tar`.", call. = FALSE)
  }
  ver <- tryCatch(
    paste(
      system2(tar, "--version", stdout = TRUE, stderr = TRUE),
      collapse = " "
    ),
    error = function(e) ""
  )
  use_wildcards_flag <- isTRUE(wildcards) &&
    !grepl("bsdtar", ver, ignore.case = TRUE) &&
    !identical(.Platform$OS.type, "windows")
  status <- system2(
    tar,
    c(
      "-xzf",
      shQuote(archive),
      "-C",
      shQuote(exdir),
      if (use_wildcards_flag) "--wildcards",
      shQuote(members)
    )
  )
  if (!identical(status, 0L)) {
    stop("Could not extract ", basename(archive), ".", call. = FALSE)
  }
  invisible(exdir)
}

.tcell_extract_matrix <- function(rds_file) {
  obj <- readRDS(rds_file)
  if (inherits(obj, "SingleCellExperiment")) {
    anames <- SummarizedExperiment::assayNames(obj)
    pick <- intersect(c("norm_exprs", "exprs", "logcounts", "counts"), anames)
    mat <- if (length(pick)) {
      SummarizedExperiment::assay(obj, pick[[1L]])
    } else {
      SummarizedExperiment::assay(obj, 1L)
    }
    cd <- SummarizedExperiment::colData(obj)
    if ("cellID.uniq" %in% names(cd)) {
      colnames(mat) <- as.character(cd$cellID.uniq)
    }
    rd <- SummarizedExperiment::rowData(obj)
    if ("geneSymbol" %in% names(rd)) {
      rownames(mat) <- as.character(rd$geneSymbol)
    }
  } else if (inherits(obj, "Seurat")) {
    mat <- SeuratObject::LayerData(obj, layer = "data")
  } else {
    mat <- obj
  }
  methods::as(mat, "dgCMatrix")
}

.tcell_merge_expression <- function(expr_files, target_cells, min_cells = 20L) {
  mats <- list()
  gene_counts <- integer(0)
  for (f in expr_files) {
    m <- .tcell_extract_matrix(f)
    keep <- intersect(colnames(m), target_cells)
    if (!length(keep)) {
      next
    }
    m <- m[, keep, drop = FALSE]
    nz <- Matrix::rowSums(m > 0)
    genes <- rownames(m)
    old <- intersect(genes, names(gene_counts))
    if (length(old)) {
      gene_counts[old] <- gene_counts[old] + nz[old]
    }
    new_g <- setdiff(genes, names(gene_counts))
    if (length(new_g)) {
      gene_counts <- c(gene_counts, nz[new_g])
    }
    mats[[length(mats) + 1L]] <- m
  }
  keep_genes <- sort(names(gene_counts)[gene_counts >= min_cells])
  aligned <- lapply(mats, function(m) {
    idx <- match(keep_genes, rownames(m))
    present <- which(!is.na(idx))
    sub_m <- m[idx[present], , drop = FALSE]
    sm <- Matrix::summary(sub_m)
    Matrix::sparseMatrix(
      i = present[sm$i],
      j = sm$j,
      x = sm$x,
      dims = c(length(keep_genes), ncol(m)),
      dimnames = list(keep_genes, colnames(m))
    )
  })
  merged <- do.call(cbind, aligned)
  merged[, intersect(target_cells, colnames(merged)), drop = FALSE]
}

.tcell_harmony_umap <- function(
  expr,
  dataset_batch,
  n_pcs = 30L,
  threads = max(
    1L,
    min(16L, parallel::detectCores(logical = FALSE)),
    na.rm = TRUE
  ),
  seed = 20211217L
) {
  demo_require_packages(c("irlba", "harmony", "uwot"), "T-cell")
  gene_var <- Matrix::rowMeans(expr^2) - Matrix::rowMeans(expr)^2
  top_genes <- order(gene_var, decreasing = TRUE)[seq_len(min(
    2000L,
    nrow(expr)
  ))]
  x <- Matrix::t(expr[top_genes, , drop = FALSE])
  mu <- Matrix::colMeans(x)
  sd <- sqrt(pmax(Matrix::colMeans(x^2) - mu^2, 1e-12))
  set.seed(seed)
  pca <- irlba::irlba(
    x,
    nv = min(n_pcs, min(dim(x)) - 1L),
    center = mu,
    scale = sd
  )
  scores <- pca$u %*% diag(pca$d, nrow = length(pca$d))
  harm <- harmony::RunHarmony(
    scores,
    meta_data = data.frame(batch = dataset_batch),
    vars_use = "batch",
    verbose = FALSE
  )
  umap <- uwot::umap(
    harm,
    n_neighbors = 15L,
    min_dist = 0.3,
    n_threads = threads,
    n_sgd_threads = threads,
    fast_sgd = TRUE,
    seed = seed
  )
  rownames(umap) <- colnames(expr)
  colnames(umap) <- c("umap_1", "umap_2")
  umap
}

prepare_builder_tcell <- function(data_dir = NULL, overwrite = FALSE) {
  builder_dir <- demo_builder_dir("tcell", data_dir)
  out_h5ad <- file.path(builder_dir, "tcell_zheng.h5ad")
  if (demo_stage_ready(out_h5ad, overwrite = overwrite)) {
    return(out_h5ad)
  }
  demo_require_packages(
    c(
      "data.table",
      "Matrix",
      "rhdf5",
      "SingleCellExperiment",
      "SummarizedExperiment"
    ),
    "T-cell"
  )
  files <- download_tcell(data_dir = data_dir)

  work <- tempfile("tcell-work-", dirname(builder_dir))
  dir.create(work, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  message("Extracting T-cell metadata, TCR and expression objects...")
  .tcell_untar(
    files[["metainfo"]],
    c(
      "data/metaInfo/panC.freq.all.meta.tb.rds",
      "data/metaInfo/CD8_Tex.dpt_pseudotime.txt.gz",
      "data/metaInfo/TableS1.clinicalInfo.P316.txt"
    ),
    work
  )
  .tcell_untar(
    files[["tcr"]],
    "data/tcr/byCell/tcr.zhangLab.comb.flt.rds",
    work
  )
  .tcell_untar(
    files[["expression"]],
    "data/expression/*/byDataset/*.rds",
    work,
    wildcards = TRUE
  )

  meta <- as.data.frame(readRDS(file.path(
    work,
    "data/metaInfo/panC.freq.all.meta.tb.rds"
  )))
  cell_id <- as.character(meta$cellID.uniq)
  keep_meta <- !is.na(cell_id) & !duplicated(cell_id)
  meta <- meta[keep_meta, , drop = FALSE]
  rownames(meta) <- meta$cellID.uniq

  expr_files <- sort(list.files(
    file.path(work, "data/expression"),
    pattern = "[.]rds$",
    recursive = TRUE,
    full.names = TRUE
  ))
  message("Merging ", length(expr_files), " T-cell expression objects...")
  expr <- .tcell_merge_expression(expr_files, rownames(meta))
  meta <- meta[colnames(expr), , drop = FALSE]

  obs <- .tcell_metadata(meta, file.path(work, "data/metaInfo"))
  obs$nGene <- as.integer(diff(expr@p))

  message("Computing Harmony UMAP for pan-cancer T-cell atlas...")
  umap <- .tcell_harmony_umap(expr, obs$dataset)

  stage <- tempfile("tcell-builder-", dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  demo_write_h5ad(
    path = file.path(stage, basename(out_h5ad)),
    x = expr,
    obs_index = colnames(expr),
    obs = obs,
    var_index = rownames(expr),
    obsm = list(X_umap = umap)
  )
  file.copy(
    file.path(work, "data/tcr/byCell/tcr.zhangLab.comb.flt.rds"),
    file.path(stage, "tcr.rds")
  )
  file.copy(
    file.path(work, "data/metaInfo/CD8_Tex.dpt_pseudotime.txt.gz"),
    file.path(stage, "cd8_pseudotime.txt.gz")
  )
  demo_publish_dir(stage, builder_dir, "T-cell builder")
  out_h5ad
}

## ---- TCR repertoire ----------------------------------------------------------

## The atlas's recombinant identifier is "V_junction_J" for Smart-seq2 cells
## and "V|D|J|C|junction" for 10x cells; the 10x layout is rewritten to the
## Smart-seq2 one.
.tcell_identifier <- function(identifier) {
  identifier <- sub(
    "^([^|]*)\\|[^|]*\\|([^|]*)\\|[^|]*\\|([^|]*)$",
    "\\1_\\3_\\2",
    as.character(identifier)
  )
  ## Any other layout would drop out of CTgene but stay raw in CTnt.
  unknown <- unique(identifier[grepl("|", identifier, fixed = TRUE)])
  if (length(unknown)) {
    stop(
      "The T-cell TCR table has ",
      length(unknown),
      " identifier(s) in an unknown layout (expected V_junction_J or ",
      "V|D|J|C|junction), e.g. ",
      paste(utils::head(unknown, 3L), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  identifier
}

## The first and last fields of a "V_junction_J" identifier are the V and J
## genes.
.tcell_gene_pair <- function(identifier) {
  fields <- strsplit(.tcell_identifier(identifier), "_", fixed = TRUE)
  vapply(
    fields,
    function(field) {
      if (length(field) < 2L) {
        return(NA_character_)
      }
      paste(field[[1L]], field[[length(field)]], sep = ".")
    },
    character(1)
  )
}

.tcell_join <- function(first, second) {
  first[is.na(first)] <- ""
  second[is.na(second)] <- ""
  sub("_$", "", sub("^_", "", paste(first, second, sep = "_")))
}

## The TCR table names a cell by `Cell_Name` within its `dataset.old`; the
## atlas's unique cell name is "<dataset.old>.<cellID>".
.tcell_tcr_cells <- function(tcr) {
  paste0(as.character(tcr$dataset.old), ".", as.character(tcr$Cell_Name))
}

## scRepertoire-style clone calls from the atlas's TCR table. Of the up to two
## alpha and two beta chains of a cell the first listed (A1, B1) is used; A2 or
## B2 stand in when the first lacks its identifier or a CDR3, and a chain with
## neither complete is left out. `CTnt` is the recombinant identifier
## (V, junction nucleotides, J) of both chains, its fields joined with ":"
## (the table has no CDR3 nucleotide column).
.tcell_repertoire <- function(tcr, cells) {
  required <- c(
    "CDR3.A1",
    "CDR3.A2",
    "CDR3.B1",
    "CDR3.B2",
    "Identifier.A1",
    "Identifier.A2",
    "Identifier.B1",
    "Identifier.B2"
  )
  missing <- setdiff(required, names(tcr))
  if (length(missing)) {
    stop(
      "The T-cell TCR table lacks: ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  ## 10x rows mark an absent chain with "-". Some Smart-seq2 CDR3 cells hold
  ## the assembler's message ("Couldn't find FGXG") instead of a sequence; such
  ## a chain has no CDR3. A call's identifier and CDR3 come from one chain.
  absent <- function(x) {
    x <- as.character(x)
    x[x %in% c("-", "")] <- NA_character_
    x
  }
  sequence <- function(x) {
    x <- absent(x)
    x[!grepl("^[A-Za-z*]+$", x)] <- NA_character_
    x
  }
  pick <- function(id1, aa1, id2, aa2) {
    complete1 <- !is.na(absent(id1)) & !is.na(sequence(aa1))
    complete2 <- !is.na(absent(id2)) & !is.na(sequence(aa2))
    id <- ifelse(
      complete1,
      as.character(id1),
      ifelse(complete2, as.character(id2), NA_character_)
    )
    aa <- ifelse(
      complete1,
      as.character(aa1),
      ifelse(complete2, as.character(aa2), NA_character_)
    )
    list(id = .tcell_identifier(id), aa = aa)
  }
  alpha <- pick(tcr$Identifier.A1, tcr$CDR3.A1, tcr$Identifier.A2, tcr$CDR3.A2)
  beta <- pick(tcr$Identifier.B1, tcr$CDR3.B1, tcr$Identifier.B2, tcr$CDR3.B2)
  gene <- .tcell_join(.tcell_gene_pair(alpha$id), .tcell_gene_pair(beta$id))
  ## "_" separates the two chains, so it cannot also separate the fields
  ## inside a chain's identifier.
  nt <- .tcell_join(gsub("_", ":", alpha$id), gsub("_", ":", beta$id))
  aa <- .tcell_join(alpha$aa, beta$aa)
  keep <- nzchar(nt) & nzchar(aa)
  data.frame(
    barcode = cells[keep],
    CTgene = gene[keep],
    CTnt = nt[keep],
    CTaa = aa[keep],
    CTstrict = paste(gene[keep], nt[keep], sep = ";"),
    stringsAsFactors = FALSE
  )
}

## One repertoire sample per patient and tissue ("patient (tissue)"), so the
## Viewer's Compare and Clone Sharing pages follow a patient's clones between
## tumour, adjacent normal tissue and blood, as the paper does. Calls of cells
## the CRB lacks are dropped; most cells must be found.
.tcell_repertoire_by_sample <- function(repertoire, meta) {
  row <- match(repertoire$barcode, as.character(meta$cell_barcode))
  found <- !is.na(row)
  if (mean(found) < 0.9) {
    stop(
      "Only ",
      sum(found),
      " of ",
      length(found),
      " T-cell TCR calls match a cell of the CRB.",
      call. = FALSE
    )
  }
  repertoire <- repertoire[found, , drop = FALSE]
  row <- row[found]
  if (anyDuplicated(repertoire$barcode)) {
    stop("The T-cell TCR table names a cell twice.", call. = FALSE)
  }
  label <- paste0(meta$patient[row], " (", meta$tissue[row], ")")
  repertoire <- split(
    repertoire,
    factor(label, levels = sort(unique(label), method = "radix")),
    drop = TRUE
  )
  lapply(repertoire, function(table) {
    rownames(table) <- NULL
    table
  })
}

prepare_viewer_tcell <- function(
  data_dir = NULL,
  backend = "h5",
  overwrite = FALSE
) {
  demo_check_backend(backend, "h5", "Zheng pan-cancer T-cell atlas")
  viewer_dir <- demo_viewer_dir("tcell", backend, data_dir)
  crb <- file.path(viewer_dir, "cerebro_tcell_zheng.crb")
  h5 <- file.path(viewer_dir, "cerebro_tcell_zheng.h5")
  if (demo_stage_ready(c(crb, h5), overwrite = overwrite)) {
    return(crb)
  }
  demo_require_packages(c("data.table", "qs2"), "T-cell")
  h5ad <- prepare_builder_tcell(data_dir = data_dir, overwrite = FALSE)
  bdir <- dirname(h5ad)
  stage <- tempfile("tcell-viewer-", dirname(viewer_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message("Converting T-cell builder h5ad -> viewer/h5 ...")
  out_crb <- CerebroNexus::convertH5adToCerebro(
    h5ad_file = h5ad,
    result_dir = stage,
    viewer_binary = "never",
    groups = c("meta_cluster", "lineage", "cancer_type", "tissue", "dataset"),
    main_group = "meta_cluster",
    experiment_name = "Pan-cancer T-cell atlas (Zheng et al. 2021, 398K)",
    organism = "Homo sapiens",
    expression_matrix_mode = "h5",
    verbose = TRUE
  )

  ## The TCR table the Builder stage keeps beside the h5ad
  tcr <- as.data.frame(readRDS(file.path(bdir, "tcr.rds")))
  obj <- CerebroNexus::readCerebro(out_crb)
  obj$addImmuneRepertoire(.tcell_repertoire_by_sample(
    .tcell_repertoire(tcr, .tcell_tcr_cells(tcr)),
    obj$meta_data
  ))

  # Earlier Builder inputs lack the mini-cluster and clinical columns.
  if (is.null(obj$meta_data$cd8_dpt)) {
    work <- tempfile("tcell-meta-", stage)
    .tcell_untar(
      file.path(demo_source_dir("tcell", data_dir), "data.metaInfo.tar.gz"),
      paste0(
        "data/metaInfo/",
        c(
          "panC.freq.all.meta.tb.rds",
          "CD8_Tex.dpt_pseudotime.txt.gz",
          "TableS1.clinicalInfo.P316.txt"
        )
      ),
      work
    )
    folder <- file.path(work, "data/metaInfo")
    meta <- readRDS(file.path(folder, "panC.freq.all.meta.tb.rds"))
    meta <- as.data.frame(meta)[
      match(obj$meta_data$cell_barcode, meta$cellID.uniq),
    ]
    extra <- .tcell_metadata(meta, folder)
    for (field in names(extra)) {
      obj$meta_data[[field]] <- extra[[field]]
    }
    unlink(work, recursive = TRUE)
  }
  for (field in c(
    "meta_cluster_coarse",
    "patient",
    "technology",
    "data_source",
    "tcr_status",
    "cell_cycle_phase",
    "gender",
    "clinical_stage"
  )) {
    obj$addGroup(field, sort(unique(as.character(obj$meta_data[[field]]))))
  }
  obj$addTrajectory(
    "published_pseudotime",
    "CD8_T_exhaustion_continuum",
    .tcell_trajectory(
      obj$meta_data,
      obj$getProjection(obj$availableProjections()[[1L]])
    )
  )
  demo_finish_viewer(out_crb, "tcell", obj, input = h5ad)
  demo_publish_dir(stage, viewer_dir, "T-cell viewer")
  file.path(viewer_dir, basename(out_crb))
}

.tcell_metadata <- function(meta, folder) {
  clinical <- data.table::fread(file.path(
    folder,
    "TableS1.clinicalInfo.P316.txt"
  ))
  clinical <- clinical[match(meta$patient.uid, clinical[["Patient ID"]]), ]
  dpt <- data.table::fread(file.path(folder, "CD8_Tex.dpt_pseudotime.txt.gz"))
  idx <- match(paste(meta$stype, meta$miniCluster), paste("CD8", dpt[[1L]]))
  idx[!meta$meta.cluster %in% dpt$meta.cluster] <- NA_integer_
  data.frame(
    dataset = factor(meta$dataset),
    cancer_type = factor(meta$cancerType),
    patient = factor(meta$patient.uid),
    tissue = factor(meta$loc),
    lineage = factor(meta$stype),
    meta_cluster = factor(meta$meta.cluster),
    meta_cluster_coarse = factor(meta$meta.cluster.coarse),
    technology = factor(meta$tech),
    data_source = factor(meta$dataSource),
    tcr_status = factor(meta$TCR),
    cell_cycle_phase = factor(meta$Phase),
    s_score = meta$S.Score,
    g2m_score = meta$G2M.Score,
    percent_mito = meta$percent.mito,
    cancer_name = factor(clinical$CancerType),
    gender = factor(clinical$Gender),
    clinical_stage = factor(clinical[["Clinical Stage"]]),
    age = factor(clinical$Age),
    cd8_dpt = dpt$dpt_pseudotime[idx],
    row.names = meta$cellID.uniq
  )
}

.tcell_trajectory <- function(meta, projection) {
  published <- meta$cd8_dpt
  on_path <- !is.na(published)
  cells <- as.character(meta$cell_barcode[on_path])
  state <- as.character(meta$meta_cluster[on_path])
  value <- rank(published[on_path], ties.method = "average") / sum(on_path)
  order_of_states <- names(sort(tapply(value, state, stats::median)))
  frame <- data.frame(
    DR_1 = projection[cells, 1L],
    DR_2 = projection[cells, 2L],
    pseudotime = unname(value),
    state = factor(state, levels = order_of_states),
    row.names = cells,
    stringsAsFactors = FALSE
  )
  ## The line joins the state centres in pseudotime order; it summarises the
  ## order of the published pseudotime, it is not a fitted tree.
  centre_1 <- tapply(frame$DR_1, frame$state, stats::median)[order_of_states]
  centre_2 <- tapply(frame$DR_2, frame$state, stats::median)[order_of_states]
  n <- length(order_of_states)
  edges <- data.frame(
    source = order_of_states[-n],
    target = order_of_states[-1L],
    weight = 1,
    source_dim_1 = unname(centre_1[-n]),
    source_dim_2 = unname(centre_2[-n]),
    target_dim_1 = unname(centre_1[-1L]),
    target_dim_2 = unname(centre_2[-1L]),
    stringsAsFactors = FALSE
  )
  list(
    meta = frame,
    edges = edges,
    provenance = list(
      type = "published_pseudotime",
      version = 1L,
      description = paste0(
        "CD8 T-cell continuum (naive, memory, effector memory, tissue-resident ",
        "memory, exhausted) with the diffusion pseudotime published by Zheng ",
        "et al. 2021. The value belongs to the mini-cluster and every CD8 cell ",
        "of it inherits it; it is shown as its rank scaled to (0, 1] (the ",
        "published value is the cell table column cd8_dpt). The coordinates ",
        "are the UMAP computed for this data set and the line joins the state ",
        "medians; it is not a fitted tree."
      )
    )
  )
}

## ---- object -------------------------------------------------------------------
