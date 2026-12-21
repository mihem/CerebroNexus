## Ren et al. 2021 COVID-19 immune atlas (Cell 184:1895):
## 1,462,702 cells with clinical metadata and paired TCR/BCR immune repertoire.
##
## Pipeline:
##   source/  -> 5 official HCA/GEO downloads (.h5ad.tar.gz, annotations, clinical, TCR, BCR)
##   builder/ -> Unpacked official COVID19_ALL.h5ad + companion tables
##   viewer/  -> h5/ via CerebroNexus::convertH5adToCerebro() + clinical & TCR/BCR repertoire

.ren_file_specs <- function() {
  hca <- "https://service.azul.data.humancellatlas.org/repository/files/"
  list(
    archive = list(
      name = "COVID19_ALL.h5ad.tar.gz",
      url = paste0(
        hca,
        "aa382142-6181-4bb2-9301-7f841c6ee04a?catalog=dcp60&version=2023-01-12T15%3A44%3A29.577000Z"
      ),
      size = 14333004385,
      sha256 = "8245c63a86c40c582fdade5d74f9696c321e3247175bd7e0142d4dec1176dcbe"
    ),
    annotation = list(
      name = "GSE158055_cell_annotation.csv",
      url = paste0(
        hca,
        "89328322-365c-4d16-b66a-b8e45c49232b?catalog=dcp60&version=2023-01-12T15%3A44%3A29.289000Z"
      ),
      size = 70354925,
      sha256 = "05f224caa67d5c9085324d385224467569f0b2ed54b28f2be36558e4dc65c7eb"
    ),
    tcr = list(
      name = "GSE158055_covid19_tcr_vdjnt_pclone.tsv",
      url = paste0(
        hca,
        "76ed0e2f-a5a4-40da-9707-8b104abe8fd3?catalog=dcp60&version=2023-01-12T15%3A44%3A29.549000Z"
      ),
      size = 155752190,
      sha256 = "96b6eada775762a04edb3c9f80b426756f9c69d5946f3f0e5bb3e0a37938b68a"
    ),
    bcr = list(
      name = "GSE158055_covid19_bcr_vdjnt_pclone.tsv",
      url = paste0(
        hca,
        "c3581269-024c-4052-a14f-1d3cb44ad08c?catalog=dcp60&version=2023-01-12T15%3A44%3A29.478000Z"
      ),
      size = 204004592,
      sha256 = "53888ae11ad896c81fe0416dfab678f200c6bb39ab59c24f6f9c3163cf2b4dde"
    ),
    clinical = list(
      name = "GSE158055_sample_metadata.xlsx",
      url = "https://ftp.ncbi.nlm.nih.gov/geo/series/GSE158nnn/GSE158055/suppl/GSE158055_sample_metadata.xlsx",
      size = 49685,
      sha256 = "9442a762909f035ecc19f3d1e595b65fb914c7a3a0bc51eee444cf1dc4625b36"
    )
  )
}

download_ren <- function(data_dir = NULL, overwrite = FALSE) {
  src <- demo_source_dir("ren", data_dir)
  specs <- .ren_file_specs()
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

prepare_builder_ren <- function(data_dir = NULL, overwrite = FALSE) {
  builder_dir <- demo_builder_dir("ren", data_dir)
  out_h5ad <- file.path(builder_dir, "COVID19_ALL.h5ad")
  if (demo_stage_ready(out_h5ad, overwrite = overwrite)) {
    return(out_h5ad)
  }
  files <- download_ren(data_dir = data_dir)
  stage <- tempfile("ren-builder-", dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  unpacked_src <- file.path(dirname(files[["archive"]]), "COVID19_ALL.h5ad")
  if (file.exists(unpacked_src)) {
    message("Linking existing COVID19_ALL.h5ad -> builder/ ...")
    demo_place_file(unpacked_src, file.path(stage, "COVID19_ALL.h5ad"))
  } else {
    message("Extracting COVID19_ALL.h5ad -> builder/ ...")
    utils::untar(files[["archive"]], files = "COVID19_ALL.h5ad", exdir = stage)
  }
  if (!file.exists(file.path(stage, "COVID19_ALL.h5ad"))) {
    stop("Could not obtain COVID19_ALL.h5ad from Ren archive.", call. = FALSE)
  }
  for (nm in c("annotation", "tcr", "bcr", "clinical")) {
    demo_place_file(files[[nm]], file.path(stage, basename(files[[nm]])))
  }
  demo_publish_dir(stage, builder_dir, "Ren builder")
  out_h5ad
}

.ren_read_clinical <- function(path) {
  tbl <- as.data.frame(
    readxl::read_excel(path, sheet = 1L, skip = 20L, .name_repair = "minimal"),
    stringsAsFactors = FALSE
  )
  nms <- sub(
    "^characteristics:[[:space:]]*",
    "",
    names(tbl),
    ignore.case = TRUE
  )
  nms <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(nms)))
  names(tbl) <- make.unique(nms, sep = "_")
  tbl <- tbl[grepl("^GSM[0-9]+$", tbl$geo_accession), , drop = FALSE]
  data.frame(
    sample = as.character(tbl$sample_name),
    geo_accession = as.character(tbl$geo_accession),
    patient = as.character(tbl$patients),
    bcr_sequenced = as.character(tbl$bcr_single_cell_sequencing),
    tcr_sequenced = as.character(tbl$tcr_single_cell_sequencing),
    dataset = as.character(tbl$datasets),
    age = as.character(tbl$age),
    sex = as.character(tbl$sex),
    tissue = as.character(tbl$sample_type),
    severity = as.character(tbl$covid_19_severity),
    stage = as.character(tbl$sample_time),
    days_after_symptom_onset = as.character(
      tbl$sampling_day_days_after_symptom_onset
    ),
    sars_cov_2 = as.character(tbl$sars_cov_2),
    outcome = as.character(tbl$outcome),
    comorbidities = as.character(tbl$comorbidities),
    stringsAsFactors = FALSE
  )
}

.ren_paste_genes <- function(...) {
  vals <- lapply(list(...), function(v) {
    v <- as.character(v)
    v[is.na(v)] <- ""
    v
  })
  out <- do.call(paste, c(vals, list(sep = ".")))
  gsub("^[.]|[.]$", "", gsub("[.]+", ".", out))
}

.ren_chain_pair <- function(a, b) {
  a <- as.character(a)
  b <- as.character(b)
  a[is.na(a)] <- ""
  b[is.na(b)] <- ""
  sub("_$", "", sub("^_", "", paste(a, b, sep = "_")))
}

.ren_build_repertoire <- function(tcr_path, bcr_path) {
  read_tsv <- function(path, cols) {
    as.data.frame(data.table::fread(
      path,
      select = cols,
      colClasses = "character",
      na.strings = c("", "None"),
      showProgress = FALSE
    ))
  }
  tcr_raw <- read_tsv(
    tcr_path,
    c(
      "cellBarcode",
      "sampleID",
      "TCRA_cgene",
      "TCRA_vgene",
      "TCRA_dgene",
      "TCRA_jgene",
      "TCRA_cdr3aa",
      "TCRA_cdr3nt",
      "TCRB_cgene",
      "TCRB_vgene",
      "TCRB_dgene",
      "TCRB_jgene",
      "TCRB_cdr3aa",
      "TCRB_cdr3nt"
    )
  )
  bcr_raw <- read_tsv(
    bcr_path,
    c(
      "cellBarcode",
      "sampleID",
      "BCRH_cgene",
      "BCRH_vgene",
      "BCRH_dgene",
      "BCRH_jgene",
      "BCRH_cdr3aa",
      "BCRH_cdr3nt",
      "BCRL/K_cgene",
      "BCRL/K_vgene",
      "BCRL/K_dgene",
      "BCRL/K_jgene",
      "BCRL/K_cdr3aa",
      "BCRL/K_cdr3nt"
    )
  )
  fmt <- function(df, receptor) {
    if (receptor == "TCR") {
      ga <- .ren_paste_genes(
        df$TCRA_vgene,
        df$TCRA_dgene,
        df$TCRA_jgene,
        df$TCRA_cgene
      )
      gb <- .ren_paste_genes(
        df$TCRB_vgene,
        df$TCRB_dgene,
        df$TCRB_jgene,
        df$TCRB_cgene
      )
      nta <- df$TCRA_cdr3nt
      ntb <- df$TCRB_cdr3nt
      aaa <- df$TCRA_cdr3aa
      aab <- df$TCRB_cdr3aa
    } else {
      ga <- .ren_paste_genes(
        df$BCRH_vgene,
        df$BCRH_dgene,
        df$BCRH_jgene,
        df$BCRH_cgene
      )
      gb <- .ren_paste_genes(
        df[["BCRL/K_vgene"]],
        df[["BCRL/K_dgene"]],
        df[["BCRL/K_jgene"]],
        df[["BCRL/K_cgene"]]
      )
      nta <- df$BCRH_cdr3nt
      ntb <- df[["BCRL/K_cdr3nt"]]
      aaa <- df$BCRH_cdr3aa
      aab <- df[["BCRL/K_cdr3aa"]]
    }
    cg <- .ren_chain_pair(ga, gb)
    cn <- .ren_chain_pair(nta, ntb)
    ca <- .ren_chain_pair(aaa, aab)
    data.frame(
      barcode = as.character(df$cellBarcode),
      CTgene = cg,
      CTnt = cn,
      CTaa = ca,
      CTstrict = paste(cg, cn, sep = ";"),
      sample = as.character(df$sampleID),
      stringsAsFactors = FALSE
    )
  }
  combined <- rbind(fmt(tcr_raw, "TCR"), fmt(bcr_raw, "BCR"))
  split(combined, combined$sample)
}

## Counts and detected genes per cell of a CSR matrix (cells in rows) of an
## h5ad, read in slices of about `block` values: the Ren counts hold 2.3
## billion of them.
.ren_cell_totals <- function(h5ad, group, block = 2^26) {
  ptr <- as.numeric(rhdf5::h5read(
    h5ad,
    paste0(group, "/indptr"),
    bit64conversion = "double"
  ))
  n <- length(ptr) - 1L
  totals <- numeric(n)
  first <- 1L
  while (first <= n) {
    ## The last cell whose values still fit in this slice (at least one)
    last <- max(first, findInterval(ptr[[first]] + block, ptr) - 1L)
    last <- min(last, n)
    count <- ptr[[last + 1L]] - ptr[[first]]
    if (count > 0) {
      values <- as.vector(rhdf5::h5read(
        h5ad,
        paste0(group, "/data"),
        start = ptr[[first]] + 1,
        count = count
      ))
      running <- c(0, cumsum(as.double(values)))
      ends <- ptr[first:(last + 1L)] - ptr[[first]] + 1
      totals[first:last] <- diff(running[ends])
    }
    first <- last + 1L
  }
  list(totals = totals, genes = as.integer(diff(ptr)))
}

prepare_viewer_ren <- function(
  data_dir = NULL,
  backend = "h5",
  overwrite = FALSE
) {
  demo_check_backend(backend, "h5", "Ren COVID-19 atlas")
  viewer_dir <- demo_viewer_dir("ren", backend, data_dir)
  crb <- file.path(viewer_dir, "cerebro_COVID19_ALL.crb")
  h5 <- file.path(viewer_dir, "cerebro_COVID19_ALL.h5")
  if (demo_stage_ready(c(crb, h5), overwrite = overwrite)) {
    return(crb)
  }
  demo_require_packages(
    c("data.table", "readxl", "rhdf5", "qs2"),
    "Ren COVID-19"
  )
  h5ad <- prepare_builder_ren(data_dir = data_dir, overwrite = FALSE)
  bdir <- dirname(h5ad)
  stage <- tempfile("ren-viewer-", dirname(viewer_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message(
    "Converting Ren builder h5ad -> viewer/h5 (streaming 2.3B non-zero values)..."
  )
  sce <- CerebroNexus::readH5adAsSCE(h5ad, verbose = TRUE, .stream_x = TRUE)
  x_stream <- sce@metadata$.h5ad_x_stream
  sce@metadata$.h5ad_x_stream <- NULL
  ## X holds normalised values; the counts per cell come from raw/X
  qc <- .ren_cell_totals(h5ad, "raw/X")
  groups <- c(
    sample = "sampleID",
    major_type = "majorType",
    cell_type = "celltype"
  )
  meta <- SummarizedExperiment::colData(sce)[, unname(groups)]
  names(meta) <- names(groups)
  SummarizedExperiment::colData(sce) <- meta
  SummarizedExperiment::colData(sce)$nGene <- qc$genes
  SummarizedExperiment::colData(sce)$nUMI <- qc$totals
  out_crb <- CerebroNexus::convertSCEToCerebro(
    sce_file = sce,
    result_dir = stage,
    viewer_binary = "never",
    assay = "X",
    groups = names(groups),
    projections = "TSNE",
    main_group = "major_type",
    max_group_levels = 300L,
    nUMI = "nUMI",
    nGene = "nGene",
    experiment_name = "Ren et al. COVID-19 immune atlas (1.46M)",
    organism = "Homo sapiens",
    expression_matrix_mode = "h5",
    add_most_expressed_genes = FALSE,
    verbose = TRUE,
    .source_name = h5ad,
    .x_stream = x_stream
  )

  ## Enrich with clinical metadata and paired TCR/BCR immune repertoire
  ann_file <- file.path(bdir, "GSE158055_cell_annotation.csv")
  clin_file <- file.path(bdir, "GSE158055_sample_metadata.xlsx")
  tcr_file <- file.path(bdir, "GSE158055_covid19_tcr_vdjnt_pclone.tsv")
  bcr_file <- file.path(bdir, "GSE158055_covid19_bcr_vdjnt_pclone.tsv")
  obj <- CerebroNexus::readCerebro(out_crb)
  if (all(file.exists(c(ann_file, clin_file, tcr_file, bcr_file)))) {
    clin <- .ren_read_clinical(clin_file)
    idx <- match(as.character(obj$meta_data$sample), clin$sample)
    for (col in setdiff(names(clin), "sample")) {
      obj$meta_data[[col]] <- factor(clin[[col]][idx])
      obj$addGroup(col, levels(obj$meta_data[[col]]))
    }
    rep_list <- .ren_build_repertoire(tcr_file, bcr_file)
    obj$addImmuneRepertoire(rep_list)
  }

  demo_finish_viewer(out_crb, "ren", obj, input = h5ad)
  demo_publish_dir(stage, viewer_dir, "Ren viewer")
  file.path(viewer_dir, basename(out_crb))
}
