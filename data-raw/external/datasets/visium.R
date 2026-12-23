## Four real multi-section 10x Visium demos, each prepared in a distinct official
## ecosystem format so all Builder/CLI readers are exercised on real data:
##
##   dlpfc        12 sections -> AnnData (.h5ad) via scanpy.read_visium()
##   mouse_brain   4 sections -> SpatialData (.zip) via spatialdata_io.visium()
##   breast        2 sections -> SpatialExperiment (.rds) via VisiumIO::TENxVisiumList()
##   prostate      2 sections -> Seurat (.rds) via Seurat::Load10X_Spatial()
##
## Pipeline:
##   source/  -> Official 10x / HumanPilot Space Ranger files per section
##   builder/ -> Official format object above
##   viewer/  -> embedded/ (default) or h5/ via CerebroNexus::convert*ToCerebro()

## The folder of this script, noted while it is sourced: run-demo.R can be
## started from any folder.
.visium_script_dir <- local({
  files <- Filter(is.character, lapply(sys.frames(), `[[`, "ofile"))
  if (length(files)) {
    dirname(normalizePath(files[[length(files)]], winslash = "/"))
  } else {
    file.path("data-raw", "external", "datasets")
  }
})

.visium_10x_base <- "https://cf.10xgenomics.com/samples/spatial-exp"
.visium_dlpfc_s3 <- "https://spatial-dlpfc.s3.us-east-2.amazonaws.com"
.visium_dlpfc_gh <- paste0(
  "https://raw.githubusercontent.com/LieberInstitute/HumanPilot/",
  "044446d6bd8fc154aa74f7be62ec67effb1ec376/10X"
)

.visium_datasets <- function() {
  tenx <- function(section, release, sample, matrix_size, spatial_size, ...) {
    data.frame(
      section = section,
      release = release,
      sample = sample,
      matrix_size = matrix_size,
      spatial_size = spatial_size,
      ...,
      stringsAsFactors = FALSE
    )
  }
  list(
    dlpfc = list(
      label = "Human DLPFC (12 Visium sections)",
      species = "Homo sapiens",
      format = "h5ad",
      builder_file = "dlpfc_anndata.h5ad",
      groups = c("layer", "leiden", "donor", "library_id"),
      main_group = "layer",
      sections = data.frame(
        section = paste0(
          rep(c("Br5292", "Br5595", "Br8100"), each = 4L),
          "_",
          c(151507:151510, 151669:151672, 151673:151676)
        ),
        sample = as.character(c(151507:151510, 151669:151672, 151673:151676)),
        donor = rep(c("Br5292", "Br5595", "Br8100"), each = 4L),
        matrix_size = c(
          10239582,
          9253574,
          11518800,
          10794504,
          11041430,
          10043925,
          12476058,
          11704470,
          12887164,
          15416986,
          10881953,
          11127959
        ),
        image_size = c(
          6718558,
          6773366,
          7405299,
          7415609,
          5639012,
          5585969,
          6117698,
          6120831,
          6148725,
          5825181,
          5827286,
          5690646
        ),
        positions_size = c(
          186265,
          186319,
          186375,
          186399,
          186818,
          186856,
          186921,
          186985,
          186583,
          186575,
          186612,
          186592
        ),
        scalefactors_size = c(
          163,
          163,
          162,
          162,
          163,
          163,
          162,
          160,
          162,
          162,
          163,
          161
        ),
        matrix_md5 = c(
          "2e6fc8a20a75c527bc4b0432712d6d9b",
          "b3b8b75851e29564303485ff7b523826",
          "fc4d857e07bca429442c68d9c6b8e7cd",
          "0f94f7fa5c50932f8ed9f653fd53b401",
          "ec82054132e340b43c33f12df7004a51",
          "8ed6d0e7a49003119934dfea3fd63c6a",
          "3e236f9ee65b74ff4c4e6f9afeafbeb1",
          "a560695939bb3ad2785640cb8f40aaed",
          "0ba89021d9c9fa03eed3b814e6c99a16",
          "779c5e1414268a6fb1037cc3587cd3e1",
          "2e08d7777b104538a8ecbbe939a858af",
          "9419abdf5f81bbcade16946e9fb8ca0f"
        ),
        image_md5 = c(
          "7e13813696c132561641261e0a716a2b",
          "e771a2637b1f3ad3e881680e906ebed4",
          "298bff98dab100af27091cf9d39c54f5",
          "b93b0f5c165fb832776d284d5c9dafc5",
          "2bda00917d8be3115ae21ab383f69cf9",
          "44c26bad83bb93961ce8fbd75a0aa243",
          "4d7063b8da500a3e87632eb9479c61ee",
          "ffb83289e9c3acdd20681988142cb029",
          "ba57d74ead373da1ad2e88a8ddeac594",
          "42967e0e30b2d76087cd5110d8a0a297",
          "fe493c94373b2af7a2215f6e1034285c",
          "3beb12577e28743b1f201df4fbd199d5"
        ),
        positions_md5 = c(
          "4ba80c8030a4aceb33a2377f0ee06a9c",
          "017d774a29a6fe4f044e8c1d614e6430",
          "d7c14fac347724efb30030d7a188c7fd",
          "41c61d7b552fad9597cc8e5428f1693e",
          "080f71fc8c3c242072c7a3039d3556cd",
          "6d518af3d6e15455d051b5686ea11c79",
          "039f6903f1e4c56602c622c6c63401ed",
          "a7e61d3c9ff3d932bdc80cf1d4cd10d5",
          "ebdbef1acb06109f9137821c6ebc45ba",
          "1884dcb3bc2ae6409e8d5b3f64021dcb",
          "da015973f283401695be820a084ad375",
          "8c44f3f6a470ae162a2fe872005bc68d"
        ),
        scalefactors_md5 = c(
          "ab627270b98e8c9a36ff4c1fd74a1e2b",
          "a582a51f1904d9ffc33a0dcb09025184",
          "33987263b259e2be1131d09e6c3333ed",
          "786661f8719104ff8cd564f869498341",
          "4c75acba6042a294abbdbd72f8623326",
          "7f75c3aac064af0f3c82f60b013e0a70",
          "0c267efc7e0ed1f3837646af20bc0dd6",
          "81845d85a4a371929e2e26132b086571",
          "56419f32df2b4b0ca51677e784cdfcd3",
          "ade478677745487f0030a616bfbd9495",
          "6764c1eb666869f4fb1fa581776c6083",
          "6e4879fe5d3a431b656c017ffd721cf7"
        ),
        stringsAsFactors = FALSE
      ),
      layers = list(size = 1372541, md5 = "f11febc4e8989f2634a4b82b83a29f6c")
    ),
    mouse_brain = list(
      label = "Mouse brain sagittal (4 Visium sections)",
      species = "Mus musculus",
      format = "spatialdata",
      builder_file = "mouse_brain_spatialdata.zip",
      groups = c("leiden", "brain_region", "section"),
      main_group = "leiden",
      sections = tenx(
        section = c("Anterior_1", "Anterior_2", "Posterior_1", "Posterior_2"),
        release = "1.1.0",
        sample = c(
          "V1_Mouse_Brain_Sagittal_Anterior",
          "V1_Mouse_Brain_Sagittal_Anterior_Section_2",
          "V1_Mouse_Brain_Sagittal_Posterior",
          "V1_Mouse_Brain_Sagittal_Posterior_Section_2"
        ),
        matrix_size = c(20554697, 19297326, 21068517, 19917713),
        spatial_size = c(9233573, 9419331, 9708526, 9710456),
        matrix_md5 = c(
          "23cb7418e5db2201fdb92a26998b59bf",
          "dff890199474a4a9fb0db96957a2e6da",
          "8fcc093f6d002fc4fe5c5ec156270f08",
          "e6d42c6b8a355d3277c4fa2fcc1c822a"
        ),
        spatial_md5 = c(
          "7debae42dc8e17721efe1ef65774dfb8",
          "73d403f4984d8a4e29149ff5fb34cc0a",
          "77260d120072eb3accdd8fa635fb32cf",
          "be394af190513120415a70748382aee8"
        ),
        region = c("anterior", "anterior", "posterior", "posterior")
      )
    ),
    breast = list(
      label = "Human breast cancer (2 Visium sections)",
      species = "Homo sapiens",
      format = "spe",
      builder_file = "breast_spe.rds",
      groups = c("cluster", "sample_id"),
      main_group = "cluster",
      sections = tenx(
        section = c("Block_A_1", "Block_A_2"),
        release = "1.1.0",
        sample = c(
          "V1_Breast_Cancer_Block_A_Section_1",
          "V1_Breast_Cancer_Block_A_Section_2"
        ),
        matrix_size = c(28201028, 28898028),
        spatial_size = c(9960960, 10345453),
        matrix_md5 = c(
          "646ccf04a0f809b6f371debe2205f849",
          "f58def4b63496e46f0d5f2290f1c18cf"
        ),
        spatial_md5 = c(
          "980c707b0379aab42f394457c538e618",
          "0cc9df2470ddb9c6b1454e7d8e472aca"
        )
      )
    ),
    prostate = list(
      label = "Human prostate (2 Visium sections)",
      species = "Homo sapiens",
      format = "seurat",
      builder_file = "prostate_seurat.rds",
      groups = c("seurat_clusters", "tissue", "section"),
      main_group = "seurat_clusters",
      sections = tenx(
        section = c("Adenocarcinoma", "Normal"),
        release = "1.3.0",
        sample = c(
          "Visium_FFPE_Human_Prostate_Cancer",
          "Visium_FFPE_Human_Normal_Prostate"
        ),
        matrix_size = c(23802346, 9306124),
        spatial_size = c(11359003, 12961070),
        matrix_md5 = c(
          "8641fae992c66d7e9e2a79fbc844fd1c",
          "f6663198638131e044e3a57a8269b417"
        ),
        spatial_md5 = c(
          "97ae5b34edf90e9ac5a343f8dbaf8416",
          "a251bcb4ef9337ad5242aef7f792ee56"
        ),
        tissue = c("adenocarcinoma", "normal")
      )
    )
  )
}

.visium_folder_id <- function(id) paste0("visium-", id)

download_visium <- function(
  id = c("dlpfc", "mouse_brain", "breast", "prostate"),
  data_dir = NULL,
  overwrite = FALSE
) {
  id <- match.arg(id)
  spec <- .visium_datasets()[[id]]
  src <- demo_source_dir(.visium_folder_id(id), data_dir)
  secs <- spec$sections

  if (identical(id, "dlpfc")) {
    for (i in seq_len(nrow(secs))) {
      s <- secs$sample[[i]]
      sdir <- file.path(src, s)
      demo_download_file(
        list(
          url = paste0(
            .visium_dlpfc_s3,
            "/images/",
            s,
            "_tissue_hires_image.png"
          ),
          size = secs$image_size[[i]],
          md5 = secs$image_md5[[i]]
        ),
        file.path(sdir, paste0(s, "_tissue_hires_image.png")),
        overwrite = overwrite
      )
      demo_download_file(
        list(
          url = paste0(
            .visium_dlpfc_s3,
            "/h5/",
            s,
            "_filtered_feature_bc_matrix.h5"
          ),
          size = secs$matrix_size[[i]],
          md5 = secs$matrix_md5[[i]]
        ),
        file.path(sdir, paste0(s, "_filtered_feature_bc_matrix.h5")),
        overwrite = overwrite
      )
      demo_download_file(
        list(
          url = paste0(.visium_dlpfc_gh, "/", s, "/tissue_positions_list.txt"),
          size = secs$positions_size[[i]],
          md5 = secs$positions_md5[[i]]
        ),
        file.path(sdir, "tissue_positions_list.txt"),
        overwrite = overwrite
      )
      demo_download_file(
        list(
          url = paste0(.visium_dlpfc_gh, "/", s, "/scalefactors_json.json"),
          size = secs$scalefactors_size[[i]],
          md5 = secs$scalefactors_md5[[i]]
        ),
        file.path(sdir, "scalefactors_json.json"),
        overwrite = overwrite
      )
    }
    demo_download_file(
      list(
        url = "https://raw.githubusercontent.com/LieberInstitute/HumanPilot/044446d6bd8fc154aa74f7be62ec67effb1ec376/10X/barcode_level_layer_map.tsv",
        size = spec$layers$size,
        md5 = spec$layers$md5
      ),
      file.path(src, "barcode_level_layer_map.tsv"),
      overwrite = overwrite
    )
  } else {
    for (i in seq_len(nrow(secs))) {
      s <- secs$sample[[i]]
      rel <- secs$release[[i]]
      sdir <- file.path(src, secs$section[[i]])
      base <- paste0(.visium_10x_base, "/", rel, "/", s, "/", s)
      demo_download_file(
        list(
          url = paste0(base, "_filtered_feature_bc_matrix.h5"),
          size = secs$matrix_size[[i]],
          md5 = secs$matrix_md5[[i]]
        ),
        file.path(sdir, paste0(s, "_filtered_feature_bc_matrix.h5")),
        overwrite = overwrite
      )
      demo_download_file(
        list(
          url = paste0(base, "_spatial.tar.gz"),
          size = secs$spatial_size[[i]],
          md5 = secs$spatial_md5[[i]]
        ),
        file.path(sdir, paste0(s, "_spatial.tar.gz")),
        overwrite = overwrite
      )
    }
  }
  invisible(src)
}

.visium_stage_outs <- function(id, src, work) {
  spec <- .visium_datasets()[[id]]
  secs <- spec$sections
  writeLines(secs$section, file.path(work, "sections.txt"))
  for (i in seq_len(nrow(secs))) {
    sec <- secs$section[[i]]
    s <- secs$sample[[i]]
    outs <- file.path(work, sec, "outs")
    dir.create(outs, recursive = TRUE, showWarnings = FALSE)
    if (identical(id, "dlpfc")) {
      sdir <- file.path(src, s)
      demo_place_file(
        file.path(sdir, paste0(s, "_filtered_feature_bc_matrix.h5")),
        file.path(outs, "filtered_feature_bc_matrix.h5")
      )
      dir.create(file.path(outs, "spatial"), showWarnings = FALSE)
      demo_place_file(
        file.path(sdir, paste0(s, "_tissue_hires_image.png")),
        file.path(outs, "spatial", "tissue_hires_image.png")
      )
      demo_place_file(
        file.path(sdir, "scalefactors_json.json"),
        file.path(outs, "spatial", "scalefactors_json.json")
      )
      demo_place_file(
        file.path(sdir, "tissue_positions_list.txt"),
        file.path(outs, "spatial", "tissue_positions_list.txt")
      )
    } else {
      sdir <- file.path(src, sec)
      demo_place_file(
        file.path(sdir, paste0(s, "_filtered_feature_bc_matrix.h5")),
        file.path(outs, "filtered_feature_bc_matrix.h5")
      )
      utils::untar(file.path(sdir, paste0(s, "_spatial.tar.gz")), exdir = outs)
    }
  }
  invisible(work)
}

.visium_build_seurat <- function(id, work, out_rds) {
  demo_require_packages(
    c("Seurat", "SeuratObject", "hdf5r"),
    paste("Visium", id)
  )
  spec <- .visium_datasets()[[id]]
  secs <- spec$sections
  objs <- lapply(seq_len(nrow(secs)), function(i) {
    sec <- secs$section[[i]]
    o <- Seurat::Load10X_Spatial(
      data.dir = file.path(work, sec, "outs"),
      filename = "filtered_feature_bc_matrix.h5",
      slice = sec
    )
    o$section <- factor(sec, levels = secs$section)
    if ("tissue" %in% names(secs)) {
      o$tissue <- factor(secs$tissue[[i]])
    }
    o
  })
  obj <- merge(objs[[1L]], objs[-1L], add.cell.ids = secs$section)
  obj <- SeuratObject::JoinLayers(obj)
  obj <- Seurat::NormalizeData(obj, verbose = FALSE)
  obj <- Seurat::FindVariableFeatures(obj, verbose = FALSE)
  obj <- Seurat::ScaleData(obj, verbose = FALSE)
  n_pcs <- min(30L, ncol(obj) - 1L)
  obj <- Seurat::RunPCA(obj, npcs = n_pcs, verbose = FALSE)
  obj <- Seurat::FindNeighbors(obj, dims = seq_len(n_pcs), verbose = FALSE)
  obj <- Seurat::FindClusters(obj, resolution = 0.6, verbose = FALSE)
  obj <- Seurat::RunUMAP(obj, dims = seq_len(n_pcs), verbose = FALSE)
  saveRDS(obj, out_rds)
}

.visium_build_spe <- function(id, work, out_rds) {
  demo_require_packages(
    c("VisiumIO", "SpatialExperiment", "scuttle", "scran", "scater", "hdf5r"),
    paste("Visium", id)
  )
  spec <- .visium_datasets()[[id]]
  secs <- spec$sections
  folders <- file.path(work, secs$section, "outs")
  spe <- VisiumIO::TENxVisiumList(
    sampleFolders = folders,
    sample_ids = secs$section,
    processing = "filtered",
    format = "h5",
    images = "hires"
  )
  spe <- BiocIO::import(spe)
  ## Materialise on-disk TENxMatrix counts into sparse dgCMatrix so the saved
  ## SpatialExperiment .rds is completely self-contained (no temp-dir paths).
  SummarizedExperiment::assay(spe, "counts") <- methods::as(
    SummarizedExperiment::assay(spe, "counts"),
    "dgCMatrix"
  )
  ## The pictures are read from the Space Ranger folders as file paths; load
  ## them into the object so the saved .rds does not point at a temp folder.
  pictures <- SpatialExperiment::imgData(spe)
  pictures$data <- lapply(pictures$data, function(image) {
    SpatialExperiment::SpatialImage(SpatialExperiment::imgRaster(image))
  })
  SpatialExperiment::imgData(spe) <- pictures
  colnames(spe) <- paste0(spe$sample_id, "_", colnames(spe))
  spe <- scuttle::logNormCounts(spe)
  dec <- scran::modelGeneVar(spe)
  hvg <- scran::getTopHVGs(dec, n = min(2000L, nrow(spe)))
  set.seed(42L)
  spe <- scater::runPCA(
    spe,
    subset_row = hvg,
    ncomponents = min(30L, ncol(spe) - 1L)
  )
  spe <- scater::runUMAP(spe, dimred = "PCA")
  g <- scran::buildSNNGraph(spe, use.dimred = "PCA")
  spe$cluster <- factor(igraph::cluster_louvain(g)$membership)
  saveRDS(spe, out_rds)
}

.visium_build_python <- function(id, kind, src, work, out_path) {
  py <- Sys.getenv("CEREBRO_PYTHON", Sys.which("python3"))
  if (!nzchar(py)) {
    py <- Sys.which("python")
  }
  if (!nzchar(py)) {
    stop(
      "Visium ",
      id,
      " is built with Python, but no `python3` or `python` was found on the PATH. ",
      "Install Python with scanpy, anndata, igraph, leidenalg, spatialdata-io, ",
      "or set CEREBRO_PYTHON to the Python to use.",
      call. = FALSE
    )
  }
  script <- normalizePath(
    file.path(.visium_script_dir, "visium_official_input.py"),
    winslash = "/",
    mustWork = TRUE
  )
  spec <- .visium_datasets()[[id]]
  secs <- spec$sections
  extra_csv <- file.path(work, "obs_extra.csv")
  rows <- lapply(seq_len(nrow(secs)), function(i) {
    sec <- secs$section[[i]]
    bc <- as.character(rhdf5::h5read(
      file.path(work, sec, "outs", "filtered_feature_bc_matrix.h5"),
      "matrix/barcodes"
    ))
    df <- data.frame(
      spot = paste0(sec, "_", bc),
      section = sec,
      stringsAsFactors = FALSE
    )
    if ("donor" %in% names(secs)) {
      df$donor <- secs$donor[[i]]
    }
    if ("region" %in% names(secs)) {
      df$brain_region <- secs$region[[i]]
    }
    df
  })
  extra_df <- do.call(rbind, rows)
  utils::write.csv(extra_df, extra_csv, row.names = FALSE)

  ## CEREBRO_PYTHON may be a command with arguments (wsl.exe -e ...) or a path,
  ## which can hold spaces
  py_parts <- if (file.exists(py)) py else strsplit(py, "[[:space:]]+")[[1L]]
  to_py_path <- function(p) {
    p <- normalizePath(p, winslash = "/", mustWork = FALSE)
    if (grepl("^wsl(\\.exe)?$", basename(py_parts[[1L]]), ignore.case = TRUE)) {
      p <- sub("^([A-Za-z]):/", "/mnt/\\L\\1/", p, perl = TRUE)
    }
    p
  }
  status <- system2(
    py_parts[[1L]],
    c(
      py_parts[-1L],
      shQuote(to_py_path(script)),
      kind,
      shQuote(to_py_path(work)),
      shQuote(to_py_path(extra_csv)),
      shQuote(to_py_path(out_path))
    )
  )
  if (!identical(status, 0L) || !file.exists(out_path)) {
    stop(
      "The Python step for Visium ",
      id,
      " failed (see the Python message above; a missing package is named there).",
      call. = FALSE
    )
  }
  invisible(out_path)
}

prepare_builder_visium <- function(
  id = c("dlpfc", "mouse_brain", "breast", "prostate"),
  data_dir = NULL,
  overwrite = FALSE
) {
  id <- match.arg(id)
  spec <- .visium_datasets()[[id]]
  builder_dir <- demo_builder_dir(.visium_folder_id(id), data_dir)
  out_file <- file.path(builder_dir, spec$builder_file)
  if (demo_stage_ready(out_file, overwrite = overwrite)) {
    return(out_file)
  }
  src <- download_visium(id, data_dir = data_dir)

  work <- tempfile(paste0("visium-", id, "-work-"), dirname(builder_dir))
  dir.create(work, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  .visium_stage_outs(id, src, work)

  stage <- tempfile(paste0("visium-", id, "-builder-"), dirname(builder_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  staged_out <- file.path(stage, spec$builder_file)

  message(
    "Building official ",
    spec$format,
    " Builder input for Visium ",
    id,
    "..."
  )
  switch(
    spec$format,
    seurat = .visium_build_seurat(id, work, staged_out),
    spe = .visium_build_spe(id, work, staged_out),
    h5ad = .visium_build_python(id, "h5ad", src, work, staged_out),
    spatialdata = .visium_build_python(id, "spatialdata", src, work, staged_out)
  )
  demo_publish_dir(stage, builder_dir, paste("Visium", id, "builder"))
  out_file
}

prepare_viewer_visium <- function(
  id = c("dlpfc", "mouse_brain", "breast", "prostate"),
  data_dir = NULL,
  backend = c("embedded", "h5"),
  overwrite = FALSE
) {
  id <- match.arg(id)
  backend <- demo_check_backend(
    match.arg(backend),
    c("embedded", "h5"),
    paste("Visium", id)
  )
  spec <- .visium_datasets()[[id]]
  viewer_dir <- demo_viewer_dir(.visium_folder_id(id), backend, data_dir)
  stem <- paste0("cerebro_", tools::file_path_sans_ext(spec$builder_file))
  crb <- file.path(viewer_dir, paste0(stem, ".crb"))
  expected <- if (identical(backend, "h5")) {
    c(crb, file.path(viewer_dir, paste0(stem, ".h5")))
  } else {
    crb
  }
  if (demo_stage_ready(expected, overwrite = overwrite)) {
    return(crb)
  }
  builder_file <- prepare_builder_visium(
    id,
    data_dir = data_dir,
    overwrite = FALSE
  )
  stage <- tempfile(paste0("visium-", id, "-viewer-"), dirname(viewer_dir))
  dir.create(stage, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  message(
    "Converting Visium ",
    id,
    " (",
    spec$format,
    ") -> viewer/",
    backend,
    " ..."
  )
  out_crb <- switch(
    spec$format,
    seurat = CerebroNexus::convertSeuratToCerebro(
      seurat_file = builder_file,
      result_dir = stage,
      viewer_binary = "never",
      assay = "Spatial",
      nUMI = "nCount_Spatial",
      nGene = "nFeature_Spatial",
      groups = spec$groups,
      experiment_name = spec$label,
      organism = spec$species,
      expression_matrix_mode = backend,
      verbose = TRUE
    ),
    spe = CerebroNexus::convertSCEToCerebro(
      sce_file = CerebroNexus:::.spatialExperimentAsSCE(readRDS(builder_file)),
      .source_name = builder_file,
      result_dir = stage,
      viewer_binary = "never",
      groups = spec$groups,
      main_group = spec$main_group,
      experiment_name = spec$label,
      organism = spec$species,
      expression_matrix_mode = backend,
      spatial_split_by = "library_id",
      verbose = TRUE
    ),
    h5ad = CerebroNexus::convertH5adToCerebro(
      h5ad_file = builder_file,
      result_dir = stage,
      viewer_binary = "never",
      groups = intersect(
        spec$groups,
        c("leiden", "donor", "library_id", "section")
      ),
      main_group = "leiden",
      experiment_name = spec$label,
      organism = spec$species,
      expression_matrix_mode = backend,
      spatial_split_by = "library_id",
      verbose = TRUE
    ),
    spatialdata = CerebroNexus::convertSpatialDataToCerebro(
      path = builder_file,
      result_dir = stage,
      viewer_binary = "never",
      groups = spec$groups,
      main_group = spec$main_group,
      experiment_name = spec$label,
      organism = spec$species,
      expression_matrix_mode = backend,
      spatial_split_by = "library_id",
      verbose = TRUE
    )
  )
  ## The reuse check above looks for this name
  if (!identical(basename(out_crb), basename(crb))) {
    stop(
      "Visium ",
      id,
      " wrote ",
      basename(out_crb),
      ", expected ",
      basename(crb),
      ".",
      call. = FALSE
    )
  }
  obj <- CerebroNexus::readCerebro(out_crb)
  meta <- obj$meta_data
  if (id == "dlpfc") {
    layers <- utils::read.delim(
      file.path(
        demo_source_dir(.visium_folder_id(id), data_dir),
        "barcode_level_layer_map.tsv"
      ),
      header = FALSE,
      col.names = c("barcode", "section", "layer")
    )
    key <- sub("^[^_]+_", "", meta$cell_barcode)
    label <- layers$layer[match(
      key,
      paste(layers$section, layers$barcode, sep = "_")
    )]
    label[is.na(label) | !nzchar(label)] <- "unlabelled"
    meta$layer <- factor(label)
  }
  meta$sample <- switch(
    id,
    dlpfc = meta$donor,
    mouse_brain = meta$brain_region,
    breast = meta$sample_id,
    meta$section
  )
  obj$meta_data <- meta
  if (id == "dlpfc") {
    obj$addGroup("layer", levels(meta$layer))
  }
  obj$addGroup("sample", sort(unique(as.character(meta$sample))))
  if (length(obj$projections) > 1L) {
    obj$projections$spatial <- NULL
  }
  demo_finish_viewer(out_crb, id, obj, input = builder_file)
  demo_publish_dir(stage, viewer_dir, paste("Visium", id, "viewer"))
  file.path(viewer_dir, basename(out_crb))
}
