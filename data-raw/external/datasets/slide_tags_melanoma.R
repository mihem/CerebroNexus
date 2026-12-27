## Russell et al. Fig. 4e. See ../attributions/slide_tags.md for the source contract.
.st_id <- "slide-tags-melanoma"
.st_beta <- "CASRASNEQFF"
.st_alpha <- "CAEWYNQGGKLIF"

.st_sources <- function() {
  scp <- "https://singlecell.broadinstitute.org/single_cell/api/v1/studies/SCP2176/clusters/HumanMelanomaMultiome_"
  list(
    rna = list(
      file = "HumanMelanoma_RNA.h5ad",
      size = 64131071,
      url = paste0(
        "https://raw.githubusercontent.com/cuhklinlab/MultiGATE/",
        "7e846af5c5f5cf6a8f318dd432b68fc0752030d3/docs/source/data_tutorial/slide_tags/HumanMelanoma_RNA.h5ad"
      ),
      sha256 = "022e029f94920181703d2bf5ab4101352a776a1ef5f2ddf874dbb6b3007fce69"
    ),
    tcr = list(
      file = "41586_2023_6837_MOESM12_ESM.csv",
      size = 59020,
      url = "https://pmc-oa-opendata.s3.amazonaws.com/PMC10764288.1/41586_2023_6837_MOESM12_ESM.csv",
      sha256 = "5925974c62f747ae03a7b2e3b7836a7f75f1e8a47cec5217ed94b5e2b874fad5"
    ),
    cluster = list(
      file = "cluster.json",
      url = paste0(scp, "cluster.csv"),
      sha256 = "68b4e44c29f1dab21b67c30c676b6e117b0498c71bd0781319d32ba70ccd021d"
    ),
    spatial = list(
      file = "spatial.json",
      url = paste0(scp, "spatial.csv"),
      sha256 = "3148f8d4eedcab39f7baac44710f43582472fe80deb351f5e7393fb06c493c1f"
    )
  )
}

download_slide_tags <- function(data_dir = NULL, overwrite = FALSE) {
  folder <- demo_source_dir(.st_id, data_dir)
  vapply(
    .st_sources(),
    function(spec) {
      path <- demo_download_file(spec, file.path(folder, spec$file), overwrite)
      stopifnot(demo_validate_file(path, spec, checksum = TRUE))
      path
    },
    character(1)
  )
}

.st_order <- function(expected, actual) {
  if (
    anyNA(expected) ||
      anyDuplicated(expected) ||
      anyNA(actual) ||
      anyDuplicated(actual) ||
      !setequal(expected, actual)
  ) {
    stop("Slide-tags barcode mismatch or duplicate.")
  }
  match(expected, actual)
}

.st_view <- function(path, cells) {
  x <- jsonlite::read_json(path, simplifyVector = TRUE)
  stopifnot(identical(x$subsample, "all"), x$numPoints == length(cells))
  z <- as.data.frame(x$data)
  z[.st_order(cells, z$cells), ]
}

.st_enrichment <- function(tcr) {
  test <- function(paired) {
    use <- !is.na(tcr$beta) & (!paired | !is.na(tcr$alpha))
    hit <- tcr$beta == .st_beta & (!paired | tcr$alpha == .st_alpha)
    counts <- table(
      factor(tcr$lobe[use], levels = c("Tumour 1", "Tumour 2")),
      factor(hit[use], levels = c(FALSE, TRUE))
    )
    ft <- fisher.test(counts)
    data.frame(
      target = if (paired) "Paired alpha + beta" else "Beta",
      n1 = sum(counts[1, ]),
      hit1 = counts[1, 2],
      n2 = sum(counts[2, ]),
      hit2 = counts[2, 2],
      odds_ratio = unname(ft$estimate),
      p_value = ft$p.value,
      row.names = NULL
    )
  }
  rbind(test(FALSE), test(TRUE))
}

.st_plot <- function(stage, xy, tcr, stats) {
  draw <- function() {
    on.exit(grDevices::dev.off())
    par(
      mfrow = c(1, 2),
      mar = c(3, 1, 4, 1),
      family = "sans",
      fg = "#202932",
      col.main = "#202932"
    )
    hit <- tcr$beta %in% .st_beta
    for (i in 1:2) {
      plot(xy, type = "n", asp = 1, axes = FALSE, ann = FALSE)
      if (i == 1) {
        points(
          xy,
          pch = 16,
          cex = .65,
          col = ifelse(tcr$lobe == "Tumour 1", "#D47C37", "#14847F")
        )
        mtext("CD8 T cells by compartment", 3, 1.9, font = 2, cex = 1.2)
        mtext(
          "1,020 nuclei   /   Supplementary Table 9",
          3,
          .45,
          col = "#536574",
          cex = .91
        )
        legend(
          "bottom",
          inset = -.13,
          xpd = NA,
          legend = c("Tumour 1", "Tumour 2"),
          col = c("#D47C37", "#14847F"),
          pch = 16,
          horiz = TRUE,
          bty = "n"
        )
      } else {
        points(xy, pch = 16, cex = .65, col = "#CBD0D6")
        points(xy[hit, , drop = FALSE], pch = 16, cex = .82, col = "#803C99")
        mtext(paste("TCR beta  / ", .st_beta), 3, 1.9, font = 2, cex = 1.2)
        mtext(
          sprintf(
            "%d nuclei   /   OR %.2f   /   P = %.2g",
            sum(hit),
            stats$odds_ratio[1],
            stats$p_value[1]
          ),
          3,
          .45,
          col = "#536574",
          cex = .91
        )
        mtext(
          with(
            stats[1, ],
            sprintf(
              "Tumour 1    %d/%d        Tumour 2    %d/%d",
              hit1,
              n1,
              hit2,
              n2
            )
          ),
          1,
          1.3,
          cex = .93
        )
      }
    }
  }
  grDevices::png(
    file.path(stage, "figure4e.png"),
    width = 10,
    height = 6,
    units = "in",
    res = 200,
    type = "cairo"
  )
  draw()
  grDevices::cairo_pdf(file.path(stage, "figure4e.pdf"), width = 10, height = 6)
  draw()
}

prepare_builder_slide_tags <- function(data_dir = NULL, overwrite = FALSE) {
  dest <- demo_builder_dir(.st_id, data_dir)
  path <- file.path(dest, "slide_tags_melanoma.h5ad")
  if (
    demo_stage_ready(
      c(
        path,
        file.path(
          dest,
          c("cd8.csv", "enrichment.csv", "figure4e.png", "figure4e.pdf")
        )
      ),
      overwrite
    )
  ) {
    return(path)
  }
  demo_require_packages(c("rhdf5", "jsonlite"), "Slide-tags")
  files <- download_slide_tags(data_dir)
  read <- function(key) as.vector(rhdf5::h5read(files[["rna"]], key))
  cells <- read("obs/_index")
  genes <- make.unique(read("var/_index"), sep = "-")
  demo_check_builder_names(cells, genes, "SCP2176")
  stopifnot(length(cells) == 2535L, length(genes) == 14807L, "GZMB" %in% genes)
  um <- .st_view(files[["cluster"]], cells)
  xy <- .st_view(files[["spatial"]], cells)
  spatial <- t(rhdf5::h5read(files[["rna"]], "obsm/spatial"))
  stopifnot(
    identical(um$annotations, xy$annotations),
    max(abs(spatial - cbind(xy$x, xy$y))) <= 0.000501
  )
  # Rotate the original coordinates by 180 degrees to match Fig. 4e.
  spatial <- -spatial
  cd8 <- xy$annotations == "T_CD8"
  tcr <- read.csv(files[["tcr"]], stringsAsFactors = FALSE)
  names(tcr)[1] <- "barcode"
  tcr <- tcr[.st_order(cells[cd8], tcr$barcode), ]
  tcr$lobe <- sub("^T_CD8_lobe_", "Tumour ", tcr$cell_type_2_lobe)
  stopifnot(nrow(tcr) == 1020L, all(tcr$lobe %in% c("Tumour 1", "Tumour 2")))
  stats <- .st_enrichment(tcr)
  index <- match(cells, tcr$barcode)
  alpha <- tcr$alpha[index]
  beta <- tcr$beta[index]
  target <- beta %in% .st_beta
  paired <- target & alpha %in% .st_alpha
  obs <- data.frame(
    cell_type = xy$annotations,
    compartment = ifelse(cd8, tcr$lobe[index], "Not annotated"),
    TRB = beta,
    TRA = alpha,
    beta_clone = ifelse(
      target,
      .st_beta,
      ifelse(cd8, "Other CD8", "Other nuclei")
    ),
    paired_clone = ifelse(
      paired,
      "Target pair",
      ifelse(cd8, "Other CD8", "Other nuclei")
    ),
    nUMI = read("obs/total_counts"),
    nGene = read("obs/n_genes_by_counts")
  )
  obs$beta_clone <- factor(obs$beta_clone)
  obs$paired_clone <- factor(obs$paired_clone)
  stage <- tempfile("slide-tags-builder-", dirname(dest))
  dir.create(stage, recursive = TRUE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  write.csv(tcr, file.path(stage, "cd8.csv"), row.names = FALSE)
  write.csv(stats, file.path(stage, "enrichment.csv"), row.names = FALSE)
  .st_plot(stage, spatial[cd8, , drop = FALSE], tcr, stats)
  demo_write_h5ad(
    file.path(stage, basename(path)),
    list(from = files[["rna"]], group = "X"),
    cells,
    obs,
    genes,
    obsm = list(X_umap = cbind(um$x, um$y), spatial = spatial),
    colors = list(
      beta_clone = setNames(
        c("#7A3294", "#A6A9AF", "#E6E7EA"),
        c(.st_beta, "Other CD8", "Other nuclei")
      ),
      paired_clone = c(
        "Target pair" = "#7A3294",
        "Other CD8" = "#A6A9AF",
        "Other nuclei" = "#E6E7EA"
      )
    )
  )
  demo_publish_dir(stage, dest, "Slide-tags builder")
  path
}

.st_presets <- function() {
  term <- function(field, value, kind = "meta", op = "==") {
    list(kind = kind, field = field, op = op, value = value)
  }
  preset <- function(name, terms) {
    list(name = name, rule = list(mode = "all", terms = terms))
  }
  cd8 <- list(term("cell_type", "T_CD8"))
  joint <- c(
    cd8,
    list(term("GZMB", "0", "gene", ">"), term("TOX", "0", "gene"))
  )
  beta <- list(term("TRB", .st_beta))
  list(
    preset("All CD8", cd8),
    preset("CD8 · GZMB > 0, TOX = 0", joint),
    preset("Tumour 2 · joint", c(joint, list(term("compartment", "Tumour 2")))),
    preset(.st_beta, beta),
    preset("Paired αβ", c(beta, list(term("TRA", .st_alpha))))
  )
}

prepare_viewer_slide_tags <- function(
  data_dir = NULL,
  backend = "h5",
  overwrite = FALSE
) {
  demo_check_backend(backend, "h5", "Slide-tags")
  dest <- demo_viewer_dir(.st_id, backend, data_dir)
  input <- prepare_builder_slide_tags(data_dir)
  path <- file.path(dest, "cerebro_slide_tags_melanoma.crb")
  if (demo_stage_ready(c(path, sub("[.]crb$", ".h5", path)), overwrite)) {
    existing <- CerebroNexus::readCerebro(path)
    if (
      identical(
        lapply(
          existing$getParameters()[["receptor_group_options"]],
          function(p) p$definition$chains
        ),
        list("TRB", c("TRA", "TRB"), "TRA")
      ) &&
        identical(
          existing$getParameters()[["linked_selections"]],
          .st_presets()
        )
    ) {
      return(path)
    }
  }
  stage <- tempfile("slide-tags-viewer-", dirname(dest))
  dir.create(stage, recursive = TRUE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  crb <- CerebroNexus::convertH5adToCerebro(
    h5ad_file = input,
    result_dir = stage,
    viewer_binary = "never",
    groups = c("cell_type", "compartment", "beta_clone", "paired_clone"),
    main_group = "cell_type",
    experiment_name = "Slide-tags melanoma (SCP2176)",
    nUMI = "nUMI",
    nGene = "nGene",
    organism = "Homo sapiens",
    expression_matrix_mode = backend
  )
  obj <- CerebroNexus::readCerebro(crb)
  cd8 <- read.csv(file.path(dirname(input), "cd8.csv"))
  stopifnot(
    length(obj$spatial) == 1L,
    all(cd8$barcode %in% obj$meta_data$cell_barcode)
  )
  # These are beta amino-acid calls, not V/J assignments or paired CTgene calls.
  cells <- obj$getMetaData()
  plans <- obj$getParameters()[["receptor_group_options"]]
  stopifnot(
    identical(
      vapply(plans, function(p) p$denominator, integer(1)),
      c(761L, 358L, 419L)
    ),
    sum(cells$receptor_group %in% .st_beta) == 83L
  )
  obj$addParameters("linked_selections", .st_presets())
  obj$addExtraTable("Figure 4e enrichment", .st_enrichment(cd8))
  demo_finish_viewer(crb, .st_id, obj, input)
  demo_publish_dir(stage, dest, "Slide-tags viewer")
  file.path(dest, basename(crb))
}
