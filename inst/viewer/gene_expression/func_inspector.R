##----------------------------------------------------------------------------##
## Expression inspector: summaries of one gene over the cells shown. Pure
## functions; the reactives in obj_inspector.R feed them.
##----------------------------------------------------------------------------##

## At most `cap` cells, taken at an even stride so the same cells give the
## same sample (first and last cell always kept).
inspectorSampleCells <- function(cells, cap = 20000L) {
  n <- length(cells)
  if (n <= cap) {
    return(list(cells = cells, sampled = FALSE, n_total = n))
  }
  index <- unique(as.integer(round(seq(1, n, length.out = cap))))
  list(cells = cells[index], sampled = TRUE, n_total = n)
}

inspectorIntensity <- function(values) {
  values <- values[!is.na(values)]
  n <- length(values)
  if (!n) {
    return(NULL)
  }
  n_pos <- sum(values > 0)
  list(
    min = min(values),
    median = stats::median(values),
    max = max(values),
    n_pos = as.integer(n_pos),
    n = as.integer(n),
    pct_pos = 100 * n_pos / n
  )
}

## One row per level with cells: n, mean, % > 0 and quartiles; highest mean
## first. Levels past `max_levels` are dropped and counted in attr "more".
inspectorByGroup <- function(values, groups, max_levels = 12L) {
  keep <- !is.na(values) & !is.na(groups)
  values <- values[keep]
  groups <- as.character(groups[keep])
  empty <- data.frame(
    level = character(),
    n = integer(),
    mean = numeric(),
    pct_pos = numeric(),
    q1 = numeric(),
    median = numeric(),
    q3 = numeric(),
    stringsAsFactors = FALSE
  )
  if (!length(values)) {
    attr(empty, "more") <- 0L
    return(empty)
  }
  split_values <- split(values, groups)
  rows <- lapply(names(split_values), function(level) {
    v <- split_values[[level]]
    q <- stats::quantile(v, c(0.25, 0.5, 0.75), names = FALSE)
    data.frame(
      level = level,
      n = length(v),
      mean = mean(v),
      pct_pos = 100 * mean(v > 0),
      q1 = q[[1L]],
      median = q[[2L]],
      q3 = q[[3L]],
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out <- out[order(-out$mean), , drop = FALSE]
  rownames(out) <- NULL
  more <- max(0L, nrow(out) - as.integer(max_levels))
  if (more > 0L) {
    out <- out[seq_len(max_levels), , drop = FALSE]
  }
  attr(out, "more") <- as.integer(more)
  out
}

## Kruskal-Wallis p-value across the levels with at least three cells; NA
## with fewer than two such levels or when the test is undefined.
inspectorKruskal <- function(values, groups) {
  keep <- !is.na(values) & !is.na(groups)
  values <- values[keep]
  groups <- as.character(groups[keep])
  sizes <- table(groups)
  levels <- names(sizes)[sizes >= 3L]
  if (length(levels) < 2L) {
    return(NA_real_)
  }
  use <- groups %in% levels
  p <- tryCatch(
    suppressWarnings(
      stats::kruskal.test(values[use], factor(groups[use]))$p.value
    ),
    error = function(e) NA_real_
  )
  if (length(p) != 1L || !is.finite(p)) NA_real_ else p
}

## Column names of a marker table, as the Marker genes overview reads them
## (markerOverviewColumns() in marker_genes/server.R); the group is the first
## column when it is none of the others. NULL without a gene, fold-change or
## adjusted p-value column.
inspectorMarkerColumns <- function(df, grouping = NULL) {
  if (!is.data.frame(df)) {
    return(NULL)
  }
  pick <- function(candidates) {
    hit <- candidates[candidates %in% colnames(df)]
    if (length(hit)) hit[[1L]] else NULL
  }
  columns <- list(
    gene = pick(c("gene", "genes", "feature", "gene_name", "symbol")),
    group = NULL,
    logfc = pick(c(
      "avg_log2FC",
      "avg_logFC",
      "log2FC",
      "logFC",
      "log2FoldChange"
    )),
    padj = pick(c("p_val_adj", "padj", "FDR", "adj.P.Val", "qval")),
    pct1 = pick(c("pct.1", "pct_1")),
    pct2 = pick(c("pct.2", "pct_2"))
  )
  if (
    is.null(columns$gene) ||
      is.null(columns$logfc) ||
      is.null(columns$padj) ||
      !is.numeric(df[[columns$logfc]]) ||
      !is.numeric(df[[columns$padj]])
  ) {
    return(NULL)
  }
  taken <- unlist(columns, use.names = FALSE)
  others <- setdiff(colnames(df), taken)
  group <- if (length(grouping) == 1L && grouping %in% others) {
    grouping
  } else {
    labels <- others[!vapply(df[others], is.numeric, logical(1))]
    if (length(labels)) labels[[1L]]
  }
  columns["group"] <- list(group)
  columns
}

## The most significant row (smallest adjusted p) for `gene` across a named
## list of marker tables (names: their groupings), pct1/pct2 in percent. NULL
## when no table has it.
inspectorMarkerHit <- function(results_list, gene, method = NA_character_) {
  hits <- list()
  for (grouping in names(results_list)) {
    df <- results_list[[grouping]]
    columns <- inspectorMarkerColumns(df, grouping)
    if (is.null(columns)) {
      next
    }
    rows <- which(as.character(df[[columns$gene]]) == gene)
    if (!length(rows)) {
      next
    }
    column <- function(name) {
      if (is.null(columns[[name]])) {
        rep(NA_real_, length(rows))
      } else {
        suppressWarnings(as.numeric(df[[columns[[name]]]][rows]))
      }
    }
    ## pct columns hold fractions (Seurat) or percentages: a column whose
    ## largest value is above 1 is taken as percentages already.
    percent <- function(name) {
      values <- column(name)
      if (is.null(columns[[name]])) {
        return(values)
      }
      all_values <- suppressWarnings(as.numeric(df[[columns[[name]]]]))
      top <- suppressWarnings(max(all_values, na.rm = TRUE))
      if (is.finite(top) && top > 1) values else 100 * values
    }
    hits[[length(hits) + 1L]] <- data.frame(
      method = as.character(method),
      grouping = grouping,
      level = if (is.null(columns$group)) {
        NA_character_
      } else {
        as.character(df[[columns$group]][rows])
      },
      padj = column("padj"),
      logfc = column("logfc"),
      pct1 = percent("pct1"),
      pct2 = percent("pct2"),
      stringsAsFactors = FALSE
    )
  }
  if (!length(hits)) {
    return(NULL)
  }
  hits <- do.call(rbind, hits)
  best <- order(hits$padj, -abs(hits$logfc), na.last = TRUE)[[1L]]
  out <- hits[best, , drop = FALSE]
  rownames(out) <- NULL
  out
}

## Spearman r of `target` with each candidate vector (same cells) but those
## named in `exclude`; constant vectors have no r and are dropped. The `top` largest |r| first, ties in
## input order.
inspectorCoexpression <- function(
  target,
  candidates,
  top = 7L,
  exclude = NULL
) {
  empty <- data.frame(
    gene = character(),
    r = numeric(),
    mean = numeric(),
    pct_pos = numeric(),
    stringsAsFactors = FALSE
  )
  candidates <- candidates[setdiff(names(candidates), exclude)]
  varies <- function(x) {
    length(x) > 1L && isTRUE(stats::var(x) > 0)
  }
  if (!length(candidates) || !varies(target)) {
    return(empty)
  }
  target_rank <- rank(target)
  rows <- lapply(names(candidates), function(gene) {
    values <- candidates[[gene]]
    if (length(values) != length(target) || !varies(values)) {
      return(NULL)
    }
    data.frame(
      gene = gene,
      r = stats::cor(target_rank, rank(values)),
      mean = mean(values),
      pct_pos = 100 * mean(values > 0),
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) {
    return(empty)
  }
  out <- do.call(rbind, rows)
  out <- out[!is.na(out$r), , drop = FALSE]
  out <- out[order(-abs(out$r)), , drop = FALSE]
  out <- out[seq_len(min(nrow(out), top)), , drop = FALSE]
  rownames(out) <- NULL
  out
}

## Genes of a stored "Most expressed genes" table (one block of rows per
## level of its grouping), ranked by their highest stored value across levels;
## ties and tables without a numeric value column keep the stored order.
## Only genes in `available` (when given) count: a stored table may list genes
## the expression matrix lacks.
inspectorTopStoredGenes <- function(
  table,
  n = 50L,
  exclude = NULL,
  available = NULL
) {
  if (!is.data.frame(table) || !nrow(table)) {
    return(character())
  }
  pick <- function(candidates) {
    hit <- candidates[candidates %in% colnames(table)]
    if (length(hit)) hit[[1L]] else NULL
  }
  gene_column <- pick(c("gene", "genes", "feature", "gene_name", "symbol"))
  if (is.null(gene_column)) {
    return(character())
  }
  genes <- as.character(table[[gene_column]])
  value_column <- pick(c(
    "pct",
    "percentage",
    "expression",
    "mean",
    "avg_expression",
    "mean_expression"
  ))
  if (is.null(value_column) || !is.numeric(table[[value_column]])) {
    numeric_columns <- colnames(table)[vapply(table, is.numeric, logical(1))]
    value_column <- if (length(numeric_columns)) numeric_columns[[1L]]
  }
  keep <- !is.na(genes) & nzchar(genes) & !genes %in% exclude
  if (!is.null(available)) {
    keep <- keep & genes %in% available
  }
  genes <- genes[keep]
  if (!length(genes)) {
    return(character())
  }
  if (is.null(value_column)) {
    ranked <- unique(genes)
  } else {
    values <- as.numeric(table[[value_column]])[keep]
    values[is.na(values)] <- -Inf
    best <- tapply(values, factor(genes, levels = unique(genes)), max)
    ranked <- names(best)[order(-best)]
  }
  utils::head(ranked, n)
}

## Default grouping for the sample card: one named like "sample", else the
## second grouping, else the first.
inspectorSampleGroupDefault <- function(groups) {
  groups <- as.character(groups)
  if (!length(groups)) {
    return(NULL)
  }
  sample_like <- groups[grepl("sample", groups, ignore.case = TRUE)]
  if (length(sample_like)) {
    return(sample_like[[1L]])
  }
  if (length(groups) >= 2L) groups[[2L]] else groups[[1L]]
}

## Default grouping for the cluster card: one named like a cluster or cell
## type, else the first that is not the sample card's default, else the first.
inspectorClusterGroupDefault <- function(groups) {
  groups <- as.character(groups)
  if (!length(groups)) {
    return(NULL)
  }
  cluster_like <- groups[grepl(
    "cluster|cell_?type|celltype|annotation|ident",
    groups,
    ignore.case = TRUE
  )]
  if (length(cluster_like)) {
    return(cluster_like[[1L]])
  }
  others <- setdiff(groups, inspectorSampleGroupDefault(groups))
  if (length(others)) others[[1L]] else groups[[1L]]
}

## A colour scale (list of list(position, colour), as expressionColorScale()
## returns) as a left-to-right CSS gradient; NULL for anything else.
inspectorGradientCss <- function(stops, reverse = FALSE) {
  if (!is.list(stops) || !length(stops)) {
    return(NULL)
  }
  positions <- vapply(stops, function(s) as.numeric(s[[1L]]), numeric(1))
  colors <- vapply(stops, function(s) as.character(s[[2L]]), character(1))
  if (isTRUE(reverse)) {
    colors <- rev(colors)
    positions <- rev(1 - positions)
  }
  paste0(
    "linear-gradient(90deg, ",
    paste0(colors, " ", round(100 * positions), "%", collapse = ", "),
    ")"
  )
}

## Biotype of `gene` from a gene ID table (columns gencode, ensembl, symbol,
## type), matched by symbol in any case, then by unversioned Ensembl ID.
inspectorGeneBiotype <- function(table, gene) {
  if (!is.data.frame(table) || !nrow(table) || !"type" %in% colnames(table)) {
    return(NULL)
  }
  key <- toupper(gene)
  row <- match(key, toupper(table$symbol))
  if (is.na(row) && "ensembl" %in% colnames(table)) {
    row <- match(sub("\\.[0-9]+$", "", key), toupper(table$ensembl))
  }
  if (is.na(row)) {
    return(NULL)
  }
  type <- as.character(table$type[[row]])
  if (is.na(type) || !nzchar(type)) NULL else type
}

inspectorFormatP <- function(p) {
  if (length(p) != 1L || is.na(p)) {
    return("\u2013")
  }
  if (p == 0) {
    return("< 1e-300")
  }
  if (p < 1e-3) formatC(p, format = "e", digits = 2) else sprintf("%.3f", p)
}
