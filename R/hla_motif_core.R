# ============================================================================
# Shared CDR3 motif-network core (HLA & TCR Motifs page)
# ============================================================================
# Pure, Shiny-independent functions for turning an immune-repertoire list into
# a CDR3 Hamming-1 motif network. Rebuilt against a fresh contract (see
# tmp/DESIGN-hla-motif-network.md) rather than copied from the archived IR
# implementation; the archive is used only as a regression reference.
#
# Contract highlights enforced here:
#   * Edges join two EQUAL-length CDR3s at Hamming distance exactly 1.
#   * A "motif" is a Hamming-1 connected component; membership can be transitive
#     (A-B=1, B-C=1 keeps A,C together even when A-C>1). The component's MAX
#     MISMATCH (max pairwise Hamming distance) is reported so callers never
#     imply all-pairs distance <= 1. Deliberately NOT called a diameter: on a
#     graph that word means the longest shortest-path in HOPS, which is a
#     different and larger number (measured on the shipped demo: 16 of 20
#     motifs disagree, e.g. max mismatch 6 vs graph diameter 8).
#   * `min_nodes` keeps components with size >= N (NOT > N). Default 2.
#   * Node identity is the unique CDR3 amino-acid string; V/J are kept as
#     distributions, never folded into the node key unless `by_v = TRUE`.
#   * Size guards refuse to build pathologically large distance matrices.
#
# These functions carry an `hla_` prefix and live in the package namespace so
# they are installed, unit-testable, and shared by the Shiny module.
# ============================================================================

## ---- Chains that define each receptor class --------------------------- ##
HLA_TCR_CHAINS <- c("TRA", "TRB", "TRG", "TRD")
HLA_BCR_CHAINS <- c("IGH", "IGK", "IGL")

## ---- Motif size guards (conservative; widen only with benchmarks) ------ ##
HLA_MOTIF_MAX_BIN <- 2500L # unique CDR3 in one length bin
HLA_MOTIF_MAX_TOTAL <- 20000L # unique CDR3 across all bins
HLA_MOTIF_INITIAL_TARGET <- floor(HLA_MOTIF_MAX_TOTAL * 0.6)
HLA_MOTIF_INITIAL_BIN_TARGET <- floor(HLA_MOTIF_MAX_BIN * 0.7)

#' Choose a deterministic initial sample cohort for a large repertoire
#'
#' Keeps all samples when the complete repertoire fits the graph guard. For an
#' atlas-scale repertoire, samples with the most unique CDR3s are added until a
#' conservative target is reached. Per-sample counts deliberately overestimate
#' the union, so shared clonotypes cannot push the result over the budget.
#'
#' @param segments Parsed receptor segments with `sample` and `cdr3` columns.
#' @param samples Sample levels in display order.
#' @param target Conservative sum-of-per-sample unique-CDR3 budget.
#' @param max_total Hard all-cohort unique-CDR3 guard.
#' @param bin_target Conservative per-length-bin budget.
#' @param max_bin Hard per-length-bin guard.
#' @return A character vector of selected sample levels.
#' @keywords internal
hla_choose_initial_samples <- function(
  segments,
  samples,
  target = HLA_MOTIF_INITIAL_TARGET,
  max_total = HLA_MOTIF_MAX_TOTAL,
  bin_target = HLA_MOTIF_INITIAL_BIN_TARGET,
  max_bin = HLA_MOTIF_MAX_BIN
) {
  samples <- as.character(samples)
  if (
    length(samples) == 0 ||
      is.null(segments) ||
      nrow(segments) == 0 ||
      !all(c("sample", "cdr3") %in% colnames(segments))
  ) {
    return(samples)
  }
  unique_cdr3 <- unique(as.character(segments$cdr3))
  if (
    length(unique_cdr3) <= max_total &&
      max(table(nchar(unique_cdr3))) <= max_bin
  ) {
    return(samples)
  }
  sample_values <- as.character(segments$sample)
  if (anyNA(sample_values)) {
    ## Preserve the existing NA-subsetting contract for incomplete metadata.
    sample_cdr3 <- lapply(samples, function(sample) {
      unique(as.character(segments$cdr3[sample_values == sample]))
    })
  } else {
    ## Partition once instead of scanning every cell for every sample.
    by_sample <- split(segments$cdr3, sample_values)
    sample_cdr3 <- lapply(
      by_sample[match(samples, names(by_sample))],
      function(values) unique(as.character(values))
    )
  }
  names(sample_cdr3) <- samples
  counts <- vapply(sample_cdr3, length, integer(1))
  ordered <- samples[order(-counts, samples)]
  keep <- character(0)
  total_used <- 0L
  bins_used <- integer(0)
  for (sample in ordered) {
    sample_bins <- table(nchar(sample_cdr3[[sample]]))
    bin_names <- union(names(bins_used), names(sample_bins))
    next_bins <- stats::setNames(integer(length(bin_names)), bin_names)
    next_bins[names(bins_used)] <- bins_used
    next_bins[names(sample_bins)] <-
      next_bins[names(sample_bins)] + as.integer(sample_bins)
    if (
      total_used + counts[[sample]] <= target &&
        (length(next_bins) == 0 || max(next_bins) <= bin_target)
    ) {
      keep <- c(keep, sample)
      total_used <- total_used + counts[[sample]]
      bins_used <- next_bins
    }
  }
  if (length(keep) == 0) {
    ## Prefer the richest sample that fits the hard per-bin guard. If none do,
    ## keep the sample with the smallest worst bin so the UI lands as close to
    ## a drawable cohort as the source data permits.
    worst_bin <- vapply(
      sample_cdr3,
      function(cdr3) {
        if (length(cdr3) == 0) 0L else max(table(nchar(cdr3)))
      },
      integer(1)
    )
    eligible <- ordered[worst_bin[ordered] <= max_bin]
    keep <- if (length(eligible)) eligible[1] else names(which.min(worst_bin))
  }
  samples[samples %in% keep]
}
HLA_MOTIF_MAX_RENDER <- 5000L # rendered nodes before physics is disabled

## Label for a CDR3 seen in more than one sample. Cross-sample recurrence is the
## signal an HLA screen rests on (a motif recurring across carriers), so it gets
## its own level rather than being folded into one sample's colour.
HLA_SHARED_LABEL <- "Shared"

#' Detect receptor chains present in an immune-repertoire list
#'
#' Scans the `CTgene` column of all samples for chain tokens.
#'
#' @param data Named list of scRepertoire-style data.frames (one per sample).
#' @return Character vector of detected chains, subset of TRA/TRB/TRG/TRD/
#'   IGH/IGK/IGL, in that canonical order.
#' @keywords internal
hla_detect_chains <- function(data) {
  if (is.null(data) || !is.list(data) || length(data) == 0) {
    return(character(0))
  }
  all_ct <- unique(unlist(
    lapply(data, function(df) {
      if ("CTgene" %in% names(df)) as.character(df$CTgene) else character(0)
    }),
    use.names = FALSE
  ))
  chains <- c(HLA_TCR_CHAINS, HLA_BCR_CHAINS)
  chains[vapply(chains, function(ch) any(grepl(ch, all_ct)), logical(1))]
}

#' Join cell metadata onto a named immune-repertoire list
#'
#' The metadata index is resolved once across every sample. Existing repertoire
#' columns win, and the repertoire list name remains the structural sample id.
#'
#' @param data Named list of scRepertoire-style data.frames.
#' @param metadata Cell metadata containing `cell_barcode`.
#' @return `data` with missing metadata columns added by barcode.
#' @keywords internal
hla_annotate_ir_metadata <- function(data, metadata) {
  if (is.null(data) || !is.list(data) || length(data) == 0) {
    return(data)
  }
  has_metadata <- !is.null(metadata) &&
    is.data.frame(metadata) &&
    "cell_barcode" %in% colnames(metadata)
  metadata_cols <- if (has_metadata) {
    setdiff(colnames(metadata), "cell_barcode")
  } else {
    character(0)
  }
  eligible <- vapply(
    data,
    function(df) !is.null(df) && "barcode" %in% colnames(df),
    logical(1)
  )
  sizes <- vapply(
    seq_along(data),
    function(i) if (eligible[[i]]) nrow(data[[i]]) else 0L,
    integer(1)
  )
  indices <- if (has_metadata && any(eligible)) {
    match(
      unlist(lapply(data[eligible], `[[`, "barcode"), use.names = FALSE),
      metadata$cell_barcode
    )
  } else {
    integer(0)
  }
  ends <- cumsum(sizes)
  starts <- ends - sizes + 1L
  sample_names <- names(data)

  out <- lapply(seq_along(data), function(i) {
    df <- data[[i]]
    if (is.null(df)) {
      return(df)
    }
    if (has_metadata && eligible[[i]]) {
      idx <- if (sizes[[i]] > 0L) {
        indices[seq.int(starts[[i]], ends[[i]])]
      } else {
        integer(0)
      }
      for (col in setdiff(metadata_cols, colnames(df))) {
        df[[col]] <- metadata[[col]][idx]
      }
    }
    if (!is.null(sample_names) && nzchar(sample_names[[i]])) {
      df$sample <- sample_names[[i]]
    }
    df
  })
  names(out) <- sample_names
  out
}

#' Parse V / J / CDR3 for one chain out of scRepertoire CT* columns
#'
#' scRepertoire packs every chain of a cell into single underscore-joined
#' strings (`CTgene`, `CTaa`); this returns one row per cell that HAS the
#' requested chain, with parsed `v_gene` / `j_gene` / `cdr3` plus a combined
#' `clone_vjc = "v;j;cdr3"` clone identity and every metadata column already
#' joined onto the IR data.
#'
#' @param data Named list of IR data.frames (with metadata joined by barcode).
#' @param chain Chain prefix, e.g. "TRB" / "TRA".
#' @return A data.frame with one row per cell carrying `chain`, or NULL.
#' @keywords internal
hla_parse_ir_segments <- function(data, chain) {
  if (is.null(data) || length(data) == 0 || is.null(chain) || !nzchar(chain)) {
    return(NULL)
  }
  # Keep this helper outside the sample callback: its closure must not retain
  # each sample's temporary split vectors until a later garbage collection.
  pull_token <- function(tokens, token_rows, size, prefix) {
    hits <- which(grepl(paste0("^", chain, prefix), tokens))
    hits <- hits[!duplicated(token_rows[hits])]
    out <- rep(NA_character_, size)
    out[token_rows[hits]] <- tokens[hits]
    out
  }
  rows <- lapply(data, function(df) {
    if (is.null(df) || !all(c("barcode", "CTgene", "CTaa") %in% colnames(df))) {
      return(NULL)
    }
    # Keep the existing zero-row input error; filtering nonempty inputs to
    # zero matching receptors still returns NULL below.
    if (nrow(df) == 0L) {
      stop("non-character argument")
    }
    # Flatten once and keep the first matching slot per input row.
    # Row indices, rather than barcodes, preserve duplicate cells and order.
    gene_parts <- strsplit(as.character(df$CTgene), "_", fixed = TRUE)
    gene_lengths <- lengths(gene_parts)
    gene_flat <- unlist(gene_parts, use.names = FALSE)
    gene_rows <- rep.int(seq_along(gene_parts), gene_lengths)
    gene_slots <- sequence(gene_lengths)
    first_gene <- sub(";.*$", "", gene_flat)
    hits <- which(grepl(chain, first_gene, fixed = TRUE) & first_gene != "NA")
    hits <- hits[!duplicated(gene_rows[hits])]
    if (length(hits) == 0L) {
      return(NULL)
    }
    selected_rows <- gene_rows[hits]
    selected_slots <- gene_slots[hits]
    gene_seg <- first_gene[hits]

    aa_parts <- strsplit(
      as.character(df$CTaa)[selected_rows],
      "_",
      fixed = TRUE
    )
    aa_lengths <- lengths(aa_parts)
    aa_flat <- unlist(aa_parts, use.names = FALSE)
    aa_starts <- cumsum(c(1L, utils::head(aa_lengths, -1L)))
    cdr3 <- rep(NA_character_, length(selected_rows))
    has_aa <- selected_slots <= aa_lengths
    aa_index <- aa_starts[has_aa] + selected_slots[has_aa] - 1L
    cdr3[has_aa] <- aa_flat[aa_index]
    cdr3[is.na(cdr3) | cdr3 == "NA" | !nzchar(cdr3)] <- NA_character_
    # Normalize the raw slot before taking its first receptor, as before.
    # A literal "NA;alternative" therefore remains the string "NA".
    cdr3 <- sub(";.*$", "", cdr3)

    token_parts <- strsplit(gene_seg, ".", fixed = TRUE)
    token_lengths <- lengths(token_parts)
    token_flat <- unlist(token_parts, use.names = FALSE)
    token_rows <- rep.int(seq_along(token_parts), token_lengths)
    v_gene <- pull_token(token_flat, token_rows, length(gene_seg), "V")
    j_gene <- pull_token(token_flat, token_rows, length(gene_seg), "J")
    # V + CDR3 are required (they define the node key and the optional V split);
    # J is OPTIONAL. Requiring it is a paired-single-cell assumption: bulk
    # repertoire sources routinely report only a V family and the CDR3, and
    # dropping those rows would discard the whole sample. A missing J stays NA
    # and simply shows as NA in the J distribution / tooltip.
    keep <- !is.na(v_gene) & !is.na(cdr3) & nzchar(cdr3)
    if (!any(keep)) {
      return(NULL)
    }
    out <- df[selected_rows[keep], , drop = FALSE]
    out$v_gene <- v_gene[keep]
    out$j_gene <- j_gene[keep]
    out$cdr3 <- cdr3[keep]
    out$clone_vjc <- paste(out$v_gene, out$j_gene, out$cdr3, sep = ";")
    out
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) {
    return(NULL)
  }
  # Align columns by the union of all sample columns, NA-filling gaps, so
  # per-cohort metadata columns are never silently dropped.
  all_cols <- unique(unlist(lapply(rows, colnames)))
  rows <- lapply(rows, function(df) {
    miss <- setdiff(all_cols, colnames(df))
    for (col in miss) {
      df[[col]] <- NA
    }
    df[, all_cols, drop = FALSE]
  })
  # Uniform atomic columns can be concatenated once. rbind.data.frame grows
  # columns for each sample, repeatedly allocating and copying their contents.
  columns <- lapply(seq_along(all_cols), function(j) lapply(rows, `[[`, j))
  uniform <- all(vapply(
    rows,
    function(df) identical(class(df), "data.frame"),
    logical(1)
  )) &&
    all(vapply(
      columns,
      function(parts) {
        first <- parts[[1]]
        attrs <- attributes(first)
        simple <- is.null(attrs) ||
          ((identical(class(first), "factor") ||
            identical(class(first), c("ordered", "factor"))) &&
            setequal(names(attrs), c("levels", "class")))
        typeof(first) %in%
          c("logical", "integer", "double", "complex", "character", "raw") &&
          simple &&
          all(vapply(
            parts,
            function(x) {
              identical(typeof(x), typeof(first)) &&
                identical(attributes(x), attrs)
            },
            logical(1)
          ))
      },
      logical(1)
    ))
  if (uniform) {
    out <- lapply(columns, function(parts) {
      column <- unlist(lapply(parts, unclass), use.names = FALSE)
      attributes(column) <- attributes(parts[[1]])
      column
    })
    names(out) <- all_cols
    out <- structure(
      out,
      class = "data.frame",
      row.names = .set_row_names(sum(vapply(rows, nrow, integer(1))))
    )
  } else {
    # Preserve base coercion and attribute handling for heterogeneous metadata.
    out <- do.call(rbind, c(rows, list(make.row.names = FALSE)))
  }
  rownames(out) <- NULL
  out
}

#' Consensus string of equal-length sequences (differing positions -> "x")
#'
#' @param seqs Character vector of equal-length sequences.
#' @return One consensus string; positions that differ across members are "x".
#' @keywords internal
hla_make_consensus <- function(seqs) {
  seqs <- seqs[!is.na(seqs)]
  if (length(seqs) == 0) {
    return(NA_character_)
  }
  if (length(seqs) == 1) {
    return(seqs[1])
  }
  # All members are the same length within a bin; guard anyway.
  if (length(unique(nchar(seqs))) != 1) {
    return(NA_character_)
  }
  m <- do.call(rbind, strsplit(seqs, ""))
  paste0(
    apply(m, 2, function(col) if (length(unique(col)) == 1) col[1] else "x"),
    collapse = ""
  )
}

#' Residue(s) a sequence carries at the consensus "x" (variable) positions
#'
#' Purely a display helper for node labels; never feeds clustering.
#'
#' @param seq A CDR3 sequence.
#' @param cons Its cluster consensus string.
#' @return The residues at the variable positions, or "".
#' @keywords internal
hla_motif_variable_aa <- function(seq, cons) {
  if (is.na(seq) || is.na(cons) || nchar(seq) != nchar(cons)) {
    return("")
  }
  cs <- strsplit(cons, "")[[1]]
  ss <- strsplit(seq, "")[[1]]
  vp <- which(cs == "x")
  if (length(vp) == 0) "" else paste(ss[vp], collapse = "")
}

## The pairs of equal-length `seqs` at Hamming distance exactly 1, as an index
## matrix (row < column) in the order which(arr.ind = TRUE) gives over a
## distance matrix's upper triangle. Two such sequences agree everywhere but at
## one position, so they share that position's masked key: grouping by each
## position's key finds every pair once, in O(n * length) instead of the n^2
## distance matrix.
hla_hamming1_pairs <- function(seqs) {
  n <- length(seqs)
  len <- if (n > 1L) nchar(seqs[1L]) else 0L
  pairs <- lapply(seq_len(len), function(pos) {
    key <- paste0(substr(seqs, 1L, pos - 1L), substr(seqs, pos + 1L, len))
    o <- order(key, method = "radix")
    run <- cumsum(c(TRUE, key[o][-1L] != key[o][-n]))
    size <- tabulate(run)
    rest <- size[run] - (seq_len(n) - (cumsum(size) - size)[run])
    i <- rep.int(seq_len(n), rest)
    cbind(o[i], o[i + sequence(rest)])
  })
  idx <- do.call(rbind, c(list(matrix(integer(0), 0L, 2L)), pairs))
  # Identical sequences share every key but are at distance 0.
  idx <- idx[seqs[idx[, 1L]] != seqs[idx[, 2L]], , drop = FALSE]
  idx <- cbind(pmin(idx[, 1L], idx[, 2L]), pmax(idx[, 1L], idx[, 2L]))
  idx[order(idx[, 2L], idx[, 1L]), , drop = FALSE]
}

#' Cluster equal-length CDR3s within one length bin at Hamming distance 1
#'
#' All rows of `df` must share one CDR3 length (caller guarantees this).
#'
#' @param df data.frame with a `cdr3` column (all equal length).
#' @return list(df = df + motif columns, edges = Hamming==1 pairs or NULL).
#' @keywords internal
hla_process_length_group <- function(df) {
  seqs <- df$cdr3
  node_ids <- if ("node_id" %in% colnames(df)) df$node_id else seqs
  n <- length(seqs)

  # Single distance measure (Hamming); edge and adjacency use the SAME
  # threshold (== 1) so component membership and drawn edges never diverge.
  idx <- hla_hamming1_pairs(seqs)
  edges <- if (nrow(idx) == 0) {
    NULL
  } else {
    data.frame(
      from = node_ids[idx[, 1]],
      to = node_ids[idx[, 2]],
      stringsAsFactors = FALSE
    )
  }
  g <- igraph::graph_from_data_frame(
    if (is.null(edges)) {
      data.frame(from = character(0), to = character(0))
    } else {
      edges
    },
    vertices = data.frame(name = node_ids),
    directed = FALSE
  )
  comps <- igraph::components(g)

  # Max pairwise Hamming distance within the component: how far apart its two
  # most different members are. Reported so a transitive component (A-B=1,
  # B-C=1, A-C=2) is never presented as if every pair were <= 1.
  #
  # This is the diameter of the member SET under the Hamming metric, but it is
  # NOT the graph's diameter (longest shortest-path, counted in hops), which is
  # larger: a hop changes one position and later hops can change it back, so
  # Hamming(u,v) <= hops(u,v). Naming it `diameter` on a network invited exactly
  # the wrong reading, so it is `max_mismatch` everywhere the user can see it.
  # Small components have too little work to amortize OpenMP worker startup.
  # Keep larger ones on stringdist's configured thread count; distances are
  # exact in either case and no process-wide option is changed.
  members <- split(seqs, factor(comps$membership, seq_len(comps$no)))
  diam <- vapply(
    members,
    function(s) {
      if (length(s) < 2) {
        return(0L)
      }
      as.integer(max(stringdist::stringdistmatrix(
        s,
        s,
        method = "hamming",
        nthread = if (length(s) <= 256L) 1L else getOption("sd_num_thread", 1L)
      )))
    },
    integer(1),
    USE.NAMES = FALSE
  )
  consensus <- vapply(
    members,
    hla_make_consensus,
    character(1),
    USE.NAMES = FALSE
  )

  len_label <- nchar(seqs[1])
  df$motif_group <- paste0("M", len_label, "_", comps$membership)
  df$motif_size <- comps$csize[comps$membership]
  df$motif_max_mismatch <- diam[comps$membership]
  df$motif_consensus <- consensus[comps$membership]

  list(df = df, edges = edges)
}

#' Build motif groups over all length bins (optionally within V gene)
#'
#' Splits unique CDR3s into equal-length bins (Hamming only compares equal
#' lengths), clusters each, and stitches results back together.
#'
#' @param df data.frame with `cdr3` (+ `v_gene` when `by_v`); one row per
#'   unique node key already aggregated by the caller.
#' @param by_v When TRUE, split by (V gene, length) and prefix motif ids by V.
#' @return list(motif_df = per-CDR3 assignment, edges = Hamming==1 pairs or NULL)
#' @keywords internal
hla_build_motif_groups <- function(df, by_v = FALSE) {
  df$cdr3_length <- nchar(df$cdr3)
  split_key <- if (by_v) {
    interaction(df$v_gene, df$cdr3_length, drop = TRUE)
  } else {
    factor(df$cdr3_length)
  }
  results <- lapply(split(df, split_key, drop = TRUE), hla_process_length_group)

  motif_df <- do.call(rbind, lapply(results, `[[`, "df"))
  edge_list <- lapply(results, `[[`, "edges")
  edge_list <- edge_list[!vapply(edge_list, is.null, logical(1))]
  edges <- if (length(edge_list) == 0) NULL else do.call(rbind, edge_list)

  if (by_v) {
    # Same CDR3 in two V bins must not be one node; disambiguate the motif id
    # and (for edges) never join across V. Edges already come from within-bin
    # clustering, so they are V-safe by construction.
    motif_df$motif_group <- paste0(motif_df$v_gene, "::", motif_df$motif_group)
  }
  rownames(motif_df) <- NULL
  list(motif_df = motif_df, edges = edges)
}

#' Tally every group's values in one pass
#'
#' The per-node summaries (`mode` + `_dist`) both need one thing: how often each
#' value occurs within each node. Computing that with `table()` per node per
#' column is what made aggregation ~95% of the graph build — `table()` factors
#' its input and re-pays `match.arg`/`deparse`/`sys.call` on every one of tens of
#' thousands of calls, and `mode` and `_dist` each built their own copy of the
#' identical tally.
#'
#' This does it once per column, for every group at once: one radix `order()`
#' drops into C, and the run boundaries of the sorted `(group, value)` pairs ARE
#' the tally. Sparse by construction — a dense group x level matrix would be
#' 630 columns wide on a cohort like Emerson, nearly all of it zero.
#'
#' Runs come out ALPHABETICAL within each group, which is what makes the
#' tie-breaks below match `sort(table(x))`: see [hla_group_mode()].
#'
#' @param g Integer group id per row (1..K).
#' @param v Values, one per row. NA / "" are dropped (a cell with no label is
#'   absent from the summary, never a level called "NA").
#' @return list(g, v, n): one entry per (group, distinct value) pair.
#' @keywords internal
hla_group_tally <- function(g, v) {
  v <- as.character(v)
  keep <- !is.na(v) & nzchar(v)
  g <- g[keep]
  v <- v[keep]
  if (length(g) == 0) {
    return(list(g = integer(0), v = character(0), n = integer(0)))
  }
  o <- order(g, v, method = "radix")
  gg <- g[o]
  vv <- v[o]
  m <- length(gg)
  # A run starts wherever the (group, value) pair changes.
  new_run <- c(TRUE, gg[-1L] != gg[-m] | vv[-1L] != vv[-m])
  list(g = gg[new_run], v = vv[new_run], n = tabulate(cumsum(new_run)))
}

#' Order a tally by descending count within each group
#'
#' Stable (radix), and [hla_group_tally()] hands over runs already in
#' alphabetical order, so equal counts stay alphabetical. That is precisely what
#' `sort(table(x), decreasing = TRUE)` did: `table()` names its counts by factor
#' level (alphabetical) and R's sort keeps that order among ties.
#'
#' Getting this wrong is silent. Tallying in first-appearance order instead
#' flips roughly a fifth of tied modes, moving node colours and tooltips with no
#' error raised anywhere, so the order is a contract and is tested as one.
#'
#' @param t A [hla_group_tally()] result.
#' @return The same list, reordered.
#' @keywords internal
hla_tally_order <- function(t) {
  o <- order(t$g, -t$n, method = "radix")
  list(g = t$g[o], v = t$v[o], n = t$n[o])
}

#' Modal value per group (ties -> alphabetically first)
#'
#' @param t A [hla_group_tally()] result.
#' @param k Number of groups.
#' @return Character vector of length `k`; NA where the group had no value.
#' @keywords internal
hla_group_mode <- function(t, k) {
  out <- rep(NA_character_, k)
  if (length(t$g) == 0) {
    return(out)
  }
  t <- hla_tally_order(t)
  first <- !duplicated(t$g)
  out[t$g[first]] <- t$v[first]
  out
}

#' Compact "N types: A (5), B (2)" distribution string per group
#'
#' @param t A [hla_group_tally()] result.
#' @param k Number of groups.
#' @return Character vector of length `k`; NA where the group had no value.
#' @keywords internal
hla_group_dist <- function(t, k) {
  out <- rep(NA_character_, k)
  if (length(t$g) == 0) {
    return(out)
  }
  t <- hla_tally_order(t)
  parts <- paste0(t$v, " (", t$n, ")")
  n_types <- tabulate(t$g, nbins = k)
  # Most nodes hold one value: only groups with several are pasted together.
  body <- character(k)
  single <- n_types[t$g] == 1L
  body[t$g[single]] <- parts[single]
  if (!all(single)) {
    multi <- vapply(
      split(parts[!single], t$g[!single]),
      paste,
      character(1),
      collapse = ", "
    )
    body[as.integer(names(multi))] <- multi
  }
  gid <- which(n_types > 0L)
  out[gid] <- sprintf(
    "%d type%s: %s",
    n_types[gid],
    ifelse(n_types[gid] == 1L, "", "s"),
    body[gid]
  )
  out
}

.hla_cdr3_node_keys <- function(seg, by_v) {
  if (isTRUE(by_v)) {
    interaction(seg$v_gene, seg$cdr3, drop = TRUE, lex.order = TRUE)
  } else {
    factor(seg$cdr3)
  }
}

#' Aggregate parsed segments into unique-CDR3 nodes carrying distributions
#'
#' Node key = unique CDR3 amino-acid string, or `(V gene, CDR3)` when `by_v` is
#' TRUE. `clone_count` = number of cells carrying that node key. Categorical
#' metadata columns are summarised as their
#' most-common value (`_mode`) plus a compact "N types: A (5), B (2)"
#' distribution string (`_dist`) so the tooltip can show provenance without
#' collapsing it to a single label.
#'
#' @param seg Output of [hla_parse_ir_segments()].
#' @param meta_cols Character vector of metadata columns to summarise per node.
#' @param context_col Optional name of a per-cell context column. When given,
#'   the node gets a `context_summary` value instead of a plain mode, plus the
#'   usual `_dist` string.
#' @param context_summary How to collapse that column's per-cell values to one
#'   node value. Defaults to [hla_context_summary()] (Class I / Class II /
#'   "Mixed" / "Unknown"). The Class I x Class II pair scope passes
#'   [hla_pair_class_summary()] instead. It is a parameter and not a hardcoded
#'   call because these columns share one property that the plain mode destroys:
#'   a node spanning BOTH values is the finding, not a tie to be broken.
#' @param by_v When TRUE, aggregate with `(v_gene, cdr3)` as the node key.
#' @param .keys Precomputed node keys for internal graph construction.
#' @return A per-node data.frame, or NULL when `seg` is empty.
#' @keywords internal
hla_aggregate_cdr3_nodes <- function(
  seg,
  meta_cols = character(0),
  context_col = NULL,
  by_v = FALSE,
  context_summary = hla_context_summary,
  .keys = NULL
) {
  if (is.null(seg) || nrow(seg) == 0) {
    return(NULL)
  }
  meta_cols <- intersect(meta_cols, colnames(seg))
  # One group id per row, and the row indices behind each group. Splitting the
  # INDICES, not `seg` itself, is deliberate: splitting the wide data.frame
  # copies every column of every group and cost more than the tallies do.
  keys <- if (is.null(.keys)) .hla_cdr3_node_keys(seg, by_v) else .keys
  g <- as.integer(keys)
  k <- nlevels(keys)
  idx <- split(seq_len(nrow(seg)), keys, drop = FALSE)
  # One representative row per group, for the columns that are constant within
  # it (`cdr3`, and `v_gene` when it is part of the key).
  first_i <- vapply(idx, `[`, integer(1), 1L)
  # `mode` and `_dist` are two readings of ONE tally, so it is computed once.
  summarise <- function(col) {
    t <- hla_group_tally(g, seg[[col]])
    list(mode = hla_group_mode(t, k), dist = hla_group_dist(t, k))
  }

  v_sum <- summarise("v_gene")
  j_sum <- summarise("j_gene")
  # ONE data.frame for every node, not one per node: the constructor is not
  # cheap enough to call thousands of times (it was 47% of aggregation).
  agg <- data.frame(
    node_id = if (isTRUE(by_v)) {
      paste(seg$v_gene[first_i], seg$cdr3[first_i], sep = "::")
    } else {
      seg$cdr3[first_i]
    },
    cdr3 = seg$cdr3[first_i],
    v_gene = v_sum$mode,
    j_gene = j_sum$mode,
    v_gene_dist = v_sum$dist,
    j_gene_dist = j_sum$dist,
    clone_count = lengths(idx),
    # Machine-readable set of the samples this node was seen in, so a
    # renderer can derive per-node HLA carrier status for ANY allele without
    # rebuilding the graph. Kept allele-independent on purpose: the graph is
    # cached on its build parameters, and colouring must never invalidate it.
    samples_all = if ("sample" %in% colnames(seg)) {
      # The tally's values are already sorted and unique within each group.
      t <- hla_group_tally(g, seg$sample)
      out <- rep(NA_character_, k)
      if (length(t$g) > 0) {
        joined <- vapply(split(t$v, t$g), paste, character(1), collapse = ",")
        out[as.integer(names(joined))] <- unname(joined)
      }
      out
    } else {
      NA_character_
    },
    stringsAsFactors = FALSE
  )
  for (mc in meta_cols) {
    m_sum <- summarise(mc)
    agg[[mc]] <- m_sum$mode
    agg[[paste0(mc, "_dist")]] <- m_sum$dist
  }
  if (!is.null(context_col) && context_col %in% colnames(seg)) {
    # Not a mode, and not tallyable: `context_summary` is pluggable precisely
    # because a node spanning both values is the finding rather than a tie to
    # break, so it keeps its per-group call. It is cheap (any() / unique()).
    ctx <- as.character(seg[[context_col]])
    agg[[context_col]] <- vapply(
      idx,
      function(i) context_summary(ctx[i]),
      character(1)
    )
    agg[[paste0(context_col, "_dist")]] <- hla_group_dist(
      hla_group_tally(g, ctx),
      k
    )
  }
  rownames(agg) <- NULL
  # Derived from samples_all, so it is allele-independent and cannot disagree
  # with the sample set the tooltip reports.
  agg$sample_origin <- hla_node_sample_origin(agg$samples_all)
  agg
}

#' Sample of origin per node, collapsing multi-sample nodes to "Shared"
#'
#' A node's `sample` metadata column is summarised as its MODE, which paints a
#' CDR3 seen in three samples with its dominant sample's colour and hides the
#' recurrence entirely. This reports the sample only when the node was seen in
#' exactly one; anything seen in more becomes [HLA_SHARED_LABEL].
#'
#' Cross-sample sharing is not by itself evidence of an HLA association: public
#' CDR3s recur across unrelated donors. It is the observation an association
#' screen starts from, not its conclusion.
#'
#' @param samples_all Character vector of comma-separated sorted sample lists
#'   (the `samples_all` node attribute).
#' @return Character vector: one sample name, "Shared", or NA when untracked.
#' @keywords internal
hla_node_sample_origin <- function(samples_all) {
  if (length(samples_all) == 0) {
    return(character(0))
  }
  vapply(
    strsplit(as.character(samples_all), ",", fixed = TRUE),
    function(s) {
      s <- s[!is.na(s) & nzchar(s)]
      if (length(s) == 0) {
        NA_character_
      } else if (length(s) == 1) {
        s
      } else {
        HLA_SHARED_LABEL
      }
    },
    character(1)
  )
}

#' Coordinates for drawing a motif graph, computed in igraph
#'
#' The browser used to do this: `visPhysics(stabilization = 150)` ran a
#' force simulation in JS on every open, which blocked the main thread for ~1.8s
#' on a 430-node graph and drew NOTHING until it finished — so the spinner (which
#' only tracks Shiny's recalculation) had long since vanished, leaving a blank
#' canvas. igraph does the same job in C in ~75ms.
#'
#' A motif network is BY CONSTRUCTION a set of disconnected components (that is
#' what a motif is). A force layout of the whole graph has to push those apart
#' with repulsion alone, which is both the slow part and a bad picture — it is
#' what the min-motif-size default exists to avoid ("the layout collapses to a
#' ring"). So each component is laid out on its own and the results are packed
#' in rows, largest first, from the top.
#'
#' The layout uses no random numbers, so the same graph always draws the same
#' picture (two screenshots of one analysis stay comparable) without seeding
#' R's random number generator: Kamada-Kawai started from a circle is
#' deterministic, unlike Fruchterman-Reingold and igraph's component packing.
#'
#' @param graph A [hla_build_motif_graph()] igraph.
#' @return A two-column matrix of coordinates, one row per vertex, or NULL.
#' @keywords internal
hla_motif_layout <- function(graph) {
  if (!hla_motif_graph_ok(graph)) {
    return(NULL)
  }
  membership <- igraph::components(graph)$membership
  members <- unname(split(seq_along(membership), membership))
  members <- members[order(
    -lengths(members),
    vapply(members, `[`, integer(1), 1L)
  )]
  pieces <- lapply(members, function(index) {
    if (length(index) == 1L) {
      return(matrix(0, 1L, 2L))
    }
    part <- igraph::induced_subgraph(graph, index)
    xy <- igraph::layout_with_kk(part, coords = igraph::layout_in_circle(part))
    sweep(xy, 2L, apply(xy, 2L, min))
  })
  widths <- vapply(pieces, function(xy) max(xy[, 1L]), numeric(1))
  heights <- vapply(pieces, function(xy) max(xy[, 2L]), numeric(1))
  gap <- 1
  row_width <- max(widths, sqrt(sum((widths + gap) * (heights + gap))))
  layout <- matrix(NA_real_, igraph::vcount(graph), 2L)
  x <- 0
  top <- 0
  row_height <- 0
  for (k in seq_along(pieces)) {
    if (x > 0 && x + widths[[k]] > row_width) {
      x <- 0
      top <- top - row_height - gap
      row_height <- 0
    }
    layout[members[[k]], 1L] <- pieces[[k]][, 1L] + x
    layout[members[[k]], 2L] <- pieces[[k]][, 2L] + top - heights[[k]]
    x <- x + widths[[k]] + gap
    row_height <- max(row_height, heights[[k]])
  }
  layout
}

#' Is a motif-graph result a usable igraph?
#'
#' [hla_build_motif_graph()] returns NULL (nothing to draw), an NA carrying a
#' "guard" attribute (a size guard tripped), or an igraph. This is the single
#' predicate for "we have a drawable graph".
#'
#' @param g A return value of [hla_build_motif_graph()].
#' @return TRUE only when `g` is an igraph with at least one vertex.
#' @keywords internal
hla_motif_graph_ok <- function(g) {
  inherits(g, "igraph") && igraph::vcount(g) > 0
}

#' Build the CDR3 Hamming-1 motif igraph from parsed segments
#'
#' Parses nothing itself: takes already-parsed segments, aggregates to unique
#' CDR3 nodes, clusters by Hamming distance 1 (optionally within V gene), and
#' returns an igraph whose vertices carry `cdr3` / `motif_*` attributes + per-
#' node metadata distributions + `clone_count`.
#'
#' @param seg Output of [hla_parse_ir_segments()].
#' @param by_v Split clustering within V gene.
#' @param min_nodes Keep connected components of size >= `min_nodes`. Default 2.
#' @param show_isolated When TRUE, also keep isolated (degree-0) CDR3s as points.
#' @param meta_cols Metadata columns to carry as node distributions.
#' @param context_col Optional per-cell context column; the node gets a
#'   `context_summary` value rather than a mode.
#' @param context_summary Collapse function for `context_col`; see
#'   [hla_aggregate_cdr3_nodes()].
#' @return An igraph object (with a per-node `cluster` attribute and a
#'   `total_cells` graph attribute) or NULL. Attaches attr "guard" with a
#'   message when a size guard tripped (graph is NULL in that case).
#' @keywords internal
hla_build_motif_graph <- function(
  seg,
  by_v = FALSE,
  min_nodes = 2L,
  show_isolated = FALSE,
  meta_cols = character(0),
  context_col = NULL,
  context_summary = hla_context_summary
) {
  # Thin wrapper over the two halves below, kept so existing callers and tests
  # see one function with the full signature. The split matters for the Shiny
  # layer, which caches the expensive raw build on the build parameters ALONE
  # and re-runs only the cheap finalize when min_nodes / show_isolated change.
  hla_finalize_motif_graph(
    hla_build_motif_graph_raw(
      seg,
      by_v = by_v,
      meta_cols = meta_cols,
      context_col = context_col,
      context_summary = context_summary
    ),
    min_nodes = min_nodes,
    show_isolated = show_isolated
  )
}

# The EXPENSIVE half. Builds the full motif graph -- every unique CDR3 as a
# node, Hamming-distance-1 edges -- and lays out its connected core. The
# per-length-bin distance matrix lives here, and this depends only on the
# sequences and the build options (by_v / metadata / context), NOT on min_nodes
# or show_isolated. Callers cache it on those build parameters alone, so sweeping
# the minimum-size threshold never rebuilds the distance matrix. Returns an
# igraph carrying ALL nodes (including isolated ones), NA with a "guard"
# attribute when a size guard trips, or NULL when there is nothing to build.
hla_build_motif_graph_raw <- function(
  seg,
  by_v = FALSE,
  meta_cols = character(0),
  context_col = NULL,
  context_summary = hla_context_summary
) {
  # A guard trip returns NA (not NULL) carrying a message attribute, because an
  # attribute cannot be set on NULL. Callers treat is.null() OR a "guard" attr
  # as "no graph"; hla_motif_graph_ok() below is the single predicate for that.
  guard <- function(msg) {
    out <- NA
    attr(out, "guard") <- msg
    out
  }
  if (is.null(seg) || nrow(seg) == 0) {
    return(NULL)
  }
  # Count the same node keys used below before wide aggregation allocates.
  keys <- .hla_cdr3_node_keys(seg, by_v)
  node_count <- nlevels(keys)
  if (node_count > HLA_MOTIF_MAX_TOTAL) {
    return(guard(sprintf(
      paste(
        "Too many unique CDR3s (%s > %s).",
        "Open Settings > Filters and narrow the active cohort."
      ),
      format(node_count, big.mark = ","),
      format(HLA_MOTIF_MAX_TOTAL, big.mark = ",")
    )))
  }
  agg <- hla_aggregate_cdr3_nodes(
    seg,
    meta_cols = meta_cols,
    context_col = context_col,
    by_v = by_v,
    context_summary = context_summary,
    .keys = keys
  )
  if (is.null(agg) || nrow(agg) == 0) {
    return(NULL)
  }
  # Per-bin guard: the O(k^2) distance matrix is built per length bin (and per
  # V gene when by_v). Both grouping vectors must be length nrow(agg).
  bin_key <- if (by_v) {
    paste(nchar(agg$cdr3), agg$v_gene, sep = "|")
  } else {
    as.character(nchar(agg$cdr3))
  }
  bin_sizes <- table(bin_key)
  if (max(bin_sizes) > HLA_MOTIF_MAX_BIN) {
    return(guard(sprintf(
      paste(
        "A CDR3-length bin has %s unique sequences (> %s).",
        "Open Settings > Filters and narrow the active cohort."
      ),
      format(max(bin_sizes), big.mark = ","),
      format(HLA_MOTIF_MAX_BIN, big.mark = ",")
    )))
  }

  res <- hla_build_motif_groups(agg, by_v = by_v)
  edges <- res$edges
  has_edges <- !is.null(edges) && nrow(edges) > 0

  vertices <- res$motif_df
  vertices$name <- vertices$node_id
  vertices <- vertices[, c("name", setdiff(colnames(vertices), "name"))]
  edge_df <- if (has_edges) {
    edges[, c("from", "to")]
  } else {
    data.frame(from = character(0), to = character(0), stringsAsFactors = FALSE)
  }
  # The vertex attributes are set in one call: graph_from_data_frame() sets
  # them one column at a time, copying the attribute list for each.
  g <- igraph::graph_from_data_frame(
    edge_df,
    vertices = vertices["name"],
    directed = FALSE
  )
  igraph::vertex_attr(g) <- as.list(vertices)
  # Denominator for a node's clone-size fraction shown in tooltips.
  g <- igraph::set_graph_attr(g, "total_cells", nrow(seg))

  # Lay out the connected CORE (degree > 0) ONCE, here. That core is exactly the
  # set the minimum-size threshold filters within: every survivor of any
  # min_nodes >= 2 is one of these nodes. Computing the layout independently of
  # the threshold lets finalize drop small clusters WITHOUT reshuffling the ones
  # that remain. Coordinates travel WITH the graph so a colour change never
  # re-arranges the network.
  core_idx <- which(igraph::degree(g) > 0)
  lx <- rep(NA_real_, igraph::vcount(g))
  ly <- lx
  if (length(core_idx) > 0) {
    core <- igraph::induced_subgraph(g, igraph::V(g)[core_idx])
    xy <- hla_motif_layout(core)
    if (!is.null(xy)) {
      lx[core_idx] <- xy[, 1]
      ly[core_idx] <- xy[, 2]
    }
  }
  # Isolated nodes take no part in a force layout -- they are singletons -- but
  # they get their coordinates HERE as well, on a cheap deterministic grid. That
  # way finalize never has to lay anything out even when show_isolated keeps
  # them: if it did, changing the threshold would re-run the layout and move the
  # connected clusters that did not change.
  placed <- .hla_place_isolated(lx, ly, which(igraph::degree(g) == 0))
  igraph::V(g)$layout_x <- placed$x
  igraph::V(g)$layout_y <- placed$y
  g
}

# Deterministic grid placement for vertices that take no part in the force
# layout. They are parked under the bounding box of the vertices that DO have
# coordinates, in vertex order, so the result depends only on how many there are
# -- never on the minimum-size threshold -- and adding or dropping them cannot
# move anything else. Returns the completed coordinate vectors.
.hla_place_isolated <- function(lx, ly, idx) {
  if (length(idx) == 0) {
    return(list(x = lx, y = ly))
  }
  ok <- which(!is.na(lx) & !is.na(ly))
  per_row <- max(1L, ceiling(sqrt(length(idx))))
  if (length(ok) > 0) {
    x0 <- min(lx[ok])
    step <- max((max(lx[ok]) - x0) / per_row, 1)
    y0 <- min(ly[ok])
  } else {
    x0 <- 0
    step <- 1
    y0 <- 0
  }
  k <- seq_along(idx) - 1L
  lx[idx] <- x0 + (k %% per_row) * step
  ly[idx] <- y0 - step - (k %/% per_row) * step
  list(x = lx, y = ly)
}

# The CHEAP half. From the cached full graph, drop connected components smaller
# than `min_nodes` (and, unless show_isolated, the isolated nodes), then relabel
# clusters on what remains. Connected survivors keep the coordinates laid out
# once on the full core, so raising the threshold removes small clusters without
# moving the rest. Only nodes still missing a coordinate -- isolated nodes kept
# by show_isolated -- are laid out, and only then. A guard/NULL raw passes
# straight through.
hla_finalize_motif_graph <- function(
  raw,
  min_nodes = 2L,
  show_isolated = FALSE
) {
  if (!hla_motif_graph_ok(raw)) {
    return(raw)
  }
  g <- raw
  is_isolated <- igraph::degree(g) == 0
  if (!isTRUE(show_isolated)) {
    if (all(is_isolated)) {
      return(NULL)
    }
    # Avoid cloning the complete igraph (including every vertex attribute) when
    # the filter keeps every node. Large HLA first frames commonly take this
    # path, and two no-op induced_subgraph calls otherwise dominate activation.
    if (any(is_isolated)) {
      g <- igraph::induced_subgraph(g, igraph::V(g)[!is_isolated])
    }
    is_isolated <- FALSE
  }
  comp <- igraph::components(g)
  keep <- is_isolated | comp$csize[comp$membership] >= min_nodes
  if (!any(keep)) {
    return(NULL)
  }
  if (!all(keep)) {
    g <- igraph::induced_subgraph(g, igraph::V(g)[keep])
    comp <- igraph::components(g)
  }
  if (igraph::vcount(g) == 0) {
    return(NULL)
  }
  igraph::V(g)$cluster <- comp$membership
  # Every survivor already carries a coordinate from the cached raw layout --
  # connected nodes from the force layout, isolated ones from the grid -- so
  # nothing is laid out here and the clusters that survive keep their exact
  # positions, whatever show_isolated is. Fill in only vertices still missing a
  # coordinate, never the whole graph, because re-running the layout would move
  # the clusters that did not change.
  lx <- igraph::V(g)$layout_x
  ly <- igraph::V(g)$layout_y
  if (anyNA(lx) || anyNA(ly)) {
    placed <- .hla_place_isolated(lx, ly, which(is.na(lx) | is.na(ly)))
    igraph::V(g)$layout_x <- placed$x
    igraph::V(g)$layout_y <- placed$y
  }
  g
}
