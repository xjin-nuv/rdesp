# Shared output assembly ----------------------------------------------------
# Pieces used by more than one table generator (ratio / means / event):
#   desp_fill_vec()     placeholder replacement inside a row template
#   desp_pct_array()    counts -> percentages for a 3-D count array
#   desp_denominator()  denominator matrix per column and row block
#   desp_column_info()  the `column.info` attribute of the result
#   desp_store_output() SAS-style OutDs assignment
#   desp_build_output() wide result data frame of ratio() and event()
#   grid_names()        names of the RowVars keys stored in grid$ord

# Vectorised template filling: replace the first occurrence of `key` inside
# every element of `x` by the matching element of `values`.
desp_fill_vec <- function(x, key, values) {
  values[is.na(values)] <- ""
  pos <- regexpr(key, x, fixed = TRUE)
  n <- nchar(key)
  hit <- pos > 0
  if (!any(hit)) return(x)
  pre <- substr(x[hit], 1L, pos[hit] - 1L)
  post <- substr(x[hit], pos[hit] + n, nchar(x[hit]))
  x[hit] <- paste0(pre, values[hit], post)
  x
}

# Counts (C x L x R) -> percentages per column, dividing every cell by the
# denominator of its row block; NA or zero denominators give NA.
desp_pct_array <- function(n_arr, den_mat, L, C) {
  pct_arr <- array(NA_real_, dim = dim(n_arr))
  for (ci in seq_len(C)) {
    d <- den_mat[ci, ]
    x <- as.vector(n_arr[ci, , ]) * 100 / rep(d, each = L)
    x[is.na(rep(d, each = L)) | rep(d, each = L) == 0] <- NA_real_
    pct_arr[ci, , ] <- x
  }
  pct_arr
}

# Denominators shared by ratio() and event().
# Returns a C x R matrix aligned with the numerator columns: row ci holds the
# denominator of column `col_slots` ci in every row block.
desp_denominator <- function(DenDs, DenRowVars, DenColVars, VarFmts, flags, grid, R, col_slots) {
  # ---- 1. role of the denominator variables (no VarLists) ----------------
  den_role <- desp_roles(DenDs, DenRowVars, DenColVars, character(0), VarFmts, NULL, NULL)
  den_rk <- if (!length(den_role$row$vars)) {
    rep(1L, nrow(DenDs))
  } else {
    match(desp_key(desp_row_ords(DenDs, den_role$row)), grid$key)
  }
  if (anyNA(den_rk)) {
    desp_warn(sum(is.na(den_rk)), " denominator record(s) dropped: row value not mapped.")
  }

  # ---- 2. count the denominator records per (row block, column) ----------
  den_slots <- desp_total_slot(
    desp_slot_table(den_role$col, flags$miss_col, flags$tot_col)
  )
  den_rec <- desp_col_records(DenDs, den_role$col, flags$miss_col, flags$tot_col)
  cell <- merge(data.frame(i = seq_len(nrow(DenDs)), rk = den_rk), den_rec,
                by = "i", sort = FALSE)
  cell <- cell[!is.na(cell$rk), , drop = FALSE]
  ci <- match(cell$ord, den_slots$ORD)
  keep <- !is.na(ci)
  Cn <- nrow(den_slots)
  counts <- tabulate((cell$rk[keep] - 1) * Cn + ci[keep], nbins = R * Cn)
  den_arr <- array(counts, dim = c(Cn, R))

  # ---- 3. align denominator columns with the numerator columns -----------
  map <- match(col_slots$ORD, den_slots$ORD)
  if (Cn == 1L) {
    # A single denominator column (Total) serves every numerator column.
    map[] <- 1L
  } else if (anyNA(map)) {
    if (nrow(den_slots) == nrow(col_slots)) {
      desp_warn("DenColVars and ColVars generate different column keys; ",
                "denominators matched by position.")
      map <- seq_len(nrow(col_slots))
    } else {
      desp_warn("No denominator found for some columns; their percentage is missing.")
    }
  }
  out <- matrix(NA_real_, nrow = nrow(col_slots), ncol = R)
  ok <- !is.na(map)
  if (any(ok)) out[ok, ] <- den_arr[map[ok], , drop = FALSE]
  out
}

# The `column.info` attribute: one row per generated COL<j> column.
desp_column_info <- function(col_slots, N) {
  data.frame(
    COL = paste0("COL", seq_len(nrow(col_slots))),
    VAR = col_slots$VAR,
    ORD = col_slots$ORD,
    DECODE = col_slots$DECODE,
    N = N,
    stringsAsFactors = FALSE
  )
}

# SAS-style side effect: when OutDs is a non-empty name, also assign the
# result under that name in the caller's environment.
desp_store_output <- function(out, OutDs, env) {
  if (!is.null(OutDs) && length(OutDs) == 1L && nzchar(as.character(OutDs))) {
    assign(as.character(OutDs), out, envir = env)
  }
  out
}

# Assemble the wide result data frame shared by ratio() and event().
# Layout: one block of rows per StatStyle row (ROW), inside each block one row
# per VarLists level (.li) and row block (.rk); each column group becomes a
# COL<j> text column.  e_arr is NULL for ratio().
desp_build_output <- function(n_arr, pct_arr, e_arr, style, R, L, C,
                              grid, lst_slots, col_slots, den_mat,
                              pct_style, OutDs, env, kind) {
  # Row / level index of every output row of one style block.
  row_idx <- rep(seq_len(R), each = L)
  li_idx <- rep(seq_len(L), times = R)
  nrows <- R * L

  # ---- 1. fill every style block with text ------------------------------
  blocks <- vector("list", length(style))
  for (s in seq_along(style)) {
    tpl <- style[[s]]$key
    if (!nzchar(tpl)) tpl <- "-"
    cells <- matrix(NA_character_, nrow = nrows, ncol = C)
    for (ci in seq_len(C)) {
      nvec <- as.vector(n_arr[ci, , ])
      pvec <- if (is.null(pct_arr)) rep(NA_real_, nrows) else as.vector(pct_arr[ci, , ])
      x <- rep(tpl, nrows)
      # Replace only the statistics present in the template.  The order
      # (longest keys) is handled by desp_fill_vec / the template itself;
      # PCT is filled after NOBS/EVENT so "(%)" tokens never clash.
      values <- list(NOBS = desp_fmt_int(nvec))
      if (!is.null(e_arr)) values$EVENT <- desp_fmt_int(as.vector(e_arr[ci, , ]))
      values$PCT <- desp_fmt_pct(pvec, pct_style)
      for (k in names(values)) x <- desp_fill_vec(x, k, values[[k]])
      # Missing denominator: ratio keeps just the count without "(%)",
      # event shows 0.
      miss <- is.na(pvec)
      if (any(miss)) {
        y <- x[miss]
        if (kind == "event") {
          y <- rep("0", length(y))
        } else {
          y <- gsub("[[:space:]]*\\(\\)", "", y)
          y <- gsub("[[:space:]]+", " ", trimws(y))
        }
        x[miss] <- y
      }
      cells[, ci] <- x
    }

    # ---- 2. block skeleton: row block, level and style row ---------------
    # rep() keeps the frame valid when there are no rows (0-row input).
    block <- data.frame(
      .rk = row_idx,
      .li = li_idx,
      LSTVAR_ORD = lst_slots$ORD[li_idx],
      LSTVAR_LABEL = lst_slots$LABEL[li_idx],
      LSTVAR_DECODE = lst_slots$DECODE[li_idx],
      ROW = rep(s, nrows),
      ROWLABEL = rep(trimws(style[[s]]$text), nrows),
      stringsAsFactors = FALSE
    )
    colnames(cells) <- paste0("COL", seq_len(C))
    block <- cbind(block, as.data.frame(cells, stringsAsFactors = FALSE))
    blocks[[s]] <- block
  }
  out <- do.call(rbind, blocks)
  out <- out[order(out$.rk, out$.li, out$ROW), , drop = FALSE]

  # ---- 3. column order: RowVars keys, LSTVAR*, GROUP_ORD, ROW*, COL* ----
  if (ncol(grid$ord)) {
    keys <- grid$ord[out$.rk, , drop = FALSE]
    decs <- grid$decode[out$.rk, , drop = FALSE]
    out <- cbind(as.data.frame(keys, stringsAsFactors = FALSE),
                 as.data.frame(decs, stringsAsFactors = FALSE),
                 out[, setdiff(names(out), c(".rk", ".li")), drop = FALSE])
  } else {
    out <- out[, setdiff(names(out), c(".rk", ".li")), drop = FALSE]
  }
  out$GROUP_ORD <- floor(out$LSTVAR_ORD / 10000) * 10000
  rownames(out) <- NULL

  key_cols <- if (ncol(grid$ord)) {
    as.vector(rbind(paste0(grid_names(grid), "_ORD"),
                    paste0(grid_names(grid), "_DECODE")))
  } else {
    character(0)
  }
  out <- out[, c(key_cols, "LSTVAR_ORD", "LSTVAR_LABEL", "LSTVAR_DECODE",
                 "GROUP_ORD", "ROW", "ROWLABEL", paste0("COL", seq_len(C))),
             drop = FALSE]

  # ---- 4. attributes and OutDs ------------------------------------------
  attr(out, "column.info") <- desp_column_info(
    col_slots,
    apply(den_mat, 1, function(z) if (all(is.na(z))) NA_integer_ else max(z, na.rm = TRUE))
  )
  attr(out, "row.style") <- vapply(style, function(s) s$text, character(1))
  attr(out, "pct.style") <- pct_style
  desp_store_output(out, OutDs, env)
}

grid_names <- function(grid) {
  sub("_ORD$", "", names(grid$ord))
}
