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
# Vectorised: the denominator for (ci, li, r) is den_mat[ci, r], so every
# column of den_mat is repeated L times along the level dimension.
desp_pct_array <- function(n_arr, den_mat, L, C) {
  den <- array(den_mat[, rep(seq_len(ncol(den_mat)), each = L), drop = FALSE],
               dim = dim(n_arr))
  pct_arr <- n_arr * 100 / den
  pct_arr[is.na(den) | den == 0] <- NA_real_
  pct_arr
}

# Denominators shared by ratio() and event().
# Returns a C x R matrix aligned with the numerator columns: row ci holds the
# denominator of column `col_slots` ci in every row block.
desp_denominator <- function(DenDs, DenRowVars, DenColVars, VarFmts, flags, grid, R,
                             col_slots, summary = FALSE) {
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
  Cn <- nrow(den_slots)
  ci <- match(den_rec$ord, den_slots$ORD)
  rk <- den_rk[den_rec$i]
  keep <- !is.na(ci) & !is.na(rk)
  counts <- tabulate(as.integer((rk[keep] - 1) * Cn + ci[keep]), nbins = R * Cn)
  den_arr <- array(counts, dim = c(Cn, R))

  # ---- 3. align denominator columns with the numerator columns -----------
  # The summary Total column (ORD 299999) has no counterpart in den_slots; its
  # denominator is filled in step 4 from all denominator records.
  is_tot <- summary & col_slots$ORD == 299999
  map <- match(col_slots$ORD, den_slots$ORD)
  map[is_tot] <- NA
  if (Cn == 1L) {
    # A single denominator column (Total) serves every numerator column.
    map[] <- 1L
  } else if (anyNA(map[!is_tot])) {
    if (nrow(den_slots) == nrow(col_slots)) {
      desp_warn("DenColVars and ColVars generate different column keys; ",
                "denominators matched by position.")
      map <- seq_len(nrow(col_slots))
      map[is_tot] <- NA
    } else {
      desp_warn("No denominator found for some columns; their percentage is missing.")
    }
  }
  out <- matrix(NA_real_, nrow = nrow(col_slots), ncol = R)
  ok <- !is.na(map)
  if (any(ok)) out[ok, ] <- den_arr[map[ok], , drop = FALSE]

  # ---- 4. summary Total column: all denominator records in the block ------
  # The summary column (ORD 299999) counts every record once regardless of
  # DenColVars, so its denominator is the total number of denominator records
  # in each row block.
  if (any(is_tot)) {
    tot <- tabulate(den_rk[!is.na(den_rk)], nbins = R)
    out[is_tot, ] <- matrix(tot, nrow = sum(is_tot), ncol = R, byrow = TRUE)
  }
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

# Highest non-missing denominator of every column (the N reported in
# column.info); columns without a denominator report NA.
desp_den_max <- function(den_mat) {
  vapply(seq_len(nrow(den_mat)), function(ci) {
    v <- den_mat[ci, ]
    if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE)
  }, numeric(1))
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
  lstvar_ord <- lst_slots$ORD[li_idx]
  lstvar_label <- lst_slots$LABEL[li_idx]
  lstvar_decode <- lst_slots$DECODE[li_idx]

  # ---- 1. format the values of every column once -------------------------
  # NOBS / EVENT / PCT and the percentage vector do not depend on the style,
  # so they are computed per column before the style loop.
  col_values <- lapply(seq_len(C), function(ci) {
    pvec <- if (is.null(pct_arr)) {
      rep(NA_real_, nrows)
    } else {
      as.vector(pct_arr[ci, , ])
    }
    values <- list(NOBS = desp_fmt_int(as.vector(n_arr[ci, , ])))
    if (!is.null(e_arr)) {
      values$EVENT <- desp_fmt_int(as.vector(e_arr[ci, , ]))
    }
    values$PCT <- desp_fmt_pct(pvec, pct_style)
    list(values = values, pct = pvec)
  })

  # ---- 2. fill every style block with text -------------------------------
  blocks <- vector("list", length(style))
  for (s in seq_along(style)) {
    tpl <- style[[s]]$key
    if (!nzchar(tpl)) tpl <- "-"
    cells <- matrix(NA_character_, nrow = nrows, ncol = C)
    for (ci in seq_len(C)) {
      cv <- col_values[[ci]]
      x <- rep(tpl, nrows)
      # Replace only the statistics present in the template.  PCT is filled
      # after NOBS/EVENT so "(%)" tokens never clash.
      for (k in names(cv$values)) x <- desp_fill_vec(x, k, cv$values[[k]])
      # Missing denominator: ratio keeps just the count without "(%)",
      # event shows 0.
      miss <- is.na(cv$pct)
      if (any(miss)) {
        if (kind == "event") {
          x[miss] <- "0"
        } else {
          y <- gsub("[[:space:]]*\\(\\)", "", x[miss])
          x[miss] <- gsub("[[:space:]]+", " ", trimws(y))
        }
      }
      cells[, ci] <- x
    }

    # ---- 3. block skeleton: row block, level and style row ---------------
    # rep() keeps the frame valid when there are no rows (0-row input).
    block <- data.frame(
      .rk = row_idx,
      .li = li_idx,
      LSTVAR_ORD = lstvar_ord,
      LSTVAR_LABEL = lstvar_label,
      LSTVAR_DECODE = lstvar_decode,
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
  attr(out, "column.info") <- desp_column_info(col_slots, desp_den_max(den_mat))
  attr(out, "row.style") <- vapply(style, function(s) s$text, character(1))
  attr(out, "pct.style") <- pct_style
  desp_store_output(out, OutDs, env)
}

grid_names <- function(grid) {
  sub("_ORD$", "", names(grid$ord))
}
