# Row / column / variable mapping ----------------------------------------
# R equivalent of %varfmtmap, %create_varfmt_fullmapping, %create_dmy and
# %mapping_dsvars from despmacros.sas.
#
# ORD numbering scheme of the SAS macros (kept verbatim):
#   RowVars  j-th variable : (100 + j) * 1000 + level ORD
#   ColVars  j-th variable : (200 + j) * 1000 + level ORD
#   VarLists               : VarOrder * 10000 + level ORD
#   generated Missing level: base + 888;  generated Total level: base + 999
#   summary Total column   : ORD 299999 (several ColVars + IncMissCol = "Y")
# GROUP_ORD is floor(LSTVAR_ORD / 10000) * 10000, i.e. one group per VarLists
# entry for display breaks.
#
# Order of functions below:
#   level tables -> slot tables -> grid -> role description ->
#   row blocks -> record expansion -> cell counting

# ---- level tables ---------------------------------------------------------

# Level table (VALUE / DECODE / ORD) for one variable.  When the format is not
# present in the StatFormat registry the levels are derived from the data.
desp_level_tab <- function(data, var, fmt, warn = TRUE) {
  tab <- desp_format_table(fmt)
  vals <- desp_as_key(data[[var]])
  # NA and blank values are ordinary SAS missing values, not unmapped codes:
  # they never warn and never become data-derived levels.
  present <- unique(vals[!is.na(vals) & nzchar(trimws(vals))])
  if (is.null(tab)) {
    u <- sort(present)
    if (warn) {
      desp_warn("Format `", fmt, "` (variable ", var,
                ") not found in the format catalog; levels derived from the data.")
    }
    return(data.frame(VALUE = u, DECODE = u, ORD = as.numeric(seq_along(u)),
                      stringsAsFactors = FALSE))
  }
  unmapped <- setdiff(present, tab$VALUE)
  if (length(unmapped)) {
    if (isTRUE(desp_opt("lenient_levels"))) {
      # keep unmapped values as extra levels after the defined ones
      extra <- sort(unmapped)
      tab <- rbind(tab, data.frame(VALUE = extra, DECODE = extra,
                                   ORD = max(tab$ORD) + seq_along(extra),
                                   stringsAsFactors = FALSE))
      desp_warn("Variable ", var, ": value(s) ", paste(extra, collapse = " "),
                " not defined in format ", fmt, "; kept as extra levels.")
    } else {
      desp_warn("Variable ", var, ": value(s) ", paste(unmapped, collapse = " "),
                " not mapped in format ", fmt, "; treated as missing.")
    }
  }
  tab
}

# ORD of every data value; values not mapped to a level give NA.
desp_ord_of <- function(x, tab) {
  tab$ORD[match(desp_as_key(x), tab$VALUE)]
}

# Format name mapped to a variable in VarFmts, or NULL when the variable has
# no mapping there.
desp_var_fmt <- function(fmts, var) {
  hit <- fmts[toupper(var)]
  if (!length(hit) || is.na(hit)) return(NULL)
  unname(hit)
}

# ORD given to values that are not mapped to any level (uncoded / extra):
# one past the highest level ORD.  Works for an empty level table as well.
desp_uncode_ord <- function(tab) {
  (if (length(tab$ORD)) max(tab$ORD) else 0) + 1000
}

# ---- slot tables ----------------------------------------------------------

# ORD slots of one variable, including the generated Missing (+888) and Total
# (+999) pseudo levels of %create_varfmt_fullmapping.
desp_slots <- function(tab, base, miss = FALSE, total = FALSE) {
  ord <- base + tab$ORD
  dec <- tab$DECODE
  if (miss) {
    ord <- c(ord, base + 888)
    dec <- c(dec, desp_opt("miss_str"))
  }
  if (total) {
    ord <- c(ord, base + 999)
    dec <- c(dec, desp_opt("total_str"))
  }
  data.frame(ORD = as.numeric(ord), DECODE = dec, stringsAsFactors = FALSE)
}

# Concatenated slot tables of a set of variables, keeping the variable each
# slot belongs to (used for column headers and row labels).
desp_slot_table <- function(role, miss = FALSE, total = FALSE, labels = NULL) {
  if (!length(role$vars)) {
    return(data.frame(ORD = numeric(0), DECODE = character(0), VAR = character(0),
                      LABEL = character(0), stringsAsFactors = FALSE))
  }
  parts <- lapply(seq_along(role$vars), function(j) {
    s <- desp_slots(role$tab[[j]], role$base[j], miss = miss, total = total)
    # rep() keeps the frame valid when the level table has no rows
    s$VAR <- rep(role$vars[j], nrow(s))
    s$LABEL <- rep(if (is.null(labels)) role$vars[j] else labels[j], nrow(s))
    s
  })
  out <- do.call(rbind, parts)
  out[order(out$ORD), , drop = FALSE]
}

# Fallback slot table when no ColVars are requested: a single Total column.
desp_total_slot <- function(slots) {
  if (nrow(slots)) return(slots)
  data.frame(ORD = 1, DECODE = desp_opt("total_str"), VAR = "", LABEL = "",
             stringsAsFactors = FALSE)
}

# Summary Total column (ORD 299999) appended to the column slots when several
# ColVars are used with IncMissCol = "Y".  Every record is counted once in
# this column, i.e. it is the overall (across all ColVars levels) total.
desp_summary_slot <- function(slots) {
  s <- data.frame(ORD = 299999, DECODE = desp_opt("total_str"),
                  VAR = "COL_TOTAL", LABEL = "COL_TOTAL",
                  stringsAsFactors = FALSE)
  out <- rbind(slots, s)
  out[order(out$ORD), , drop = FALSE]
}

# ---- grid and role description --------------------------------------------

desp_key <- function(df) {
  if (is.null(df) || !ncol(df)) return(rep("", 1L))
  do.call(paste, c(unname(as.list(df)), sep = "\r"))
}

# Cartesian product of the level slots of several row variables, ordered the
# way proc report / the RTF layer expects (first variable varies slowest).
desp_grid <- function(slots, vars) {
  sizes <- vapply(slots, function(s) nrow(s), integer(1))
  if (!length(sizes)) {
    return(list(ord = data.frame(), decode = data.frame(), key = ""))
  }
  total <- prod(sizes)
  if (total > 2e5) {
    desp_stop("Too many RowVars combinations (", total,
              "); simplify RowVars or use subsets of the data.")
  }
  idx <- expand.grid(lapply(sizes, seq_len), KEEP.OUT.ATTRS = FALSE,
                     stringsAsFactors = FALSE)
  ord <- as.data.frame(lapply(seq_along(slots), function(j) slots[[j]]$ORD[idx[[j]]]),
                       stringsAsFactors = FALSE)
  names(ord) <- paste0(vars, "_ORD")
  dec <- as.data.frame(lapply(seq_along(slots), function(j) slots[[j]]$DECODE[idx[[j]]]),
                       stringsAsFactors = FALSE)
  names(dec) <- paste0(vars, "_DECODE")
  list(ord = ord, decode = dec, key = desp_key(ord))
}

# Build the role description used by the three table generators.
# Each role carries the resolved variables, their ORD base and their level
# tables; `lst` additionally holds the VarOrder bases and display labels.
desp_roles <- function(data, RowVars, ColVars, VarLists, VarFmts, VarLabels, VarOrder,
                       lst_formats = TRUE) {
  RowVars <- desp_split_ws(RowVars)
  ColVars <- desp_split_ws(ColVars)
  VarLists <- desp_split_ws(VarLists)
  RowVars <- desp_resolve_vars(data, RowVars, "RowVars")
  ColVars <- desp_resolve_vars(data, ColVars, "ColVars")
  VarLists <- desp_resolve_vars(data, VarLists, "VarLists")

  # Every variable that needs a format must appear in VarFmts.  means() passes
  # lst_formats = FALSE because its VarLists are continuous (no levels).
  map <- desp_parse_varfmts(VarFmts)
  all_vars <- unique(c(RowVars, ColVars, if (lst_formats) VarLists else character(0)))
  missing_fmt <- all_vars[!toupper(all_vars) %in% names(map)]
  if (length(missing_fmt)) {
    desp_stop("ERROR: ", paste(missing_fmt, collapse = " "),
              " not exist in VarFmts mapping.")
  }
  fmt_of <- function(v) map[[toupper(v)]]

  # VarOrder: one numeric position per VarLists entry, default 1..n.
  ord_of_var <- if (length(VarLists)) {
    if (is.null(VarOrder) || !length(VarOrder)) seq_along(VarLists)
    else {
      vo <- suppressWarnings(as.numeric(VarOrder))
      if (anyNA(vo) || length(vo) != length(VarLists)) {
        desp_stop("ERROR: VarOrder should hold ", length(VarLists),
                  " numbers matching VarLists.")
      }
      vo
    }
  } else {
    numeric(0)
  }

  # VarLabels: pipe separated; a blank label falls back to the variable label
  # or the variable name.
  labels <- character(0)
  if (length(VarLists)) {
    labels <- desp_split_pipe(VarLabels)
    length(labels) <- length(VarLists)
    for (j in seq_along(VarLists)) {
      if (is.na(labels[j]) || !nzchar(labels[j])) {
        lbl <- attr(data[[VarLists[j]]], "label")
        labels[j] <- if (is.null(lbl)) VarLists[j] else lbl
      }
    }
  }

  list(
    row = list(
      vars = RowVars,
      base = (100 + seq_along(RowVars)) * 1000,
      tab = lapply(RowVars, function(v) desp_level_tab(data, v, fmt_of(v)))
    ),
    col = list(
      vars = ColVars,
      base = (200 + seq_along(ColVars)) * 1000,
      tab = lapply(ColVars, function(v) desp_level_tab(data, v, fmt_of(v)))
    ),
    lst = list(
      vars = VarLists,
      base = ord_of_var * 10000,
      order = ord_of_var,
      label = labels,
      tab = if (lst_formats) {
        lapply(VarLists, function(v) desp_level_tab(data, v, fmt_of(v)))
      } else {
        vector("list", length(VarLists))
      }
    )
  )
}

# ---- row blocks -----------------------------------------------------------

# rowwise ORD matrix of the row variables (records that do not map to a level
# stay NA and are dropped by the caller).
desp_row_ords <- function(data, role) {
  if (!length(role$vars)) {
    return(data.frame(.rk = seq_len(nrow(data))))
  }
  out <- lapply(seq_along(role$vars), function(j) {
    role$base[j] + desp_ord_of(data[[role$vars[j]]], role$tab[[j]])
  })
  names(out) <- role$vars
  as.data.frame(out, stringsAsFactors = FALSE)
}

# Row blocks shared by ratio(), means() and event(): the slot list, the full
# grid of row combinations, the number of grid rows R and the 1-based grid row
# (.rk) of every input record.  Records whose RowVars value does not map to a
# level get NA and are dropped by the callers.
desp_row_block <- function(data, role) {
  slots <- lapply(seq_along(role$row$vars), function(j) {
    desp_slots(role$row$tab[[j]], role$row$base[j])
  })
  grid <- desp_grid(slots, role$row$vars)
  R <- if (nrow(grid$ord)) nrow(grid$ord) else 1L
  rk <- if (!length(role$row$vars)) {
    rep(1L, nrow(data))
  } else {
    match(desp_key(desp_row_ords(data, role$row)), grid$key)
  }
  if (anyNA(rk)) {
    desp_warn(sum(is.na(rk)), " record(s) dropped: RowVars value not mapped to a level.")
  }
  list(slots = slots, grid = grid, R = R, rk = rk)
}

# ---- record level expansion -----------------------------------------------

# Record level expansion for the VarLists variables: one row per
# (record, variable, level-slot).  Built from plain integer vectors and
# wrapped in a data frame once (no rbind of per-variable frames).
desp_lst_records <- function(data, role, miss, total) {
  if (!length(role$vars)) return(NULL)
  n <- nrow(data)
  idx <- seq_len(n)
  parts <- lapply(seq_along(role$vars), function(j) {
    o <- desp_ord_of(data[[role$vars[j]]], role$tab[[j]])
    ord <- role$base[j] + o
    if (miss) ord[is.na(o)] <- role$base[j] + 888
    keep <- !is.na(ord)
    i <- idx[keep]
    ord <- ord[keep]
    if (total) {
      i <- c(i, idx)
      ord <- c(ord, rep(role$base[j] + 999, n))
    }
    list(i = i, ord = ord)
  })
  data.frame(i = unlist(lapply(parts, `[[`, "i"), use.names = FALSE),
             ord = unlist(lapply(parts, `[[`, "ord"), use.names = FALSE))
}

# Record level expansion for the ColVars variables.  With `summary = TRUE`
# (several ColVars and IncMissCol = "Y") every record is also emitted once
# for the summary Total column (ORD 299999).
desp_col_records <- function(data, role, miss, total, summary = FALSE) {
  n <- nrow(data)
  idx <- seq_len(n)
  if (!length(role$vars)) {
    # no ColVars: every record belongs to the single ORD 1 (Total) column
    return(data.frame(i = idx, ord = rep(1, n)))
  }
  parts <- lapply(seq_along(role$vars), function(j) {
    o <- desp_ord_of(data[[role$vars[j]]], role$tab[[j]])
    ord <- role$base[j] + o
    if (miss) ord[is.na(o)] <- role$base[j] + 888
    keep <- !is.na(ord)
    i <- idx[keep]
    ord <- ord[keep]
    if (total) {
      i <- c(i, idx)
      ord <- c(ord, rep(role$base[j] + 999, n))
    }
    list(i = i, ord = ord)
  })
  if (summary) {
    parts[[length(parts) + 1L]] <- list(i = idx, ord = rep(299999, n))
  }
  data.frame(i = unlist(lapply(parts, `[[`, "i"), use.names = FALSE),
             ord = unlist(lapply(parts, `[[`, "ord"), use.names = FALSE))
}

# ---- cell counting --------------------------------------------------------

# Dense group ids of rows defined by several equal-length code vectors.
# Rows with equal values in every component share an id; ids are numbered in
# order of first appearance (the same order unique(paste(...)) produces) and
# `first` holds the first row position of every group.  Radix ordering of the
# numeric code vectors is much faster than building and hashing string keys.
desp_group_id <- function(comps) {
  n <- length(comps[[1L]])
  if (!n) return(list(id = integer(0), first = integer(0)))
  o <- if (length(comps) == 1L) {
    order(comps[[1L]], method = "radix")
  } else {
    do.call(order, c(comps, list(method = "radix")))
  }
  new_group <- rep(FALSE, n)
  new_group[1L] <- TRUE
  if (n > 1L) {
    for (v in comps) {
      sv <- v[o]
      d <- sv[-1L] != sv[-n]
      if (anyNA(d)) {
        # NA equals NA here (they form one group), NA differs from values
        na_a <- is.na(sv[-1L])
        na_b <- is.na(sv[-n])
        d[is.na(d)] <- na_a[is.na(d)] != na_b[is.na(d)]
      }
      new_group[-1L] <- new_group[-1L] | d
    }
  }
  starts <- which(new_group)
  first_sorted <- o[starts]
  by_first <- order(first_sorted)
  remap <- integer(length(starts))
  remap[by_first] <- seq_along(starts)
  id <- integer(n)
  id[o] <- remap[cumsum(new_group)]
  list(id = id, first = first_sorted[by_first])
}

# All matching (x, y) row pairs of two record-indexed tables, joined on the
# record number.  Both indices are integer record ids in 1..n; the join is a
# linear counting-sort expansion instead of merge(by = "i"), which is much
# faster and keeps column names untouched.
desp_record_pairs <- function(x_i, y_i, n) {
  if (!length(x_i) || !length(y_i)) {
    return(list(x = integer(0), y = integer(0)))
  }
  oy <- order(y_i, method = "radix")
  cnt <- tabulate(y_i, nbins = n)
  end <- cumsum(cnt)
  start <- end - cnt + 1L
  k <- cnt[x_i]
  keep <- k > 0L
  x_rows <- which(keep)
  list(x = rep(x_rows, k[keep]),
       y = oy[sequence(k[keep]) + rep(start[x_i[keep]] - 1L, k[keep])])
}

# Count records per (row combination, VarList slot, ColVar slot).
#   lst_rec / col_rec : data frames with columns i (record) and ord
#   rk                : row combination index of every record (1..R)
# Returns the C x L x R count array.
desp_count_array <- function(lst_rec, col_rec, rk, lst_slots, col_slots, R) {
  L <- nrow(lst_slots)
  C <- nrow(col_slots)
  li <- match(lst_rec$ord, lst_slots$ORD)
  ci <- match(col_rec$ord, col_slots$ORD)
  ok_l <- !is.na(li)
  ok_c <- !is.na(ci)
  pairs <- desp_record_pairs(lst_rec$i[ok_l], col_rec$i[ok_c], length(rk))
  r <- rk[lst_rec$i[ok_l][pairs$x]]
  keep <- !is.na(r)
  # flatten (row block, level, column) into one integer bin and tabulate
  key <- as.integer(((r[keep] - 1) * L + (li[ok_l][pairs$x][keep] - 1)) * C +
                      ci[ok_c][pairs$y][keep])
  array(tabulate(key, nbins = R * L * C), dim = c(C, L, R))
}
