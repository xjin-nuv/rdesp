# means() ------------------------------------------------------------------
# Descriptive statistics for continuous variables; R equivalent of the SAS
# %means macro (proc means + proc report layout of the desp macros).
#
# Pipeline:
#   1. arguments and validation       numeric VarLists only
#   2. roles and row blocks           VarLists become the L levels (one per var)
#   3. slots and cells                collect the raw value of every cell
#   4. statistics                     desp_stats_one() per occupied cell
#   5. decimals                       raw precision (+ StatDecim override)
#                                     plus a per-statistic increment
#   6. assemble                       fill StatStyle templates, COL1..COLn

# One set of descriptive statistics, mirroring proc means.
#   n = 1  : quartiles/mean are defined, STD / STERR / CV stay NA
#   n = 0  : everything stays NA (the caller reports NOBS = 0)
# Percentiles use SAS PCTLDEF=5, which equals R quantile(type = 2).
desp_stats_one <- function(v) {
  n <- sum(!is.na(v))
  nmiss <- sum(is.na(v))
  vv <- v[!is.na(v)]
  out <- c(NOBS = n, NMISS = nmiss, MIN = NA_real_, MAX = NA_real_,
           MEAN = NA_real_, P25 = NA_real_, P50 = NA_real_, P75 = NA_real_,
           QRANGE = NA_real_, STD = NA_real_, STERR = NA_real_, CV = NA_real_)
  if (n > 0) {
    out[["MIN"]] <- min(vv)
    out[["MAX"]] <- max(vv)
    out[["MEAN"]] <- mean(vv)
    q <- stats::quantile(vv, c(0.25, 0.5, 0.75), type = 2, names = FALSE)
    out[["P25"]] <- q[1L]
    out[["P50"]] <- q[2L]
    out[["P75"]] <- q[3L]
    out[["QRANGE"]] <- q[3L] - q[1L]
    if (n > 1L) {
      s <- stats::sd(vv)
      out[["STD"]] <- s
      out[["STERR"]] <- s / sqrt(n)
      if (!isTRUE(all.equal(out[["MEAN"]], 0))) out[["CV"]] <- s / out[["MEAN"]] * 100
    }
  }
  out
}

# Number of decimals present in the raw data (capped at desp_defaultMaxDecim).
desp_raw_decim <- function(v) {
  v <- v[!is.na(v)]
  if (!length(v)) return(0L)
  s <- formatC(desp_round(v, desp_opt("max_decim")), format = "f",
               digits = desp_opt("max_decim"), drop0trailing = TRUE)
  s <- trimws(s)
  d <- ifelse(grepl(".", s, fixed = TRUE),
              nchar(sub("^[^.]*\\.", "", s)), 0L)
  as.integer(max(d))
}

# Absolute decimal override coming from the StatDecim sheet (DecimVars).
# DecimVars may be "AGE WEIGHT" (positional against VarLabels) or
# "PARAMCD:PARAMCDFM" (explicit VARNAME lookup in StatDecim).
desp_decim_override <- function(var, var_labels, DecimVars) {
  if (is.null(DecimVars) || !length(DecimVars) ||
      !nzchar(paste(DecimVars, collapse = ""))) {
    return(NA_integer_)
  }
  pairs <- desp_split_ws(DecimVars)
  if (!is.null(var_labels) && length(pairs) == length(var_labels) &&
      !any(grepl(":", pairs, fixed = TRUE))) {
    # positional list: "AGE WEIGHT" style
    hit <- which(toupper(var_labels) == toupper(var))
    if (length(hit)) {
      nm <- toupper(pairs[hit[1L]])
      d <- .rdesp$decim
      sel <- d$VARNAME == nm
      if (any(sel)) return(as.integer(max(d$RAWDECIM[sel], na.rm = TRUE)))
    }
    return(NA_integer_)
  }
  nm <- NA_character_
  for (p in pairs) {
    left <- toupper(trimws(sub(":.*$", "", p)))
    right <- if (grepl(":", p, fixed = TRUE)) toupper(trimws(sub("^[^:]*:", "", p))) else NA_character_
    if (!is.na(right) && left == toupper(var)) {
      nm <- right
      break
    }
    if (is.na(right) && left == toupper(var)) {
      nm <- left
      break
    }
  }
  if (is.na(nm)) return(NA_integer_)
  d <- .rdesp$decim
  sel <- d$VARNAME == nm
  if (!any(sel)) {
    desp_warn("DecimVars: ", nm, " not exists in StatDecim sheet, please confirm.")
    return(NA_integer_)
  }
  as.integer(max(d$RAWDECIM[sel], na.rm = TRUE))
}

# Format one statistic vector at its per-cell number of digits; NA becomes "-".
desp_fmt_fixed <- function(values, digits) {
  out <- rep("-", length(values))
  ok <- !is.na(values)
  for (d in unique(digits[ok])) {
    sel <- ok & digits == d
    out[sel] <- formatC(desp_round(values[sel], d), format = "f", digits = d)
  }
  out
}

# Scatter the statistics of the occupied cells into a C x L x R array.
# `stats` is the result of split(values, key) with numeric keys `keys`; cells
# without any record keep NA.
desp_stat_array <- function(stat, stats, keys, R, L, C) {
  a <- rep(NA_real_, R * L * C)
  a[keys] <- vapply(stats, function(z) z[[stat]], numeric(1))
  array(a, dim = c(C, L, R))
}

# Collect the values of every cell and summarise them with desp_stats_one().
# Long data: one row per (record, VarLists variable); joined with the column
# slots of the record; grouped by (row block, variable, column).
desp_means_stats <- function(data, num_vars, li_of_var, col_slots, col_rec,
                             rk, R, L, C) {
  n <- nrow(data)
  parts <- lapply(seq_along(num_vars), function(j) {
    data.frame(i = seq_len(n), li = rep(li_of_var[j], n),
               value = as.numeric(data[[num_vars[j]]]), stringsAsFactors = FALSE)
  })
  long <- do.call(rbind, parts)
  cell <- merge(long, col_rec, by = "i", sort = FALSE)
  cell$rk <- rk[cell$i]
  cell <- cell[!is.na(cell$rk), , drop = FALSE]
  cell$ci <- match(cell$ord, col_slots$ORD)
  cell <- cell[!is.na(cell$ci), , drop = FALSE]

  # one bin per (column group, variable, row block)
  key <- ((cell$rk - 1) * L + (cell$li - 1)) * C + cell$ci
  splt <- split(cell$value, key)
  stats <- lapply(splt, desp_stats_one)
  keys <- as.numeric(names(splt))

  n_arr <- desp_stat_array("NOBS", stats, keys, R, L, C)
  stat_names <- c("NMISS", "MIN", "MAX", "MEAN", "P25", "P50", "P75",
                  "QRANGE", "STD", "STERR", "CV")
  stat_list <- lapply(stat_names, function(st) {
    desp_stat_array(st, stats, keys, R, L, C)
  })
  names(stat_list) <- stat_names
  # cells that do not exist in the data are reported as 0 observations
  n_arr[is.na(n_arr)] <- 0
  stat_list$NMISS[is.na(stat_list$NMISS)] <- 0
  list(n_arr = n_arr, stat_list = stat_list)
}

#' Descriptive statistics for continuous variables
#'
#' R equivalent of the SAS `%means` macro: `n`, missing, mean, standard
#' deviation, median, quartiles, minimum, maximum, standard error and
#' coefficient of variation per column group.
#'
#' @inheritParams ratio
#' @param VarLists Numeric variables to summarise, e.g. `"AGE WEIGHTBL"`.
#' @param VarLabels Labels of `VarLists`, pipe separated.
#' @param IncTotalCol `"Y"`/`"N"`. Add a `Total` column.
#' @param RowStyle Output style, e.g. `"uni"`, `"uni1"`, `"uni3"`.
#' @param DecimVars Variables whose precision is taken from the StatDecim
#'   sheet, either as `"AGE WEIGHT"` or as `"PARAMCD:PARAMCDFM"`. Variables not
#'   listed keep the precision found in the raw data.
#'
#' @return A data frame with the row stratification columns, `LSTVAR_ORD`,
#'   `LSTVAR_LABEL`, `GROUP_ORD`, `ROW`, `ROWLABEL` and one `COL<j>` column per
#'   column group.
#'
#' @examples
#' adsl <- data.frame(
#'   TRT01PN = rep(c(1, 4), each = 4),
#'   AGE = c(65, 71, 58, 80, 62, 69, 74, 55)
#' )
#' desp_set_formats(list(TRTN = c(`1` = "TRT 1", `4` = "Placebo")))
#' means(adsl, VarLists = "AGE", VarLabels = "Age (years)", ColVars = "TRT01PN",
#'       VarFmts = "TRT01PN:TRTN", RowStyle = "uni")
#' @export
means <- function(InDs, OutDs = NULL, VarLists, VarOrder = NULL, VarLabels = NULL,
                  ColVars = NULL, RowVars = NULL, VarFmts = NULL,
                  IncTotalCol = "N", RowStyle = NULL, DecimVars = NULL,
                  Debug = "N") {
  # ---- 1. arguments and validation --------------------------------------
  env <- parent.frame()
  data <- desp_as_data(InDs, env, "InDs")
  if (missing(VarLists) || !length(VarLists) ||
      !nzchar(paste(VarLists, collapse = ""))) {
    desp_stop("ERROR: VarLists not specified.")
  }
  style <- desp_get_style(RowStyle)
  tot_col <- desp_yn(IncTotalCol, "IncTotalCol")

  # VarLists are continuous variables, so no level tables are needed for them
  # (lst_formats = FALSE); every variable simply becomes one output level.
  roles <- desp_roles(data, RowVars, ColVars, VarLists, VarFmts, VarLabels, VarOrder,
                      lst_formats = FALSE)
  num_vars <- roles$lst$vars
  not_num <- num_vars[!vapply(data[num_vars], is.numeric, logical(1))]
  if (length(not_num)) {
    desp_stop("ERROR: VarLists: ", paste(not_num, collapse = " "),
              " should be numeric, please confirm.")
  }
  if (!length(num_vars)) desp_stop("ERROR: VarLists not specified.")

  # ---- 2. row blocks and slots ------------------------------------------
  rb <- desp_row_block(data, roles)
  grid <- rb$grid
  R <- rb$R
  rk <- rb$rk

  # one "level" per VarLists variable, ordered by VarOrder (LSTVAR_ORD)
  L <- length(num_vars)
  lst_slots <- data.frame(
    ORD = roles$lst$base,
    DECODE = num_vars,
    VAR = num_vars,
    LABEL = roles$lst$label,
    stringsAsFactors = FALSE
  )
  lst_slots <- lst_slots[order(lst_slots$ORD), , drop = FALSE]
  # keep the li index consistent with the sorted slot table
  li_of_var <- match(roles$lst$base, lst_slots$ORD)

  col_slots <- desp_total_slot(desp_slot_table(roles$col, FALSE, tot_col))
  C <- nrow(col_slots)
  col_rec <- desp_col_records(data, roles$col, FALSE, tot_col)

  # ---- 3. cell statistics -----------------------------------------------
  ms <- desp_means_stats(data, num_vars, li_of_var, col_slots, col_rec,
                         rk, R, L, C)
  n_arr <- ms$n_arr
  stat_list <- ms$stat_list

  # ---- 4. decimals -------------------------------------------------------
  # Output decimals = precision of the raw data (or the StatDecim override)
  # plus a statistic specific increment, capped at desp_defaultTotalDecim.
  inc <- desp_opt("stat_decim")
  max_out <- desp_opt("total_decim")
  dec_of <- lapply(seq_along(num_vars), function(j) {
    raw <- desp_decim_override(num_vars[j], roles$lst$vars, DecimVars)
    if (is.na(raw)) raw <- desp_raw_decim(data[[num_vars[j]]])
    raw
  })
  dec_raw <- rep(NA_integer_, L)
  for (j in seq_along(num_vars)) dec_raw[li_of_var[j]] <- dec_of[[j]]
  dec_stat <- lapply(inc, function(i) pmin(dec_raw + i, max_out))

  # ---- 5. assemble the wide result --------------------------------------
  row_idx <- rep(seq_len(R), each = L)
  li_idx <- rep(seq_len(L), times = R)
  blocks <- vector("list", length(style))
  for (s in seq_along(style)) {
    tpl <- style[[s]]$key
    if (!nzchar(tpl)) tpl <- "-"
    cells <- matrix(NA_character_, nrow = R * L, ncol = C)
    for (ci in seq_len(C)) {
      x <- rep(tpl, R * L)
      values <- list(NOBS = desp_fmt_int(as.vector(n_arr[ci, , ])))
      # NMISS is a count like NOBS and is always shown as a plain integer,
      # regardless of the decimal precision of the raw data
      if (grepl("NMISS", tpl, fixed = TRUE)) {
        values$NMISS <- desp_fmt_int(as.vector(stat_list$NMISS[ci, , ]))
      }
      # only fill the statistics whose keyword occurs in this template
      for (stat in setdiff(names(stat_list), "NMISS")) {
        if (!grepl(stat, tpl, fixed = TRUE)) next
        values[[stat]] <- desp_fmt_fixed(as.vector(stat_list[[stat]][ci, , ]),
                                         rep(dec_stat[[stat]], times = R))
      }
      for (k in names(values)) x <- desp_fill_vec(x, k, values[[k]])
      # without a NOBS keyword in the template, empty cells show "-"
      if (!grepl("NOBS", tpl, fixed = TRUE)) {
        zero <- as.vector(n_arr[ci, , ]) == 0
        x[!is.na(zero) & zero] <- "-"
      }
      cells[, ci] <- x
    }

    block <- data.frame(
      .rk = row_idx,
      .li = li_idx,
      LSTVAR_ORD = lst_slots$ORD[li_idx],
      LSTVAR_LABEL = lst_slots$LABEL[li_idx],
      ROW = s,
      ROWLABEL = trimws(style[[s]]$text),
      stringsAsFactors = FALSE
    )
    colnames(cells) <- paste0("COL", seq_len(C))
    blocks[[s]] <- cbind(block, as.data.frame(cells, stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, blocks)
  out <- out[order(out$.rk, out$.li, out$ROW), , drop = FALSE]

  # ---- 6. column order: RowVars keys, LSTVAR*, GROUP_ORD, ROW*, COL* -----
  if (ncol(grid$ord)) {
    out <- cbind(as.data.frame(grid$ord[out$.rk, , drop = FALSE], stringsAsFactors = FALSE),
                 as.data.frame(grid$decode[out$.rk, , drop = FALSE], stringsAsFactors = FALSE),
                 out[, setdiff(names(out), c(".rk", ".li")), drop = FALSE])
  } else {
    out <- out[, setdiff(names(out), c(".rk", ".li")), drop = FALSE]
  }
  out$GROUP_ORD <- floor(out$LSTVAR_ORD / 10000) * 10000
  rownames(out) <- NULL

  key_cols <- if (ncol(grid$ord)) {
    gv <- sub("_ORD$", "", names(grid$ord))
    as.vector(rbind(paste0(gv, "_ORD"), paste0(gv, "_DECODE")))
  } else {
    character(0)
  }
  out <- out[, c(key_cols, "LSTVAR_ORD", "LSTVAR_LABEL", "GROUP_ORD",
                 "ROW", "ROWLABEL", paste0("COL", seq_len(C))), drop = FALSE]

  # ---- 7. attributes and OutDs ------------------------------------------
  # N = number of non-missing observations behind each column (max over rows)
  attr(out, "column.info") <- desp_column_info(
    col_slots,
    vapply(seq_len(C), function(ci) {
      v <- as.vector(n_arr[ci, , ])
      if (all(is.na(v))) NA_integer_ else as.integer(max(v, na.rm = TRUE))
    }, integer(1))
  )
  attr(out, "row.style") <- vapply(style, function(s) s$text, character(1))
  desp_store_output(out, OutDs, env)
}
