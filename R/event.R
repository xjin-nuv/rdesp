# event() -----------------------------------------------------------------
# Event occurrence tables; R equivalent of the SAS %event macro.
#
# Pipeline:
#   1. arguments and validation        hierarchy is character/factor, K levels
#   2. roles and row blocks            RowVars blocks, ColVars column groups
#   3. hierarchy codes                 ORD + decode per record and level,
#                                      unknown/missing values become "Not coded"
#   4. sort codes                      SortLists variables (default: hierarchy)
#   5. RankVar de-duplication          keep one record per subject, path, column
#   6. aggregation                     count subjects (N) and events (E) at the
#                                      overall row (k = 0) and every level k
#   7. sorting                         hierarchy order, uncoded row position,
#                                      FREQ/EVENT count keys, SortLists keys
#   8. percentages and output          percentage of the denominator subjects

# Parse SortLists: "SOC PT | freqo" or "SOC PT | event1".
# Returns the sort variables and the upper-cased frequency keys.
desp_sort_lists <- function(SortLists, VarLists) {
  if (is.null(SortLists) || !length(SortLists) ||
      !nzchar(paste(SortLists, collapse = ""))) {
    return(list(vars = VarLists, keys = character(0)))
  }
  parts <- strsplit(paste(SortLists, collapse = "|"), "|", fixed = TRUE)[[1L]]
  vars <- desp_split_ws(parts[1L])
  keys <- if (length(parts) > 1L) desp_split_ws(parts[2L]) else character(0)
  # FREQ*/EVENT* keywords may also be written among the variables
  is_key <- grepl("^(FREQ[0-9]|FREQO|EVENT[0-9]|EVENTO)$", toupper(vars))
  if (any(is_key)) {
    keys <- c(keys, vars[is_key])
    vars <- vars[!is_key]
  }
  if (!length(vars)) vars <- VarLists
  if (length(vars) != length(VarLists)) {
    desp_stop("ERROR: number of variables in SortLists should match VarLists.")
  }
  list(vars = vars, keys = toupper(keys))
}

# Numeric ORD and display decode of every record at every hierarchy level.
# Unknown values get ORD = max(ORD) + 1000 and keep their own text; missing
# values are first replaced by the uncoded string ("Not coded"), so they are
# reported on an "uncoded" row that can be placed TOP or BOTTOM.
desp_event_hierarchy <- function(data, hier, tabs, uncode_str) {
  K <- length(hier)
  ev_ord <- vector("list", K)
  ev_dec <- vector("list", K)
  ev_val <- vector("list", K)
  for (j in seq_len(K)) {
    tab <- tabs[[j]]
    val <- desp_as_key(data[[hier[j]]])
    val[is.na(val)] <- uncode_str
    o <- match(val, tab$VALUE)
    dec <- tab$DECODE[o]
    o[is.na(o)] <- desp_uncode_ord(tab)
    dec[is.na(dec)] <- val[is.na(dec)]
    ev_val[[j]] <- val
    ev_ord[[j]] <- o
    ev_dec[[j]] <- dec
  }
  list(ord = ev_ord, dec = ev_dec, val = ev_val)
}

# ORD codes of the SortLists variables.  When they are the same variables as
# the hierarchy, the hierarchy codes already serve as sort codes.  Variables
# without a format in VarFmts use levels derived from the data (no warning).
desp_event_sort_ords <- function(data, sort_vars, hier, ev_ord, fmts) {
  if (identical(sort_vars, hier)) return(ev_ord)
  K <- length(sort_vars)
  srt_ord <- vector("list", K)
  for (j in seq_len(K)) {
    fmt <- desp_var_fmt(fmts, sort_vars[j])
    tab <- if (is.null(fmt)) {
      desp_level_tab(data, sort_vars[j], NULL, warn = FALSE)
    } else {
      desp_level_tab(data, sort_vars[j], fmt)
    }
    val <- desp_as_key(data[[sort_vars[j]]])
    o <- match(val, tab$VALUE)
    o[is.na(o)] <- desp_uncode_ord(tab)
    srt_ord[[j]] <- o
  }
  srt_ord
}

# Parse ExcludeRankVarValues: a vector of RankVar values, or one string of
# comma / pipe / whitespace separated values (SAS list style).  Blank input
# means no excluded values.
desp_exclude_values <- function(x) {
  if (is.null(x) || !length(x)) return(character(0))
  parts <- trimws(unlist(strsplit(as.character(x), "[[:space:],|]+")))
  parts[nzchar(parts)]
}

# Row key used by RankVar de-duplication.  The SAS %event macro removes
# RankVar from RowVars to build row_ord_ndp_lst, so records of one subject are
# de-duplicated across the RankVar levels even when RowVars contains RankVar
# (e.g. RowVars = "Grade" with RankVar = "Grade"); the surviving record is
# then reported under its own RowVars block.  When RankVar is not among
# RowVars the full row block index rk is used unchanged.
desp_event_dedup_rk <- function(data, role, rk, RankVar) {
  vars <- role$row$vars
  if (!length(vars) || is.null(RankVar) || !length(RankVar) ||
      !nzchar(paste(RankVar, collapse = ""))) {
    return(rk)
  }
  rv_name <- desp_resolve_vars(data, RankVar, "RankVar")[1L]
  keep <- toupper(vars) != toupper(rv_name)
  if (all(keep)) return(rk)
  n <- nrow(data)
  if (any(keep)) {
    # numeric group ids of the remaining RowVars ORD (radix ordering)
    comps <- lapply(which(keep), function(j) {
      role$row$base[j] + desp_ord_of(data[[vars[j]]], role$row$tab[[j]])
    })
    id <- desp_group_id(comps)$id
    return(id)
  }
  rep(1L, n)
}

# RankVar de-duplication context: per-record ranking value (format ORD,
# negated for DESCENDING so that smaller is better), raw value group and the
# ExcludeRankVarValues flag.  Returns NULL when RankVar is not used.
# SAS rankvar_mapping orders by the StatFormat ORD of RankVar; unmapped or
# missing values sort last (largest key).
desp_event_rank_info <- function(data, RankVar, rank_order,
                                 ExcludeRankVarValues, fmts) {
  if (is.null(RankVar) || !length(RankVar) ||
      !nzchar(paste(RankVar, collapse = ""))) {
    return(NULL)
  }
  rv_name <- desp_resolve_vars(data, RankVar, "RankVar")[1L]
  rv <- data[[rv_name]]
  rv_key <- desp_as_key(rv)
  fmt <- desp_var_fmt(fmts, rv_name)
  tab <- if (is.null(fmt)) {
    desp_level_tab(data, rv_name, NULL, warn = FALSE)
  } else {
    desp_level_tab(data, rv_name, fmt)
  }
  rank_val <- desp_ord_of(rv, tab)
  rank_val[is.na(rank_val)] <- -Inf
  if (rank_order == "DESCENDING") rank_val <- -rank_val
  excl <- desp_exclude_values(ExcludeRankVarValues)
  is_excl <- if (!length(excl)) is.na(rv) else !is.na(rv_key) & rv_key %in% excl
  list(value = rank_val, exclude = is_excl,
       group = match(rv_key, unique(rv_key)))
}

# SAS __include_rank_value_ndp: among non-excluded rows keep one record per
# (row key, column, subject, hierarchy prefix, sort prefix), the one with the
# best RankVar order value.
desp_event_include_keep <- function(key_comps, include, rank_val) {
  keep <- rep(FALSE, length(include))
  idx <- which(include)
  if (!length(idx)) return(keep)
  key <- desp_group_id(lapply(key_comps, `[`, idx))$id
  ord <- order(key, rank_val[idx], method = "radix")
  rows <- idx[ord]
  keep[rows] <- !duplicated(key[ord])
  keep
}

# SAS __exclude_rank_value_ndp: excluded rows are de-duplicated per
# (row key, column, subject, hierarchy prefix, sort prefix, raw RankVar value)
# so each excluded RankVar value keeps one record.
desp_event_exclude_keep <- function(key_comps, exclude, rank_group) {
  keep <- rep(FALSE, length(exclude))
  idx <- which(exclude)
  if (!length(idx)) return(keep)
  comps <- c(lapply(key_comps, `[`, idx), list(rank_group[idx]))
  key <- desp_group_id(comps)$id
  keep[idx] <- !duplicated(key)
  keep
}

# Aggregate counts for every hierarchy level k = 0..K.
#   k = 0 : overall "at least one event" row (only when any_row is TRUE)
#   k > 0 : rows of level k, grouped by rk, hierarchy path 1..k and sort path
# The SAS %event macro computes the two counts separately for each level:
#   E (events)  counts every record (__event, no de-duplication);
#   N (subjects) counts the de-duplicated records (__event_ndp):
#     - when RankVar is NULL: one record per (row key, prefix path, column,
#       subject);
#     - when RankVar is given: de-duplication is done on the hierarchy / sort
#       prefix 1..k, and the row key is RowVars with RankVar removed (SAS
#       row_ord_ndp_lst), picking the best RankVar value; excluded RankVar
#       values keep one record per value and are never ranked away.
# Each result element holds the C x n_rows matrices N (subjects) and E
# (events), the row level / label, and the ORD vectors of its rows.
desp_event_levels <- function(base, subj, C, K, any_row, ev_ord, srt_ord,
                              ev_dec, ev_val, uncode_str, AnyRowTxt, indent,
                              rk_dedup = NULL, rank_info = NULL) {
  # no records survive: no level rows can be observed
  if (!nrow(base)) return(list())
  levels_res <- vector("list", K + 1L)
  from <- if (any_row) 0L else 1L

  # Subset the per-record code vectors once; deeper levels are appended to
  # the grouping components as the loop walks down the hierarchy.
  i <- base$i
  ev_at <- lapply(ev_ord, `[`, i)
  srt_at <- lapply(srt_ord, `[`, i)
  same_srt <- identical(srt_ord, ev_ord)
  dec_at <- lapply(ev_dec, `[`, i)
  val_at <- lapply(ev_val, `[`, i)
  subj_base <- match(subj[i], unique(subj))
  subj_base[is.na(subj_base)] <- 0L
  rk_base <- if (is.null(rk_dedup)) base$rk else rk_dedup[i]
  rank_val <- if (!is.null(rank_info)) rank_info$value[i]
  is_excl <- if (!is.null(rank_info)) rank_info$exclude[i]
  rank_group <- if (!is.null(rank_info)) rank_info$group[i]
  path_ev <- list()
  path_srt <- list()

  for (k in from:K) {
    if (k > 0L) {
      path_ev[[length(path_ev) + 1L]] <- ev_at[[k]]
      if (!same_srt) path_srt[[length(path_srt) + 1L]] <- srt_at[[k]]
    }
    path <- c(path_ev, path_srt)

    # output rows always come from all records (groups with E > 0 exist even
    # if every record was de-duplicated away for N)
    grp <- desp_group_id(c(list(base$rk), path))
    gi <- grp$id
    first <- grp$first
    ng <- length(first)
    nb <- ng * C

    # E: all records in the group
    e_arr <- array(tabulate((gi - 1L) * C + base$ci, nbins = nb), dim = c(C, ng))

    # N: de-duplicated records
    if (is.null(rank_info)) {
      # one record per (group, column, subject)
      o <- order(gi, base$ci, subj_base, method = "radix")
      sg <- gi[o]
      sc <- base$ci[o]
      ss <- subj_base[o]
      new_subj <- c(TRUE, if (length(o) > 1L) {
        (sg[-1L] != sg[-length(sg)]) | (sc[-1L] != sc[-length(sc)]) |
          (ss[-1L] != ss[-length(ss)])
      } else logical(0))
      n_arr <- array(tabulate((sg[new_subj] - 1L) * C + sc[new_subj], nbins = nb),
                     dim = c(C, ng))
    } else {
      key_comps <- c(list(rk_base, base$ci, subj_base), path)
      keep <- desp_event_include_keep(key_comps, !is_excl, rank_val) |
        desp_event_exclude_keep(key_comps, is_excl, rank_group)
      n_arr <- array(tabulate((gi[keep] - 1L) * C + base$ci[keep], nbins = nb),
                     dim = c(C, ng))
    }

    label <- if (k == 0L) {
      rep(AnyRowTxt, ng)
    } else {
      paste0(strrep(" ", (k - 1L) * indent), dec_at[[k]][first])
    }
    # ORD / sort codes of all K variables; absent deeper levels are NA
    ords <- lapply(seq_len(K), function(j) {
      if (j <= k) ev_at[[j]][first] else rep(NA_real_, ng)
    })
    sorts <- lapply(seq_len(K), function(j) {
      if (j <= k) srt_at[[j]][first] else rep(NA_real_, ng)
    })
    uncode <- if (k == 0L) rep(FALSE, ng) else val_at[[k]][first] == uncode_str
    levels_res[[k + 1L]] <- list(rk = base$rk[first], level = k, label = label,
                                 N = n_arr, E = e_arr, ords = ords, sorts = sorts,
                                 uncode = uncode)
  }
  levels_res[!vapply(levels_res, is.null, logical(1))]
}

# Stack the per-level results into the flat row table plus N / E matrices.
desp_event_rows <- function(levels_res, K, C) {
  if (!length(levels_res)) {
    # empty input: a 0-row table with the same columns as below
    rows <- data.frame(rk = integer(0), level = integer(0),
                       label = character(0), uncode = logical(0),
                       stringsAsFactors = FALSE)
    for (j in seq_len(K)) {
      rows[[paste0("o", j)]] <- numeric(0)
      rows[[paste0("s", j)]] <- numeric(0)
    }
    return(list(rows = rows,
                Nmat = matrix(numeric(0), nrow = C, ncol = 0L),
                Emat = matrix(numeric(0), nrow = C, ncol = 0L)))
  }
  rows <- do.call(rbind, lapply(levels_res, function(r) {
    data.frame(rk = r$rk, level = r$level, label = r$label, uncode = r$uncode,
               stringsAsFactors = FALSE)
  }))
  for (j in seq_len(K)) {
    rows[[paste0("o", j)]] <- unlist(lapply(levels_res, function(r) r$ords[[j]]))
    rows[[paste0("s", j)]] <- unlist(lapply(levels_res, function(r) r$sorts[[j]]))
  }
  list(rows = rows,
       Nmat = do.call(cbind, lapply(levels_res, function(r) r$N)),
       Emat = do.call(cbind, lapply(levels_res, function(r) r$E)))
}

# Build and apply the multi-column sort order of the output rows.
#   * row block, then per hierarchy level j (1..K):
#       - position of the "Not coded" row (TOP = -1 / BOTTOM = 1) inside
#         level j; ancestors (level < j) sort before their children (-Inf)
#       - one key per FREQ*/EVENT* keyword: minus the count of the closest
#         ancestor row (descending; rows without a count sort last, -Inf)
#       - the SortLists code of level j
#   * finally the hierarchy level itself
desp_event_order <- function(rows, Nmat, Emat, keys, col_slots, C, K, uncode_pos) {
  # Resolve which column each FREQn / EVENTn key refers to.
  sort_ci <- if (!length(keys)) integer(0) else {
    vapply(keys, function(k) {
      pos <- sub("^(FREQ|EVENT)", "", k)
      if (identical(pos, "O")) return(which.max(col_slots$ORD))
      i <- suppressWarnings(as.integer(pos))
      if (is.na(i) || i < 1L || i > C) {
        desp_warn("SortLists key ", k, " out of range, column 1 used instead.")
        return(1L)
      }
      i
    }, integer(1))
  }

  ord_cols <- list(rows$rk)
  # full hierarchy path of a row, used to look up ancestor counts
  path_of <- function(depth) {
    do.call(paste, c(list(rows$rk),
                     lapply(seq_len(depth), function(z) rows[[paste0("o", z)]]),
                     sep = "\r"))
  }
  for (j in seq_len(K)) {
    # the uncoded ("Not coded") row is always first or last within its level,
    # whether or not a frequency sort was requested; this key precedes the
    # frequency keys and the level's own ORD so it overrides both, while
    # ancestors (level < j) keep sorting before their children
    ord_cols[[length(ord_cols) + 1L]] <-
      ifelse(rows$uncode & rows$level == j,
             if (uncode_pos == "BOTTOM") 1 else -1,
             ifelse(rows$level < j, -Inf, 0))
    if (length(keys)) {
      # count of the level-j row that is an ancestor of each row
      lvl_j <- rows$level == j
      hit <- rows$level >= j
      path <- path_of(j)
      for (ki in seq_along(keys)) {
        cnt <- if (grepl("^EVENT", keys[ki])) Emat[sort_ci[ki], ] else Nmat[sort_ci[ki], ]
        vals <- rep(Inf, nrow(rows))
        if (any(lvl_j)) {
          map <- stats::setNames(cnt[lvl_j], path[lvl_j])
          v <- unname(map[path])
          v[is.na(v)] <- Inf
          vals[hit] <- v[hit]
        }
        ord_cols[[length(ord_cols) + 1L]] <- -vals
      }
    }
    ovals <- rows[[paste0("s", j)]]
    ovals[is.na(ovals)] <- -Inf
    ord_cols[[length(ord_cols) + 1L]] <- ovals
  }
  ord_cols[[length(ord_cols) + 1L]] <- rows$level
  do.call(order, ord_cols)
}

#' Event occurrence tables
#'
#' R equivalent of the SAS `%event` macro: counts subjects with at least one
#' event and the number of events, by a hierarchy of variables (typically
#' system organ class and preferred term).
#'
#' @inheritParams ratio
#' @param VarFmts Format mapping for `ColVars` and `RowVars`. `VarLists`
#'   variables do not have to be mapped here (the SAS `%event` macro does not
#'   pass `VarLists` to `%varfmtmap()`): when a hierarchy variable has no
#'   mapping in `VarFmts`, its data values are used directly as levels and
#'   labels. When mapped, the format supplies the decode text and order.
#' @param VarLists Hierarchy of character variables, e.g. `"SOC PT"`. The last
#'   level is used as the displayed row label (indented with `IndentSpace`).
#' @param SortLists Variables giving the sort order of each `VarLists`
#'   variable, optionally followed by `|` and `FREQ`/`EVENT` keywords for
#'   descending frequency or event-count sorting, e.g.
#'   `"SOCCODE PTCODE | freqo"`, `"SOCCODE PTCODE | event1"`.
#' @param NodupVars Variable used to count unique subjects (default
#'   `"USUBJID"`).
#' @param RankVar Variable used to remove duplicate events, e.g. the toxicity
#'   grade. Follows SAS `%event`: the subject count N comes from de-duplicated
#'   records (per hierarchy/sort prefix, one record per subject selected by
#'   `RankVarOrder` on the `RankVar` format ORD), while the event count E still
#'   counts every record. When `RankVar` is also one of `RowVars`, it is
#'   omitted from the de-duplication row key (SAS `row_ord_ndp_lst`), so records
#'   of a subject across its levels are de-duplicated together and the selected
#'   record is reported under its own `RowVars` block (e.g. `RowVars =
#'   "Grade"`, `RankVar = "Grade"` assigns each subject to the highest grade
#'   while E counts all records per grade).
#' @param RankVarOrder `"descending"` (default) or `"ascending"`.
#' @param ExcludeRankVarValues `RankVar` values that are not used to remove
#'   duplicates. Several values may be given as a vector (e.g.
#'   `c("2", "3")`) or as one comma / pipe separated string (e.g. `"2|3"`).
#'   As in SAS, excluded rows are de-duplicated separately per excluded value,
#'   and non-excluded rows are ranked independently of them.
#' @param IncTotalCol `"Y"`/`"N"`. Add a `Total` column.
#' @param IncTotalRow Kept for compatibility with the SAS macro; the total row
#'   of `event()` is driven by `IncAnyRow`.
#' @param IncAnyRow `"Y"`/`"N"`. Add the overall "at least one event" row.
#' @param AnyRowTxt Text of the overall row.
#' @param RowStyle Output style, e.g. `"event"`, `"event1"`, `"event2"`.
#' @param IndentSpace Number of spaces used to indent each hierarchy level.
#' @param UncodePosition `"BOTTOM"` or `"TOP"`: where the unmatched/missing
#'   value row is placed.
#'
#' @return A data frame with the row stratification columns, `LEVEL`, `LABEL`,
#'   `ROW`, `ROWLABEL` and one `COL<j>` column per column group.
#'
#' @examples
#' adae <- data.frame(
#'   USUBJID = c("S1", "S1", "S2", "S3"),
#'   TRT01P = c("TRT 1", "TRT 1", "TRT 1", "Placebo"),
#'   SOC = c("Blood", "Blood", "Skin", "Blood"),
#'   PT = c("Anaemia", "Anaemia", "Rash", "Anaemia")
#' )
#' desp_set_formats(list(
#'   TRTN = c(`1` = "TRT 1", `4` = "Placebo"),
#'   SOCF = c(Blood = "Blood and lymphatic system disorders",
#'            Skin = "Skin and subcutaneous tissue disorders"),
#'   PTF = c(Anaemia = "Anaemia", Rash = "Rash")
#' ))
#' event(adae, VarLists = "SOC PT", ColVars = "TRT01P",
#'       VarFmts = "SOC:SOCF|PT:PTF|TRT01P:TRTN",
#'       SortLists = "SOC PT", RowStyle = "event")
#' @export
event <- function(InDs, OutDs = NULL, VarLists, SortLists = NULL,
                  NodupVars = "USUBJID", RankVar = NULL,
                  RankVarOrder = "descending", ExcludeRankVarValues = NULL,
                  ColVars = NULL, RowVars = NULL, VarFmts = NULL,
                  IncTotalCol = "Y", IncTotalRow = "Y", IncAnyRow = "Y",
                  AnyRowTxt = "At least one TEAE", RowStyle = NULL,
                  PctStyle = NULL, DenDs = NULL, DenColVars = NULL,
                  DenRowVars = NULL, IndentSpace = NULL,
                  UncodePosition = "BOTTOM", Debug = "N") {
  # ---- 1. arguments and validation --------------------------------------
  env <- parent.frame()
  data <- desp_as_data(InDs, env, "InDs")
  if (missing(VarLists) || !length(VarLists) ||
      !nzchar(paste(VarLists, collapse = ""))) {
    desp_stop("ERROR: VarLists not specified.")
  }
  style <- desp_get_style(RowStyle)
  pct_style <- desp_pct_style(PctStyle)
  tot_col <- desp_yn(IncTotalCol, "IncTotalCol")
  any_row <- desp_yn(IncAnyRow, "IncAnyRow")
  indent <- as.integer(IndentSpace %||% desp_opt("indent"))
  uncode_pos <- toupper(trimws(as.character(UncodePosition %||% "BOTTOM")))
  if (!uncode_pos %in% c("BOTTOM", "TOP")) {
    desp_stop("ERROR: UncodePosition can only be BOTTOM or TOP.")
  }
  rank_order <- toupper(trimws(as.character(RankVarOrder %||% "descending")))
  if (!rank_order %in% c("DESCENDING", "ASCENDING")) {
    desp_stop("ERROR: RankVarOrder can only be DESCENDING or ASCENDING.")
  }
  # event() has no Missing column/row; IncTotalRow is accepted for
  # compatibility only (the total row is the IncAnyRow row).
  flags <- list(miss_col = FALSE, tot_col = tot_col,
                miss_row = FALSE, tot_row = FALSE)

  # ---- 2. roles, row blocks and column slots ----------------------------
  # VarLists are raw hierarchy variables and do not have to be listed in
  # VarFmts (only RowVars / ColVars do, cf. the SAS %event macro).
  roles <- desp_roles(data, RowVars, ColVars, VarLists, VarFmts, NULL, NULL,
                      lst_formats = FALSE)
  hier <- roles$lst$vars
  bad <- hier[!vapply(data[hier], function(z) is.character(z) || is.factor(z), logical(1))]
  if (length(bad)) {
    desp_stop("ERROR: VarLists: ", paste(bad, collapse = " "),
              " all variables type should be character, please confirm.")
  }
  K <- length(hier)
  if (K < 1L) desp_stop("ERROR: VarLists not specified.")

  n <- nrow(data)
  uncode_str <- desp_opt("uncode_str")

  rb <- desp_row_block(data, roles)
  grid <- rb$grid
  R <- rb$R
  rk <- rb$rk

  # ---- 3. hierarchy codes and sort codes ---------------------------------
  # When a VarLists variable has a format mapped in VarFmts, that format
  # supplies the display text and ordering; otherwise its levels are derived
  # from the data values themselves (SAS uses the raw values).
  fmts <- desp_parse_varfmts(VarFmts)
  hier_tabs <- lapply(hier, function(v) {
    fmt <- desp_var_fmt(fmts, v)
    if (is.null(fmt)) desp_level_tab(data, v, NULL, warn = FALSE)
    else desp_level_tab(data, v, fmt)
  })
  hc <- desp_event_hierarchy(data, hier, hier_tabs, uncode_str)
  ev_ord <- hc$ord
  ev_dec <- hc$dec
  ev_val <- hc$val

  parsed <- desp_sort_lists(SortLists, hier)
  sort_vars <- desp_resolve_vars(data, parsed$vars, "SortLists")
  srt_ord <- desp_event_sort_ords(data, sort_vars, hier, ev_ord, fmts)

  # ---- 4. column slots ----------------------------------------------------
  col_slots <- desp_total_slot(desp_slot_table(roles$col, FALSE, tot_col))
  C <- nrow(col_slots)
  col_rec <- desp_col_records(data, roles$col, FALSE, tot_col)

  # ---- 5. subject id and record table ------------------------------------
  # NodupVars identifies the counted subject; without it every record counts.
  subj <- if (!is.null(NodupVars) && length(NodupVars) &&
              nzchar(paste(NodupVars, collapse = ""))) {
    v <- desp_resolve_vars(data, NodupVars, "NodupVars")
    desp_as_key(data[[v[1L]]])
  } else {
    as.character(seq_len(n))
  }

  # one row per (record, column slot) with the record's row block and column
  base_i <- col_rec$i
  base_rk <- rk[base_i]
  ci <- match(col_rec$ord, col_slots$ORD)
  keep <- !is.na(base_rk) & !is.na(ci)
  base <- data.frame(i = base_i[keep], rk = base_rk[keep], ci = ci[keep])

  # ---- 6. hierarchy-level RankVar de-duplication -------------------------
  # De-duplication happens per hierarchy level inside desp_event_levels(); the
  # row key ignores RankVar itself (SAS row_ord_ndp_lst), e.g. RowVars = Grade
  # with RankVar = Grade keeps only the record selected by RankVarOrder across
  # all grades.
  rk_dedup <- desp_event_dedup_rk(data, roles, rk, RankVar)
  rank_info <- desp_event_rank_info(data, RankVar, rank_order,
                                    ExcludeRankVarValues, fmts)
  if (desp_yn(Debug, "Debug")) {
    desp_note("[rdesp] event(): ", n, " records, ", nrow(base),
              " record-column rows, ", length(unique(subj[base$i])),
              " distinct NodupVars; RankVar=",
              if (is.null(rank_info)) "none" else as.character(RankVar)[1L])
  }

  # ---- 7. aggregate every hierarchy level --------------------------------
  levels_res <- desp_event_levels(base, subj, C, K, any_row, ev_ord, srt_ord,
                                  ev_dec, ev_val, uncode_str, AnyRowTxt, indent,
                                  rk_dedup = rk_dedup, rank_info = rank_info)
  lr <- desp_event_rows(levels_res, K, C)
  rows <- lr$rows
  Nmat <- lr$Nmat
  Emat <- lr$Emat

  # ---- 8. sort the rows ---------------------------------------------------
  idx <- desp_event_order(rows, Nmat, Emat, parsed$keys, col_slots, C, K, uncode_pos)
  rows <- rows[idx, , drop = FALSE]
  Nmat <- Nmat[, idx, drop = FALSE]
  Emat <- Emat[, idx, drop = FALSE]

  # ---- 9. percentages -----------------------------------------------------
  den_colvars <- if (is.null(DenColVars)) ColVars else DenColVars
  den_mat <- desp_denominator(
    DenDs = if (is.null(DenDs)) data else desp_as_data(DenDs, env, "DenDs"),
    DenRowVars = DenRowVars %||% RowVars,
    DenColVars = den_colvars,
    VarFmts = VarFmts,
    flags = flags,
    grid = grid,
    R = R,
    col_slots = col_slots
  )
  pct_mat <- Nmat * 100 / den_mat[, rows$rk, drop = FALSE]

  # ---- 10. assemble the wide result --------------------------------------
  nr <- nrow(rows)
  # NOBS / EVENT / PCT of each column do not depend on the style
  col_values <- lapply(seq_len(C), function(ci) {
    list(values = list(NOBS = desp_fmt_int(Nmat[ci, ]),
                       EVENT = desp_fmt_int(Emat[ci, ]),
                       PCT = desp_fmt_pct(pct_mat[ci, ], pct_style)),
         miss = is.na(pct_mat[ci, ]))
  })
  blocks <- vector("list", length(style))
  for (s in seq_along(style)) {
    tpl <- style[[s]]$key
    if (!nzchar(tpl)) tpl <- "-"
    cells <- matrix(NA_character_, nrow = nr, ncol = C)
    for (ci in seq_len(C)) {
      cv <- col_values[[ci]]
      x <- rep(tpl, nr)
      for (k in names(cv$values)) x <- desp_fill_vec(x, k, cv$values[[k]])
      # no denominator: show 0 rather than "0 (NA)"
      x[cv$miss] <- "0"
      cells[, ci] <- x
    }
    block <- data.frame(.row = seq_len(nr), ROW = rep(s, nr),
                        ROWLABEL = rep(trimws(style[[s]]$text), nr),
                        stringsAsFactors = FALSE)
    colnames(cells) <- paste0("COL", seq_len(C))
    blocks[[s]] <- cbind(block, as.data.frame(cells, stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, blocks)
  out <- out[order(out$.row, out$ROW), , drop = FALSE]

  # row description: hierarchy level and indented label; RowVars keys in front
  body <- data.frame(LEVEL = rows$level, LABEL = rows$label, stringsAsFactors = FALSE)
  body <- body[out$.row, , drop = FALSE]
  if (ncol(grid$ord)) {
    keys_df <- cbind(as.data.frame(grid$ord[rows$rk, , drop = FALSE], stringsAsFactors = FALSE),
                     as.data.frame(grid$decode[rows$rk, , drop = FALSE], stringsAsFactors = FALSE))
    keys_df <- keys_df[out$.row, , drop = FALSE]
    out <- cbind(keys_df, body, out[, c("ROW", "ROWLABEL", paste0("COL", seq_len(C)))])
  } else {
    out <- cbind(body, out[, c("ROW", "ROWLABEL", paste0("COL", seq_len(C)))])
  }
  rownames(out) <- NULL

  # ---- 11. attributes and OutDs ------------------------------------------
  attr(out, "column.info") <- desp_column_info(col_slots, desp_den_max(den_mat))
  attr(out, "row.style") <- vapply(style, function(s) s$text, character(1))
  attr(out, "pct.style") <- pct_style
  desp_store_output(out, OutDs, env)
}
