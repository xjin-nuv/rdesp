# ratio() -------------------------------------------------------------------
# Frequency / percentage tables; R equivalent of the SAS %ratio macro.
#
# Pipeline (same as the macro):
#   1. arguments and flags          IncMissCol / IncTotalCol / IncMissRow / IncTotalRow
#   2. roles of the variables       RowVars / ColVars / VarLists
#   3. slot tables                  row and column levels incl. Missing / Total
#   4. counts                       n_arr[C, L, R] per (column, level, row block)
#   5. denominators and percentages den_mat[C, R]
#   6. output                       desp_build_output() renders the StatStyle
#                                   rows into COL1..COLn and sets attributes

#' Frequency and percentage tables
#'
#' R equivalent of the SAS `%ratio` macro: counts the frequency of the
#' variables listed in `VarLists` and reports `n (%)` per column group.
#'
#' @param InDs Input data frame, or the name of one.
#' @param OutDs Name of the result dataset. When supplied the result is also
#'   assigned under that name in the calling environment (SAS style);
#'   the data frame is always returned.
#' @param VarLists Variables used to count frequency, e.g. `"SAFFL AGEGRP1"`.
#' @param VarOrder Display order of `VarLists`, e.g. `c(1, 2, 2.1)`.
#'   Decimal values are allowed and simply shift the variable block.
#' @param VarLabels Labels of `VarLists`, pipe separated, e.g.
#'   `"Age Group 1(%)|Weight Group(%)"`.
#' @param ColVars Variables used to stratify columns, e.g. `"TRT01P TRT02P"`.
#'   When left blank a single total column is produced.
#' @param RowVars Variables used to stratify the analysis into blocks, e.g.
#'   `"PARAM VISIT"`.
#' @param VarFmts Format mapping. Every variable used in `VarLists`, `ColVars`
#'   and `RowVars` must be mapped here, e.g. `"SAFFL:YN|AGEGRP1:AGEGRP"`.
#'   Formats are resolved against the StatFormat registry, see
#'   [desp_set_formats()] and [desp_read_config()].
#' @param IncMissCol `"Y"`/`"N"`. Add a `Missing` column. Only affects
#'   `ColVars`. With several `ColVars` and `IncMissCol = "Y"` a summary
#'   `Total` column (ORD 299999) is also appended which counts every record
#'   once across all column variables.
#' @param IncTotalCol `"Y"`/`"N"`. Add a `Total` column. Only affects
#'   `ColVars`.
#' @param IncMissRow `"Y"`/`"N"`. Add a `Missing` row. Only affects
#'   `VarLists`.
#' @param IncTotalRow `"Y"`/`"N"`. Add a `Total` row. Only affects
#'   `VarLists`.
#' @param RowStyle Output style defined in the StatStyle sheet, e.g. `"pct"`,
#'   `"pct1"`, `"nobs"`. See [desp_get_styles()].
#' @param DenDs Denominator data frame. Defaults to `InDs`.
#' @param DenColVars Denominator column variables; usually the same variable
#'   list as `ColVars`. When left blank a single total denominator is used for
#'   every column.
#' @param DenRowVars Denominator row variables; should be the same as
#'   `RowVars`. Defaults to `RowVars`.
#' @param PctStyle Percentage format in SAS `w.d` form, e.g. `"5.1"` for one
#'   decimal right aligned in width 5 (so 8.1 becomes `"  8.1"`). Defaults to
#'   `getOption("rdesp.pct_style")` or `"5.1"` (the SAS `desp_pctstyle`).
#' @param NodupVars Kept for compatibility with the SAS macro; `ratio()` counts
#'   records, not unique subjects.
#' @param Debug Kept for compatibility; the R implementation keeps no temporary
#'   datasets.
#'
#' @return A data frame with the row stratification columns (`<VAR>_ORD`,
#'   `<VAR>_DECODE`), `LSTVAR_ORD`, `LSTVAR_LABEL`, `LSTVAR_DECODE`,
#'   `GROUP_ORD`, `ROW`, `ROWLABEL` and one `COL<j>` column per column group.
#'   With several `ColVars` and `IncMissCol = "Y"` the last column is the
#'   overall `Total` column (ORD 299999, `VAR = "COL_TOTAL"`). The attribute
#'   `column.info` describes the generated columns.
#'
#' @examples
#' adsl <- data.frame(
#'   USUBJID = sprintf("S%02d", 1:6),
#'   TRT01PN = c(4, 4, 1, 1, 1, 1),
#'   SAFFL = "Y",
#'   AGEGRP1N = c("1", "2", "1", "1", "2", "2")
#' )
#' desp_set_formats(list(
#'   YN = c(Y = "Yes", N = "No"),
#'   AGEGRP = c(`1` = "<=60", `2` = ">60"),
#'   TRTN = c(`1` = "TRT 1", `4` = "Placebo")
#' ))
#' ratio(adsl, VarLists = "AGEGRP1N", VarLabels = "Age Group",
#'       ColVars = "TRT01PN", VarFmts = "AGEGRP1N:AGEGRP|TRT01PN:TRTN",
#'       RowStyle = "pct")
#' @export
ratio <- function(InDs, OutDs = NULL, VarLists, VarOrder = NULL, VarLabels = NULL,
                  ColVars = NULL, RowVars = NULL, VarFmts = NULL,
                  IncMissCol = "N", IncTotalCol = "N",
                  IncMissRow = "N", IncTotalRow = "N",
                  RowStyle = NULL, DenDs = NULL, DenColVars = NULL,
                  DenRowVars = NULL, PctStyle = NULL,
                  NodupVars = "USUBJID", Debug = "N") {
  # ---- 1. arguments and flags -------------------------------------------
  env <- parent.frame()
  data <- desp_as_data(InDs, env, "InDs")
  if (missing(VarLists) || !length(VarLists) ||
      !nzchar(paste(VarLists, collapse = ""))) {
    desp_stop("ERROR: VarLists not specified.")
  }
  style <- desp_get_style(RowStyle)
  pct_style <- desp_pct_style(PctStyle)
  flags <- list(miss_col = desp_yn(IncMissCol, "IncMissCol"),
                tot_col = desp_yn(IncTotalCol, "IncTotalCol"),
                miss_row = desp_yn(IncMissRow, "IncMissRow"),
                tot_row = desp_yn(IncTotalRow, "IncTotalRow"))

  # ---- 2. roles and row blocks ------------------------------------------
  roles <- desp_roles(data, RowVars, ColVars, VarLists, VarFmts, VarLabels, VarOrder)
  rb <- desp_row_block(data, roles)
  grid <- rb$grid
  R <- rb$R
  rk <- rb$rk

  # ---- 3. slot tables (row levels x column levels) -----------------------
  lst_slots <- desp_slot_table(roles$lst, flags$miss_row, flags$tot_row,
                               labels = roles$lst$label)
  col_slots <- desp_total_slot(
    desp_slot_table(roles$col, flags$miss_col, flags$tot_col)
  )
  # several ColVars + Missing column -> add the overall Total column
  summary_col <- length(roles$col$vars) > 1L && flags$miss_col
  if (summary_col) col_slots <- desp_summary_slot(col_slots)
  L <- nrow(lst_slots)
  C <- nrow(col_slots)

  # ---- 4. counts per (column, level, row block) --------------------------
  lst_rec <- desp_lst_records(data, roles$lst, flags$miss_row, flags$tot_row)
  col_rec <- desp_col_records(data, roles$col, flags$miss_col, flags$tot_col,
                              summary = summary_col)
  n_arr <- desp_count_array(lst_rec, col_rec, rk, lst_slots, col_slots, R)

  # ---- 5. denominators and percentages -----------------------------------
  # DenColVars defaults to ColVars so that each column gets its own
  # denominator; pass DenColVars = "" to fall back to one total denominator.
  den_colvars <- if (is.null(DenColVars)) ColVars else DenColVars
  den_mat <- desp_denominator(
    DenDs = if (is.null(DenDs)) data else desp_as_data(DenDs, env, "DenDs"),
    DenRowVars = DenRowVars %||% RowVars,
    DenColVars = den_colvars,
    VarFmts = VarFmts,
    flags = flags,
    grid = grid,
    R = R,
    col_slots = col_slots,
    summary = summary_col
  )
  pct_arr <- desp_pct_array(n_arr, den_mat, L, C)

  # ---- 6. assemble the wide result ---------------------------------------
  desp_build_output(
    n_arr = n_arr, pct_arr = pct_arr, e_arr = NULL,
    style = style, R = R, L = L, C = C,
    grid = grid, lst_slots = lst_slots, col_slots = col_slots,
    den_mat = den_mat, pct_style = pct_style,
    OutDs = OutDs, env = env, kind = "ratio"
  )
}
