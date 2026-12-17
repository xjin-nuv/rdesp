# popno() -----------------------------------------------------------------
# Population numbers per treatment group; R equivalent of the SAS %popno
# macro.  The SAS macro filters the data, calls %ratio with the population
# variable(s) and then stores the resulting counts with call symputx as
# pop1, pop2, ... so they can be pasted into titles / footnotes.

#' Population numbers per treatment group
#'
#' R equivalent of the SAS `%popno` macro: counts the subjects of the (optionally
#' filtered) input dataset by `PopVar` and stores the resulting cell counts as
#' `pop1`, `pop2`, ... in the calling environment, so they can be pasted into
#' titles and footnotes the same way `&pop1.`, `&pop2.` are used in SAS.
#'
#' The counts are produced by [ratio()] with `RowStyle = "nobs"`, exactly as the
#' SAS macro delegates to `%ratio`. The `Total` row produced by `IncTotal = "Y"`
#' is therefore part of the sequence: with two treatment groups and
#' `IncTotal = "Y"` you get `pop1`, `pop2` (the groups) and `pop3` (the total).
#'
#' @param InDs Input data frame, or the name of one.
#' @param Where Subsetting condition, SAS style. `NULL` (default) or `"1"` keeps
#'   every record, a logical vector is used as is, and a character expression
#'   such as `"SAFFL == 'Y'"` is evaluated inside the data.
#' @param PopVar Variable used to count subjects, usually the treatment variable,
#'   e.g. `"TRT01PN"`.
#' @param PopVarFmt Format of `PopVar`, i.e. the format name registered in the
#'   StatFormat sheet, e.g. `"TRTN"`. The SAS macro builds
#'   `VarFmts = PopVar:PopVarFmt` from it.
#' @param IncTotal `"Y"`/`"N"`. Add the `Total` row to the count sequence.
#' @param Debug Kept for compatibility; the R implementation keeps no temporary
#'   datasets.
#' @param Assign `"Y"`/`"N"`. Assign `pop1..popN` in the calling environment
#'   (default, the SAS `call symputx` behaviour). `"N"` only returns the vector.
#'
#' @return Invisibly, a named numeric vector `pop1..popN`. The frequency table it
#'   was built from is available as the attribute `freq`. When `Assign = "Y"`
#'   each element is also assigned under its name in the calling environment.
#'
#' @examples
#' adsl <- data.frame(
#'   USUBJID = sprintf("S%02d", 1:6),
#'   SAFFL = c("Y", "Y", "Y", "Y", "N", "Y"),
#'   TRT01PN = c(4, 4, 1, 1, 1, 1)
#' )
#' desp_set_formats(list(TRTN = c(`1` = "TRT 1", `4` = "Placebo")))
#' popno(adsl, Where = "SAFFL == 'Y'", PopVar = "TRT01PN", PopVarFmt = "TRTN")
#' pop1; pop2; pop3
#'
#' @seealso [ratio()]
#' @export
popno <- function(InDs, Where = NULL, PopVar, PopVarFmt = NULL,
                  IncTotal = "Y", Debug = "N", Assign = "Y") {
  # ---- 1. filter the data (SAS: data __pop; set &InDs; where &Where) -----
  env <- parent.frame()
  data <- desp_as_data(InDs, env, "InDs")

  if (missing(PopVar) || !length(PopVar) ||
      !nzchar(paste(PopVar, collapse = ""))) {
    desp_stop("ERROR: PopVar not specified.")
  }
  pop_vars <- desp_split_ws(PopVar)

  n0 <- nrow(data)
  data <- desp_where(data, Where, env)
  if (Debug %in% c("Y", "y")) {
    desp_note("popno: ", nrow(data), " of ", n0, " record(s) kept by Where.")
  }
  # A Where matching no record is not an error: ratio() below still returns
  # every formatted level (plus the Total row when IncTotal = "Y") with a
  # count of 0, so pop1..popN are all 0 for an empty population.

  # ---- 2. frequency table (SAS: %ratio(... RowStyle=nobs)) ---------------
  # VarFmts is built as PopVar:PopVarFmt for every PopVar.
  varfmts <- desp_popno_fmts(pop_vars, PopVarFmt)
  freq <- ratio(InDs = data, VarLists = paste(pop_vars, collapse = " "),
                VarFmts = varfmts,
                IncTotalRow = IncTotal, RowStyle = "nobs", Debug = Debug)

  # ---- 3. extract the counts and store them as pop1..popN ----------------
  col <- if ("COL1" %in% names(freq)) freq$COL1 else rep(NA_character_, nrow(freq))
  # call symputx stores text; keep numbers numeric so they can be used in
  # calculations and formatted output alike.
  vals <- suppressWarnings(as.numeric(col))
  if (anyNA(vals) && !all(is.na(col))) vals <- col

  nms <- paste0("pop", seq_along(vals))
  names(vals) <- nms
  attr(vals, "freq") <- freq
  attr(vals, "pop.vars") <- pop_vars

  if (desp_yn(Assign, "Assign")) {
    for (i in seq_along(vals)) {
      assign(nms[[i]], vals[[i]], envir = env)
    }
  }
  invisible(vals)
}

# Build the VAR:FMT pairs of popno(): a single format applies to every PopVar,
# otherwise the pipe separated list must match PopVar one to one.
desp_popno_fmts <- function(pop_vars, PopVarFmt) {
  fmts <- desp_split_pipe(PopVarFmt)
  fmts <- trimws(fmts)
  fmts <- fmts[nzchar(fmts)]
  if (!length(fmts)) return(NULL)
  if (length(fmts) == 1L) {
    fmts <- rep(fmts, length(pop_vars))
  } else if (length(fmts) != length(pop_vars)) {
    desp_stop("ERROR: PopVarFmt should hold one format, or one format per PopVar (",
              length(pop_vars), " expected, ", length(fmts), " given).")
  }
  paste(paste0(pop_vars, ":", fmts), collapse = "|")
}
