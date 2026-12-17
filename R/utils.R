# Low-level helpers shared by every rdesp function ---------------------------
# Nothing in this file is exported.  The functions are grouped by purpose:
#   messages / flags      -> desp_stop(), desp_warn(), desp_note(), desp_yn()
#   argument lists        -> desp_split_ws(), desp_split_pipe()
#   SAS value semantics   -> desp_as_key(), desp_round(), desp_fmt_*()
#   StatStyle templates   -> desp_fill_template(), desp_fmt_pct()
#   datasets and filters  -> desp_resolve_vars(), desp_as_data(), desp_where()
#   VarFmts parsing       -> desp_parse_varfmts()

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

# ---- messages and flags ---------------------------------------------------

desp_stop <- function(...) {
  stop(paste0(..., collapse = ""), call. = FALSE)
}

desp_warn <- function(...) {
  warning(paste0(..., collapse = ""), call. = FALSE, immediate. = TRUE)
}

desp_note <- function(...) {
  message(paste0(..., collapse = ""))
}

# Y / N switches (case insensitive); TRUE/FALSE also accepted.
desp_yn <- function(x, arg = "flag", default = FALSE) {
  if (is.null(x) || length(x) == 0L) return(default)
  if (is.logical(x)) return(isTRUE(x[[1L]]))
  v <- toupper(trimws(as.character(x[[1L]])))
  if (v %in% c("Y", "YES", "TRUE", "T", "1")) return(TRUE)
  if (v %in% c("N", "NO", "FALSE", "F", "0")) return(FALSE)
  desp_stop("`", arg, "` must be Y or N, got: ", x)
}

# ---- blank / pipe delimited argument lists --------------------------------

# "SAFFL AGEGRP1 WEIGRP1" -> c("SAFFL", "AGEGRP1", "WEIGRP1")
desp_split_ws <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character(0))
  x <- paste(x, collapse = " ")
  x <- trimws(x)
  if (!nzchar(x)) return(character(0))
  strsplit(x, "[[:space:]]+")[[1L]]
}

# "Age Group 1(%)|Weight Group(%)" -> c("Age Group 1(%)", "Weight Group(%)")
desp_split_pipe <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character(0))
  x <- paste(x, collapse = "|")
  if (!nzchar(trimws(x))) return(character(0))
  strsplit(x, "|", fixed = TRUE)[[1L]]
}

# ---- SAS value semantics --------------------------------------------------

# Canonical character representation used to match data values against the
# StatFormat VALUE column (SAS compares the formatted, i.e. character, value).
# Numeric whole numbers are written without a trailing ".0" so that 3 matches
# the VALUE "3" produced from the workbook.
desp_as_key <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  if (is.logical(x)) {
    out <- ifelse(is.na(x), NA_character_, ifelse(x, "1", "0"))
    return(out)
  }
  out <- as.character(x)
  if (is.numeric(x)) {
    num <- suppressWarnings(as.numeric(out))
    whole <- !is.na(num) & num == trunc(num) & abs(num) < 1e15
    out[whole] <- format(trunc(num[whole]), scientific = FALSE, trim = TRUE)
  }
  out
}

# SAS-style rounding (round half away from zero) instead of R's banker's
# rounding, so that percentages and means agree with the SAS output.
# The 1e-9 nudge absorbs binary representation error (2.675 * 100 = 267.4999...).
desp_round <- function(x, digits = 0) {
  p <- 10^digits
  out <- sign(x) * floor(abs(x) * p + 0.5 + 1e-9) / p
  out[is.na(x)] <- NA_real_
  out
}

desp_fmt_num <- function(x, digits = 0) {
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  if (any(ok)) {
    out[ok] <- formatC(desp_round(x[ok], digits), format = "f", digits = digits)
  }
  out
}

desp_fmt_int <- function(x) {
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  if (any(ok)) out[ok] <- formatC(round(x[ok]), format = "d")
  out
}

# Percentage format from desp_pctstyle: "5.1" -> 1 decimal, "6.0" -> 0 decimal.
desp_pct_digits <- function(style) {
  style <- as.character(style %||% "5.1")
  if (!grepl(".", style, fixed = TRUE)) return(0L)
  as.integer(sub("^[^.]*\\.", "", style))
}

# Width part of the SAS w.d percentage format: "5.1" -> 5, "6.0" -> 6.
desp_pct_width <- function(style) {
  style <- as.character(style %||% "5.1")
  w <- suppressWarnings(as.integer(sub("\\..*$", "", trimws(style))))
  if (is.na(w) || w < 0L) return(NA_integer_)
  w
}

# Explicit PctStyle wins; otherwise the option desp_pctstyle is used.
desp_pct_style <- function(style) {
  style %||% getOption("rdesp.pct_style", .rdesp$opt$pct_style)
}

# Percentage text in the SAS w.d format: d decimals and right aligned to
# width w, so "8.1" with style "5.1" becomes "  8.1".  Values wider than w
# are left intact and NA stays NA.
desp_fmt_pct <- function(x, style = "5.1") {
  out <- desp_fmt_num(x, desp_pct_digits(style))
  w <- desp_pct_width(style)
  ok <- !is.na(out)
  if (!is.na(w) && any(ok)) {
    short <- ok & nchar(out) < w
    if (any(short)) out[short] <- sprintf(paste0("%", w, "s"), out[short])
  }
  out
}

# ---- StatStyle templates --------------------------------------------------

# Replace every STATICKEY token of a single template string.  Keys are
# replaced longest first so that "STD" never eats the head of "STERR".
desp_fill_template <- function(template, values) {
  if (!length(values)) return(template)
  keys <- names(values)
  keys <- keys[order(-nchar(keys))]
  out <- template
  for (k in keys) {
    v <- values[[k]]
    if (is.na(v)) v <- "-"
    out <- gsub(k, v, out, fixed = TRUE)
  }
  out
}

# ---- datasets and variable resolution --------------------------------------

# Case-insensitive variable lookup against names(data).
desp_resolve_vars <- function(data, vars, arg) {
  if (!length(vars)) return(character(0))
  nm <- names(data)
  idx <- match(toupper(vars), toupper(nm))
  if (anyNA(idx)) {
    desp_stop("ERROR: ", arg, ": ", paste(vars[is.na(idx)], collapse = " "),
              " not exist in ", arg_dataset_label(data), " dataset.")
  }
  nm[idx]
}

# The dataset name used in messages ("the input" for an unnamed data frame).
arg_dataset_label <- function(data) {
  lbl <- attr(data, "desp.name")
  if (is.null(lbl)) "the input" else lbl
}

# Accept a data frame or the name of one (SAS-like "InDs=WORK.ADSL" usage).
desp_as_data <- function(x, env, arg) {
  if (is.data.frame(x)) return(x)
  if (is.character(x) && length(x) == 1L) {
    if (!exists(x, envir = env, inherits = TRUE)) {
      desp_stop("ERROR: Dataset: ", x, " not exists.")
    }
    obj <- get(x, envir = env, inherits = TRUE)
    if (!is.data.frame(obj)) desp_stop("ERROR: ", arg, ": ", x, " is not a data.frame.")
    attr(obj, "desp.name") <- toupper(x)
    return(obj)
  }
  desp_stop("ERROR: ", arg, " should be a data.frame or the name of one.")
}

# Parse "VAR1:FMT1|VAR2:FMT2" into a named character vector c(VAR1 = "FMT1", ...).
desp_parse_varfmts <- function(VarFmts) {
  if (is.null(VarFmts) || !length(VarFmts) || !nzchar(paste(VarFmts, collapse = ""))) {
    return(stats::setNames(character(0), character(0)))
  }
  pairs <- desp_split_pipe(VarFmts)
  pairs <- pairs[nzchar(trimws(pairs))]
  var <- toupper(trimws(sub(":.*$", "", pairs)))
  fmt <- toupper(trimws(sub("^[^:]*:", "", pairs)))
  bad <- !grepl(":", pairs, fixed = TRUE) | !nzchar(fmt)
  if (any(bad)) {
    desp_stop("ERROR: VarFmts should be defined as VAR:FMT|VAR:FMT, problem with: ",
              paste(pairs[bad], collapse = "|"))
  }
  stats::setNames(fmt, var)
}

# Subset helper for the SAS-like Where argument:
#   NULL / character "" / "1"  -> keep every record
#   logical vector             -> must have one value per record, NAs drop
#   character expression       -> evaluated inside the data, e.g. "SAFFL == 'Y'"
desp_where <- function(data, where, env) {
  if (is.null(where) || !length(where)) return(data)
  if (is.logical(where)) {
    if (length(where) != nrow(data)) {
      desp_stop("ERROR: Where should be a logical vector of length ", nrow(data),
                " (got ", length(where), ").")
    }
    keep <- where & !is.na(where)
    return(data[keep, , drop = FALSE])
  }
  txt <- paste(where, collapse = " ")
  txt <- trimws(txt)
  if (!nzchar(txt) || txt == "1") return(data)
  keep <- eval(parse(text = txt), envir = data, enclos = env)
  if (!is.logical(keep) || length(keep) != nrow(data)) {
    desp_stop("ERROR: Where should evaluate to a logical vector of length ",
              nrow(data), ".")
  }
  keep[is.na(keep)] <- FALSE
  data[keep, , drop = FALSE]
}
