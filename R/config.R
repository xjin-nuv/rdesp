# Configuration registry ---------------------------------------------------
# Mirrors the SAS side global macro variables (despmacro_initial_config.sas)
# plus two of the three sheets of MainConfig.xlsm:
#   options  <- desp_pctstyle, desp_defaultMissStr, desp_defaultTotalStr, ...
#   formats  <- StatFormat sheet (value labels and their ORD)
#   styles   <- StatStyle sheet  (output row templates)
#   decim    <- StatDecim sheet  (raw decimal precision per variable)
# Reading the workbook itself lives in read_config.R.

.rdesp <- new.env(parent = emptyenv())

# One StatStyle row: list(text = <ROWTXT>, key = <STATICKEY template>).
.despmk <- function(...) {
  rows <- list(...)
  lapply(rows, function(r) list(text = r[[1L]], key = r[[2L]]))
}

# Built-in copy of the shipped StatStyle sheet, so the package is usable
# without a configuration workbook.
desp_default_styles <- function() {
  list(
    nobs = .despmk(list("n", "NOBS")),
    pct = .despmk(list("n (%)", "NOBS (PCT)")),
    pct1 = .despmk(list("n", "NOBS"), list("(%)", "PCT")),
    pct2 = .despmk(list("n", "NOBS")),
    uni = .despmk(
      list("N (Missing)", "NOBS (NMISS)"),
      list("Mean (STD)", "MEAN (STD)"),
      list("Median", "P50"),
      list("Q1, Q3", "P25, P75"),
      list("Min, Max", "MIN, MAX")
    ),
    uni1 = .despmk(
      list("n", "NOBS"), list("Min", "MIN"), list("MX", "MAX"),
      list("Mean", "MEAN"), list("Q1", "P25"), list("Median", "P50"),
      list("Q3", "P75"), list("QIR", "QRANGE"), list("Std", "STD"),
      list("Stderr", "STERR")
    ),
    uni3 = .despmk(
      list("N (Missing)", "NOBS (NMISS)"),
      list("Mean (STD)", "MEAN (STD)"),
      list("Median", "P50"),
      list("Q1, Q3", "P25, P75"),
      list("Min, Max", "MIN, MAX"),
      list("CV%", "CV")
    ),
    event = .despmk(list("n (%)", "NOBS (PCT)"), list("event", "EVENT")),
    event1 = .despmk(list("n (%) event", "NOBS (PCT) EVENT")),
    event2 = .despmk(list("n (%)", "NOBS (PCT)"))
  )
}

# Global options; names and defaults follow despmacro_initial_config.sas.
.rdesp$opt <- list(
  pct_style   = "5.1",   # desp_pctstyle
  miss_str    = "Missing",    # desp_defaultMissStr
  total_str   = "Total",      # desp_defaultTotalStr
  uncode_str  = "Not coded",  # desp_defaultUncodeStr
  max_decim   = 3L,   # desp_defaultMaxDecim: max decimals looked at in raw data
  total_decim = 4L,   # desp_defaultTotalDecim: max decimals output
  indent      = 4L,   # IndentSpace default of event()
  n_width     = 2L,   # desp_event_n_maxwidth
  e_width     = 2L,   # desp_event_e_maxwidth
  # decimals added to the raw data precision, per statistic of means()
  stat_decim  = c(NOBS = 0, NMISS = 0, MIN = 0, MAX = 0, MEAN = 1, P25 = 1,
                  P50 = 1, P75 = 1, QRANGE = 1, STD = 2, STERR = 2, CV = 1),
  # TRUE: values missing from a StatFormat stay as extra levels
  lenient_levels = FALSE
)

# Empty registries until desp_read_config() or the setters fill them.
.rdesp$styles <- desp_default_styles()
.rdesp$formats <- data.frame(FMT = character(0), VALUE = character(0),
                             DECODE = character(0), ORD = integer(0),
                             stringsAsFactors = FALSE)
.rdesp$decim <- data.frame(VARNAME = character(0), VARCODE = character(0),
                           RAWDECIM = integer(0), stringsAsFactors = FALSE)

# ---- options --------------------------------------------------------------

#' Set or query global rdesp options
#'
#' @param ... Named options to modify. See *Details*.
#'
#' @details
#' Available options (defaults in brackets):
#' \describe{
#'   \item{pct_style}{Default percentage format in SAS `w.d` form, e.g.
#'     `"5.1"` means one decimal right aligned in width 5, cf. the SAS
#'     global `desp_pctstyle`.}
#'   \item{miss_str}{Text used for the missing level Missing.}
#'   \item{total_str}{Text used for total rows/columns Total.}
#'   \item{uncode_str}{Text used for unmapped character values in `event()`
#'     [`"Not coded"`].}
#'   \item{max_decim}{Maximum decimal found in the raw data 3.}
#'   \item{total_decim}{Maximum decimal allowed in the output 4.}
#'   \item{indent}{Default indention used by `event()` 4.}
#'   \item{n_width, e_width}{Width of the subject/event counts in `event()`
#'     2.}
#'   \item{stat_decim}{Named vector of decimals added to the raw data precision
#'     for every statistic of `means()`.}
#'   \item{lenient_levels}{When `TRUE`, data values missing from a StatFormat
#'     definition are kept as extra levels instead of being dropped.}
#' }
#' @return (Invisibly) the previous option list.
#' @export
desp_options <- function(...) {
  new <- list(...)
  old <- .rdesp$opt
  if (length(new)) {
    unknown <- setdiff(names(new), names(old))
    if (length(unknown)) {
      desp_stop("Unknown option(s): ", paste(unknown, collapse = ", "),
                ". Available: ", paste(names(old), collapse = ", "))
    }
    for (nm in names(new)) old[[nm]] <- new[[nm]]
    .rdesp$opt <- old
  }
  invisible(old)
}

desp_opt <- function(name) .rdesp$opt[[name]]

# ---- formats (StatFormat) -------------------------------------------------

#' Register value formats (StatFormat sheet)
#'
#' @param x A data frame with columns `FMT` (or `NAME`), `VALUE`, `DECODE` and
#'   optionally `ORD`, or a named list of named character vectors such as
#'   `list(YN = c(Y = "Yes", N = "No"))`.
#'
#' @return (Invisibly) the normalised format table.
#' @export
desp_set_formats <- function(x) {
  if (is.data.frame(x)) {
    # Data frame layout: FMT/NAME, VALUE, DECODE and an optional order.
    nm <- toupper(names(x))
    pick <- function(cand) {
      hit <- which(nm %in% cand)
      if (!length(hit)) return(NULL)
      x[[hit[1L]]]
    }
    fmt <- pick(c("FMT", "NAME"))
    val <- pick("VALUE")
    dec <- pick(c("DECODE", "LABEL"))
    if (is.null(fmt) || is.null(val) || is.null(dec)) {
      desp_stop("desp_set_formats(): need FMT/NAME, VALUE and DECODE columns.")
    }
    ord <- pick(c("ORD", "ORDER"))
    out <- data.frame(FMT = toupper(trimws(as.character(fmt))),
                      VALUE = desp_as_key(val),
                      DECODE = as.character(dec),
                      stringsAsFactors = FALSE)
    out$ORD <- if (is.null(ord)) {
      stats::ave(seq_len(nrow(out)), out$FMT, FUN = seq_along)
    } else {
      as.integer(ord)
    }
  } else if (is.list(x) && !is.null(names(x))) {
    # Named list layout: list(YN = c(Y = "Yes", N = "No")); names of each
    # vector are the VALUE column, the vector itself the DECODE column.
    rows <- lapply(names(x), function(f) {
      v <- x[[f]]
      if (is.null(names(v))) names(v) <- as.character(v)
      data.frame(FMT = toupper(f), VALUE = desp_as_key(names(v)),
                 DECODE = as.character(unname(v)),
                 ORD = seq_along(v), stringsAsFactors = FALSE)
    })
    out <- do.call(rbind, rows)
  } else {
    desp_stop("desp_set_formats(): `x` should be a data.frame or a named list.")
  }
  out <- out[order(out$FMT, out$ORD), , drop = FALSE]
  rownames(out) <- NULL
  .rdesp$formats <- out
  invisible(out)
}

#' @rdname desp_set_formats
#' @export
desp_get_formats <- function() .rdesp$formats

# Level table (VALUE / DECODE / ORD) of one format, or NULL when unknown.
desp_format_table <- function(fmt) {
  if (is.null(fmt) || !nzchar(fmt)) return(NULL)
  f <- .rdesp$formats
  out <- f[toupper(f$FMT) == toupper(fmt), , drop = FALSE]
  if (!nrow(out)) return(NULL)
  out <- out[order(out$ORD), , drop = FALSE]
  data.frame(VALUE = out$VALUE, DECODE = out$DECODE, ORD = as.numeric(out$ORD),
             stringsAsFactors = FALSE)
}

# ---- styles (StatStyle) ---------------------------------------------------

#' Register output styles (StatStyle sheet)
#'
#' Styles are merged into the registry: a style with an existing name is
#' replaced (the whole definition is overwritten, rows are not merged), all
#' other registered styles are kept.
#'
#' @param x A named list of styles; each style is a list of rows, each row a
#'   list with `text` (the row label) and `key` (the StatStyle STATICKEY
#'   template). Use `desp_get_styles()` to inspect the shipped definitions.
#'
#' @return (Invisibly) the style list.
#' @export
desp_set_styles <- function(x) {
  if (!is.list(x) || is.null(names(x))) {
    desp_stop("desp_set_styles(): `x` should be a named list of styles.")
  }
  nm <- tolower(names(x))
  names(x) <- nm
  # Assign by name: an existing style is replaced as a whole (modifyList()
  # would recurse into the row lists and drop the unnamed rows).
  old <- .rdesp$styles
  old[nm] <- x
  .rdesp$styles <- old
  invisible(.rdesp$styles)
}

#' @rdname desp_set_styles
#' @export
desp_get_styles <- function() .rdesp$styles

# Look up one style (case insensitive); the RowStyle argument of the table
# functions goes through here.
desp_get_style <- function(style) {
  if (is.null(style) || !length(style) || !nzchar(as.character(style))) {
    desp_stop("ERROR: RowStyle not specified. Available styles: ",
              paste(names(.rdesp$styles), collapse = " "))
  }
  key <- tolower(trimws(as.character(style)))
  hit <- .rdesp$styles[[key]]
  if (is.null(hit)) {
    desp_stop("ERROR: RowStyle: ", style,
              " not exists in StatStyle sheet, please confirm. Available styles: ",
              paste(names(.rdesp$styles), collapse = " "))
  }
  hit
}

# ---- decimals (StatDecim) -------------------------------------------------

#' Register decimal precision settings (StatDecim sheet)
#'
#' @param x A data frame with columns `VARNAME`, `VARCODE` and `RAWDECIM`.
#'
#' @return (Invisibly) the normalised table.
#' @export
desp_set_decim <- function(x) {
  nm <- toupper(names(x))
  pick <- function(cand, required = TRUE) {
    hit <- which(nm %in% cand)
    if (!length(hit)) {
      if (required) desp_stop("desp_set_decim(): missing column ", cand[1L])
      return(NULL)
    }
    x[[hit[1L]]]
  }
  out <- data.frame(VARNAME = toupper(trimws(as.character(pick("VARNAME")))),
                    VARCODE = desp_as_key(pick("VARCODE")),
                    RAWDECIM = as.integer(pick("RAWDECIM")),
                    stringsAsFactors = FALSE)
  .rdesp$decim <- out
  invisible(out)
}

#' @rdname desp_set_decim
#' @export
desp_get_decim <- function() .rdesp$decim
