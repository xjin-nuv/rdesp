# Configuration workbook reader --------------------------------------------
# Reads MainConfig.xlsm (the DSM macro configuration workbook of the SAS
# pipeline) so the R side can reuse the exact same StatFormat / StatStyle /
# StatDecim definitions.  An .xlsm / .xlsx is just a zip of XML parts:
#   xl/workbook.xml            -> sheet name -> r:id
#   xl/_rels/workbook.xml.rels -> r:id -> target part
#   xl/worksheets/<sheet>.xml  -> <row>/<c> cells;  t="s" -> shared string
#   xl/sharedStrings.xml       -> the shared string table
# Only the cell text is needed here, so this is a small hand-rolled reader
# that avoids any external dependency (no xml2 / readxl).
#
# Layout of the three sheets that matter (row 1 is the header):
#   StatFormat : Name | Value | Decode
#   StatStyle  : Name | Type (TEXT / STATICKEY) | Row1 .. Row10
#   StatDecim  : VarName | VarCode | RawDecim

# Read a file as UTF-8 text (rawToChar keeps multi-byte characters intact).
.desp_read_text <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  raw <- readBin(con, what = "raw", n = file.size(path))
  out <- rawToChar(raw)
  Encoding(out) <- "UTF-8"
  out
}

# Decode the five XML entities that can appear in cell text.  "&amp;" must
# come last, otherwise "&amp;lt;" would be decoded twice.
.desp_xml_unescape <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

# Spreadsheet column letters -> 1-based column number ("A" = 1, "AB" = 28).
.desp_col_index <- function(letters) {
  vapply(strsplit(letters, ""), function(ch) {
    sum((utf8ToInt(paste(ch, collapse = "")) - 64L) * 26^(rev(seq_along(ch)) - 1L))
  }, numeric(1))
}

# Parse one worksheet XML into a list of rows; each row is a named character
# vector keyed by column index ("1", "2", ...).  Missing cells are simply
# absent (see .desp_cell()).
.desp_parse_sheet <- function(xml, shared) {
  rows <- regmatches(xml, gregexpr("<row[^>]*?(/>|>.*?</row>)", xml, perl = TRUE))[[1L]]
  lapply(rows, function(row) {
    cells <- regmatches(row, gregexpr("<c\\s[^>]*?(/>|>.*?</c>)", row, perl = TRUE))[[1L]]
    out <- character(0)
    for (cell in cells) {
      # Cell reference, e.g. r="AB12" -> column letters "AB".
      ref <- sub('^.*?r="([A-Z]+)[0-9]+".*$', "\\1", cell)
      if (identical(ref, cell)) next
      type <- sub('^.*?t="([^"]+)".*$', "\\1", cell)
      val <- ""
      if (grepl('t="s"', cell, fixed = TRUE)) {
        # Shared string: <v> holds the 0-based index into `shared`.
        v <- sub('^.*?<v>([0-9]+)</v>.*$', "\\1", cell)
        if (!identical(v, cell)) {
          i <- as.integer(v) + 1L
          if (i <= length(shared)) val <- shared[[i]]
        }
      } else if (grepl('t="inlineStr"', cell, fixed = TRUE)) {
        # Inline string: text sits in one or more <t> runs.
        m <- regmatches(cell, gregexpr("<t[^>]*>(.*?)</t>", cell, perl = TRUE))[[1L]]
        val <- paste(.desp_xml_unescape(gsub("^<t[^>]*>|</t>$", "", m)), collapse = "")
      } else {
        # Plain value (number, date, boolean): text of <v> as-is.
        v <- sub('^.*?<v>([^<]*)</v>.*$', "\\1", cell)
        if (!identical(v, cell)) val <- v
      }
      out[as.character(.desp_col_index(ref))] <- val
    }
    out
  })
}

# Map upper-cased sheet names to their part path inside xl/ by joining
# workbook.xml (<sheet name r:id>) with workbook.xml.rels (Id -> Target).
.desp_sheet_files <- function(dir) {
  wb <- .desp_read_text(file.path(dir, "xl", "workbook.xml"))
  rels <- .desp_read_text(file.path(dir, "xl", "_rels", "workbook.xml.rels"))
  sheets <- regmatches(wb, gregexpr("<sheet\\s[^>]*>", wb, perl = TRUE))[[1L]]
  name <- .desp_xml_unescape(sub('^.*?name="([^"]*)".*$', "\\1", sheets))
  rid <- sub('^.*?r:id="([^"]*)".*$', "\\1", sheets)
  rel <- regmatches(rels, gregexpr("<Relationship\\s[^>]*>", rels, perl = TRUE))[[1L]]
  relid <- sub('^.*?Id="([^"]*)".*$', "\\1", rel)
  target <- sub('^.*?Target="([^"]*)".*$', "\\1", rel)
  # Targets may be relative ("worksheets/sheet1.xml") or absolute ("/xl/...").
  target <- sub("^/xl/", "", sub("^/", "", target))
  stats::setNames(target[match(rid, relid)], toupper(name))
}

# Safe cell accessor: missing column or NA yields "".
.desp_cell <- function(row, i) {
  nm <- as.character(i)
  if (!nm %in% names(row)) return("")
  v <- row[[nm]]
  if (length(v) != 1L || is.na(v)) "" else v
}

#' Read a desp configuration workbook
#'
#' Reads the `StatFormat`, `StatStyle` and `StatDecim` sheets of the SAS side
#' `MainConfig.xlsm` (or any workbook using the same layout) and registers
#' them with [desp_set_formats()], [desp_set_styles()] and
#' [desp_set_decim()].
#'
#' A copy of the workbook is bundled with the package
#' (`inst/extdata/MainConfig.xlsm`), so `desp_read_config()` without arguments
#' loads the shipped configuration. Pass `path` to read the live workbook of
#' the SAS pipeline instead (e.g. on a shared drive).
#'
#' Styles read from the workbook overwrite built-in styles of the same name
#' (see [desp_set_styles()]); built-in styles not present in the workbook are
#' kept. `StatFormat` and `StatDecim` replace the current registries.
#'
#' @param path Path to the `.xlsm` / `.xlsx` workbook. `NULL` (default) reads
#'   the workbook bundled with the package.
#' @param verbose Print a short summary of what has been read.
#'
#' @return (Invisibly) a list with elements `formats`, `styles` and `decim`.
#' @examples
#' \donttest{
#' desp_read_config(verbose = FALSE)
#' length(desp_get_styles())
#' }
#' @export
desp_read_config <- function(path = NULL, verbose = TRUE) {
  # ---- 1. locate and unzip the workbook --------------------------------
  if (is.null(path) || !length(path) || !nzchar(as.character(path)[1L])) {
    path <- system.file("extdata", "MainConfig.xlsm", package = "rdesp")
    if (!nzchar(path)) {
      desp_stop("No configuration workbook bundled with rdesp; ",
                "pass `path` to MainConfig.xlsm.")
    }
  }
  path <- as.character(path)[1L]
  if (!file.exists(path)) desp_stop("Config file not found: ", path)
  tmp <- tempfile("rdespcfg")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp)

  # ---- 2. shared string table and sheet lookup --------------------------
  files <- .desp_sheet_files(tmp)
  ss_path <- file.path(tmp, "xl", "sharedStrings.xml")
  shared <- if (file.exists(ss_path)) {
    xml <- .desp_read_text(ss_path)
    items <- regmatches(xml, gregexpr("<si>.*?</si>", xml, perl = TRUE))[[1L]]
    vapply(items, function(si) {
      m <- regmatches(si, gregexpr("<t[^>]*>(.*?)</t>", si, perl = TRUE))[[1L]]
      .desp_xml_unescape(paste(gsub("^<t[^>]*>|</t>$", "", m), collapse = ""))
    }, character(1), USE.NAMES = FALSE)
  } else {
    character(0)
  }
  # Parsed rows of a named sheet, or NULL when the sheet is absent.
  sheet <- function(nm) {
    target <- files[[toupper(nm)]]
    if (is.null(target)) return(NULL)
    .desp_parse_sheet(.desp_read_text(file.path(tmp, "xl", target)), shared)
  }

  # ---- 3. StatFormat : Name | Value | Decode -----------------------------
  formats <- NULL
  raw <- sheet("StatFormat")
  if (length(raw) > 1L) {
    df <- do.call(rbind, lapply(raw[-1L], function(r) {
      data.frame(FMT = .desp_cell(r, 1), VALUE = .desp_cell(r, 2),
                 DECODE = .desp_cell(r, 3), stringsAsFactors = FALSE)
    }))
    df <- df[nzchar(df$FMT), , drop = FALSE]
    formats <- desp_set_formats(df)
  }

  # ---- 4. StatStyle : Name | Type | Row1..Row10 --------------------------
  # Each style has two rows per name: Type "TEXT" (row labels) and
  # "STATICKEY" (keyword template); Row1..Row10 are laid out horizontally.
  styles <- NULL
  raw <- sheet("StatStyle")
  if (length(raw) > 1L) {
    recs <- lapply(raw[-1L], function(r) {
      list(name = .desp_cell(r, 1), type = toupper(.desp_cell(r, 2)),
           rows = vapply(3:12, function(i) .desp_cell(r, i), character(1)))
    })
    ok <- vapply(recs, function(z) nzchar(z$name) && nzchar(z$type), logical(1))
    recs <- recs[ok]
    styles <- list()
    for (nm in unique(toupper(vapply(recs, function(z) z$name, character(1))))) {
      sub <- recs[vapply(recs, function(z) toupper(z$name) == nm, logical(1))]
      # First row of the requested Type; ten blanks if the Type is absent.
      grab <- function(type) {
        hit <- which(vapply(sub, function(z) z$type == type, logical(1)))
        if (!length(hit)) return(rep("", 10L))
        sub[[hit[1L]]]$rows
      }
      txt <- grab("TEXT")
      key <- grab("STATICKEY")
      # A style stops at the last row that has a label or a keyword.
      n <- max(c(0L, which(nzchar(txt) | nzchar(key))))
      if (n < 1L) next
      styles[[tolower(nm)]] <- lapply(seq_len(n), function(i) {
        list(text = txt[i], key = key[i])
      })
    }
    styles <- desp_set_styles(styles)
  }

  # ---- 5. StatDecim : VarName | VarCode | RawDecim -----------------------
  decim <- NULL
  raw <- sheet("StatDecim")
  if (length(raw) > 1L) {
    df <- do.call(rbind, lapply(raw[-1L], function(r) {
      data.frame(VARNAME = .desp_cell(r, 1), VARCODE = .desp_cell(r, 2),
                 RAWDECIM = .desp_cell(r, 3), stringsAsFactors = FALSE)
    }))
    df <- df[nzchar(df$VARNAME), , drop = FALSE]
    decim <- desp_set_decim(df)
  }

  # ---- 6. summary and return --------------------------------------------
  if (verbose) {
    desp_note("rdesp config loaded from ", basename(path), ": ",
              if (is.null(formats)) 0L else length(unique(formats$FMT)), " formats, ",
              if (is.null(styles)) 0L else length(styles), " styles, ",
              if (is.null(decim)) 0L else nrow(decim), " decimal settings.")
  }
  invisible(list(formats = formats, styles = styles, decim = decim))
}
