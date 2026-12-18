test_that("desp_set_formats() accepts a named list and keeps the order", {
  local_desp()
  f <- desp_set_formats(list(
    ZZTEST = c(b = "Second", a = "First"),
    AATEST = c(`1` = "One")
  ))
  expect_equal(f$FMT, c("AATEST", "ZZTEST", "ZZTEST"))
  expect_equal(f$VALUE, c("1", "b", "a"))
  expect_equal(f$DECODE, c("One", "Second", "First"))
  expect_equal(f$ORD, c(1L, 1L, 2L))

  tab <- rdesp:::desp_format_table("zztest")
  expect_equal(tab$VALUE, c("b", "a"))
  expect_equal(tab$DECODE, c("Second", "First"))
  expect_null(rdesp:::desp_format_table("no_such_format"))
})

test_that("desp_set_formats() accepts a data frame with an ORD column", {
  local_desp()
  df <- data.frame(FMT = c("TTEST", "TTEST"), VALUE = c(1, 2),
                   DECODE = c("one", "two"), ORD = c(2, 1),
                   stringsAsFactors = FALSE)
  f <- desp_set_formats(df)
  # rows are sorted by FMT and ORD
  expect_equal(f$VALUE, c("2", "1"))
  expect_equal(f$DECODE, c("two", "one"))
  expect_error(desp_set_formats(1), "data.frame or a named list")
  expect_error(desp_set_formats(data.frame(FMT = "A", VALUE = 1)),
               "FMT/NAME, VALUE and DECODE")
})

test_that("desp_set_styles() merges into the style registry", {
  local_desp()
  before <- desp_get_styles()
  local_style <- list(
    teststyle = list(list(text = "N", key = "NOBS"),
                     list(text = "n (%)", key = "NOBS (PCT)"))
  )

  desp_set_styles(local_style)
  after <- desp_get_styles()
  expect_true(all(names(before) %in% names(after)))
  expect_true("teststyle" %in% names(after))
  st <- rdesp:::desp_get_style("teststyle")
  expect_equal(vapply(st, function(r) r$text, character(1)), c("N", "n (%)"))
  expect_equal(vapply(st, function(r) r$key, character(1)),
               c("NOBS", "NOBS (PCT)"))

  expect_error(desp_set_styles(list(1, 2)), "named list")
  expect_error(rdesp:::desp_get_style("no_such_style"),
               "not exists in StatStyle")
})

test_that("desp_set_styles() overwrites a same-name style as a whole", {
  local_desp()
  before <- desp_get_styles()
  desp_set_styles(list(
    PCT = list(list(text = "N", key = "NOBS"), list(text = "pct", key = "PCT")),
    MYSTYLE = list(list(text = "A", key = "NOBS"))
  ))
  after <- desp_get_styles()
  # the built-in pct (1 row) is replaced by the 2 rows given here
  expect_equal(vapply(after$pct, function(r) r$text, character(1)), c("N", "pct"))
  expect_equal(vapply(after$pct, function(r) r$key, character(1)),
               c("NOBS", "PCT"))
  # other built-in styles are untouched and the new one is appended
  expect_equal(after$nobs, before$nobs)
  expect_equal(names(after), c(names(before), "mystyle"))
})

test_that("desp_set_decim() stores the StatDecim sheet", {
  local_desp()
  d <- desp_set_decim(data.frame(VARNAME = "age", VARCODE = "", RAWDECIM = 2))
  expect_equal(d$VARNAME, "AGE")
  expect_equal(d$RAWDECIM, 2L)
  expect_equal(desp_get_decim()$VARNAME, "AGE")
  expect_error(desp_set_decim(data.frame(FOO = 1)), "missing column")
})

test_that("desp_options() reads, updates and rejects unknown options", {
  local_desp()
  old <- do.call(desp_options, list())
  expect_true(is.list(old))
  expect_equal(old$pct_style, "5.1")
  expect_equal(old$miss_str, "Missing")
  expect_equal(old$total_str, "Total")
  expect_equal(old$max_decim, 3L)
  expect_equal(old$total_decim, 4L)

  desp_options(pct_style = "6.2", indent = 2L)
  expect_equal(do.call(desp_options, list())$pct_style, "6.2")
  expect_equal(do.call(desp_options, list())$indent, 2L)

  expect_error(desp_options(nosuchoption = 1), "Unknown option")

  # restoring the snapshot undoes the change
  do.call(desp_options, old)
  expect_equal(do.call(desp_options, list())$pct_style, "5.1")
})

test_that("desp_reset() restores the whole configuration", {
  snap <- desp_snapshot()
  desp_set_formats(list(FOO = c(a = "A")))
  desp_set_decim(data.frame(VARNAME = "X", VARCODE = "", RAWDECIM = 1L))
  desp_set_styles(list(pct = list(list(text = "X", key = "NOBS"))))
  desp_options(pct_style = "8.0")

  expect_equal(desp_get_formats()$FMT, "FOO")
  desp_reset(snap)
  expect_equal(desp_get_formats(), snap$formats)
  expect_equal(desp_get_styles(), snap$styles)
  expect_equal(desp_get_decim(), snap$decim)
  expect_equal(do.call(desp_options, list()), snap$opt)
})

test_that("desp_read_config() reads the bundled MainConfig workbook", {
  local_desp()
  path <- system.file("extdata", "MainConfig.xlsm", package = "rdesp")
  expect_true(nzchar(path))
  expect_message(desp_read_config(path), "config loaded from MainConfig.xlsm")

  fmt <- desp_get_formats()
  expect_gt(length(unique(fmt$FMT)), 5L)
  expect_true("TRTN" %in% fmt$FMT)
  expect_true(all(c("1", "4") %in% fmt$VALUE[fmt$FMT == "TRTN"]))
  expect_true(all(c("nobs", "pct", "pct1", "pct2", "uni", "uni1", "uni3",
                    "event", "event1", "event2") %in% names(desp_get_styles())))
  expect_gt(nrow(desp_get_decim()), 0L)

  # a format read from the workbook works end to end
  adsl <- desp_test_adsl()
  adsl$TRT01PN <- as.character(adsl$TRT01PN)
  r <- ratio(adsl, VarLists = "TRT01PN", VarFmts = "TRT01PN:TRTN",
             RowStyle = "nobs")
  expect_equal(sum(as.integer(r$COL1)), 8L)
})

test_that("desp_read_config() defaults to the bundled workbook", {
  local_desp()
  expect_message(res <- desp_read_config(), "config loaded from MainConfig.xlsm")
  expect_type(res, "list")
  expect_true(all(c("formats", "styles", "decim") %in% names(res)))
  expect_equal(res$formats, desp_get_formats())
})

test_that("desp_read_config() overwrites built-in styles with same-name workbook styles", {
  local_desp()
  # tamper with built-in styles, then let the workbook replace them
  desp_set_styles(list(
    pct = list(list(text = "tampered", key = "NOBS")),
    keepme = list(list(text = "kept", key = "NOBS"))
  ))
  desp_read_config(verbose = FALSE)
  after <- desp_get_styles()
  st <- after$pct
  expect_equal(vapply(st, function(r) r$text, character(1)), "n (%)")
  expect_equal(vapply(st, function(r) r$key, character(1)), "NOBS (PCT)")
  # styles absent from the workbook are kept
  expect_true("keepme" %in% names(after))
  expect_equal(after$keepme[[1]]$text, "kept")
})

test_that("desp_read_config() reports a missing workbook", {
  expect_error(desp_read_config("no_such_workbook.xlsm"), "Config file not found")
})
