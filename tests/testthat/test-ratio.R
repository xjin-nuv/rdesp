test_that("ratio() reports n (%) per column and a Total column", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  r <- ratio(adsl, VarLists = "AGEGRP1N", VarLabels = "Age group",
             ColVars = "TRT01PN", VarFmts = desp_test_varfmts(),
             IncTotalCol = "Y", RowStyle = "pct")

  expect_s3_class(r, "data.frame")
  expect_equal(nrow(r), 2L)
  expect_equal(r$LSTVAR_LABEL, c("Age group", "Age group"))
  expect_equal(r$LSTVAR_DECODE, c("<=60", ">60"))
  expect_equal(r$ROWLABEL, c("n (%)", "n (%)"))
  expect_equal(r$COL1, c("2 ( 50.0)", "2 ( 50.0)"))  # TRT 1
  expect_equal(r$COL2, c("0", "0"))                # TRT 2: no records, no pct
  expect_equal(r$COL3, c("1 ( 25.0)", "3 ( 75.0)"))  # Placebo
  expect_equal(r$COL4, c("3 ( 37.5)", "5 ( 62.5)"))  # Total
})

test_that("ratio() keeps the SAS column layout and column.info", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  r <- ratio(adsl, VarLists = "AGEGRP1N", VarLabels = "Age group",
             ColVars = "TRT01PN", VarFmts = desp_test_varfmts(),
             IncTotalCol = "Y", RowStyle = "pct")

  expect_equal(names(r), c("LSTVAR_ORD", "LSTVAR_LABEL", "LSTVAR_DECODE",
                           "GROUP_ORD", "ROW", "ROWLABEL",
                           "COL1", "COL2", "COL3", "COL4"))
  expect_equal(r$LSTVAR_ORD, c(10001, 10002))
  expect_equal(r$GROUP_ORD, c(10000, 10000))
  expect_equal(r$ROW, c(1L, 1L))

  ci <- attr(r, "column.info")
  expect_equal(ci$COL, paste0("COL", 1:4))
  expect_equal(ci$VAR, rep("TRT01PN", 4))
  expect_equal(ci$DECODE, c("TRT 1", "TRT 2", "Placebo", "Total"))
  expect_equal(ci$ORD, c(201001, 201002, 201003, 201999))
  expect_equal(ci$N, c(4, 0, 4, 8))
  expect_equal(attr(r, "row.style"), "n (%)")
  expect_equal(attr(r, "pct.style"), "5.1")
})

test_that("ratio() adds Missing and Total rows/columns when requested", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  r <- ratio(adsl, VarLists = "AGEGRP1N", ColVars = "TRT01PN",
             VarFmts = desp_test_varfmts(),
             IncMissCol = "Y", IncTotalCol = "Y",
             IncMissRow = "Y", IncTotalRow = "Y", RowStyle = "pct")

  expect_equal(r$LSTVAR_ORD, c(10001, 10002, 10888, 10999))
  expect_equal(r$LSTVAR_DECODE, c("<=60", ">60", "Missing", "Total"))
  expect_equal(names(r)[-(1:6)], paste0("COL", 1:5))

  ci <- attr(r, "column.info")
  expect_equal(ci$DECODE, c("TRT 1", "TRT 2", "Placebo", "Missing", "Total"))
  expect_equal(ci$ORD, c(201001, 201002, 201003, 201888, 201999))

  miss <- r$LSTVAR_DECODE == "Missing"
  total <- r$LSTVAR_DECODE == "Total"
  expect_equal(r$COL1[miss], "0 (  0.0)")
  expect_equal(r$COL1[total], "4 (100.0)")
  expect_equal(r$COL5[total], "8 (100.0)")
})

test_that("a multi-row RowStyle repeats the block for every level", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  r <- ratio(adsl, VarLists = "AGEGRP1N", ColVars = "TRT01PN",
             VarFmts = desp_test_varfmts(), RowStyle = "pct1")

  expect_equal(r$ROW, c(1L, 2L, 1L, 2L))
  expect_equal(r$ROWLABEL, c("n", "(%)", "n", "(%)"))
  expect_equal(r$LSTVAR_DECODE, c("<=60", "<=60", ">60", ">60"))
  expect_equal(r$COL1, c("2", " 50.0", "2", " 50.0"))
  expect_equal(attr(r, "row.style"), c("n", "(%)"))
})

test_that("VarOrder orders the blocks and VarLabels follow the variables", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  r <- ratio(adsl, VarLists = "SEXN AGEGRP1N", VarOrder = c(2, 1),
             VarLabels = "Sex|Age group", VarFmts = desp_test_varfmts(),
             RowStyle = "nobs")

  expect_equal(r$LSTVAR_LABEL, c("Age group", "Age group", "Sex", "Sex"))
  expect_equal(r$LSTVAR_ORD, c(10001, 10002, 20001, 20002))
  expect_equal(r$GROUP_ORD, c(10000, 10000, 20000, 20000))
  expect_equal(r$LSTVAR_DECODE, c("<=60", ">60", "Male", "Female"))
  expect_equal(r$COL1, c("3", "5", "4", "4"))
})

test_that("RowVars blocks the table and prefixes the key columns", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  adsl$PARAM <- rep(c("1", "2"), each = 4)
  r <- ratio(adsl, VarLists = "SEXN", RowVars = "PARAM",
             VarFmts = "SEXN:SEX|PARAM:PARAMF", RowStyle = "nobs")

  expect_equal(names(r), c("PARAM_ORD", "PARAM_DECODE",
                           "LSTVAR_ORD", "LSTVAR_LABEL", "LSTVAR_DECODE",
                           "GROUP_ORD", "ROW", "ROWLABEL", "COL1"))
  expect_equal(r$PARAM_DECODE, c("Systolic", "Systolic", "Diastolic", "Diastolic"))
  expect_equal(r$LSTVAR_DECODE, c("Male", "Female", "Male", "Female"))
  expect_equal(r$COL1, c("2", "2", "2", "2"))
})

test_that("DenDs supplies denominators while counts still come from InDs", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  den <- adsl[adsl$SAFFL == "Y", ]
  r <- ratio(adsl, VarLists = "AGEGRP1N", ColVars = "TRT01PN",
             VarFmts = desp_test_varfmts(), DenDs = den, DenColVars = "TRT01PN",
             IncTotalCol = "Y", RowStyle = "pct")

  expect_equal(r$COL1, c("2 ( 50.0)", "2 ( 50.0)"))
  expect_equal(r$COL3, c("1 ( 50.0)", "3 (150.0)"))
  expect_equal(r$COL4, c("3 ( 50.0)", "5 ( 83.3)"))
  expect_equal(attr(r, "column.info")$N, c(4, 0, 2, 6))
})

test_that("OutDs assigns the result in the calling environment", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  r <- ratio(adsl, OutDs = "ratio_out", VarLists = "SEXN",
             VarFmts = "SEXN:SEX", RowStyle = "nobs")

  expect_true(exists("ratio_out", inherits = FALSE))
  expect_identical(get("ratio_out", inherits = FALSE), r)
})

test_that("an InDs dataset name is resolved in the calling environment", {
  use_desp_fixture()
  adsl_named <- desp_test_adsl()
  r <- ratio("adsl_named", VarLists = "SEXN", VarFmts = "SEXN:SEX",
             RowStyle = "nobs")
  expect_equal(r$COL1, c("4", "4"))
})

test_that("PctStyle and the pct_style option control percentage digits", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  base <- function(...) {
    ratio(adsl, VarLists = "SEXN", VarFmts = "SEXN:SEX", RowStyle = "pct", ...)
  }
  expect_equal(base(PctStyle = "5.0")$COL1, c("4 (   50)", "4 (   50)"))
  expect_equal(base(PctStyle = "5.2")$COL1, c("4 (50.00)", "4 (50.00)"))

  local_desp(pct_style = "5.2")
  expect_equal(base()$COL1, c("4 (50.00)", "4 (50.00)"))
})

test_that("values missing from the format become a Missing row by default", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  adsl$SEXN[1] <- "9"
  expect_warning(
    r <- ratio(adsl, VarLists = "SEXN", VarFmts = "SEXN:SEX",
               RowStyle = "nobs", IncMissRow = "Y"),
    "not mapped"
  )
  expect_equal(r$LSTVAR_DECODE, c("Male", "Female", "Missing"))
  expect_equal(r$ROWLABEL, rep("n", 3))
  expect_equal(r$COL1, c("3", "4", "1"))
})

test_that("lenient_levels keeps unmapped values as extra levels", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  adsl$SEXN[1] <- "9"
  local_desp(lenient_levels = TRUE)
  expect_warning(
    r <- ratio(adsl, VarLists = "SEXN", VarFmts = "SEXN:SEX", RowStyle = "nobs"),
    "kept as extra"
  )
  expect_equal(r$LSTVAR_DECODE, c("Male", "Female", "9"))
  expect_equal(r$COL1, c("3", "4", "1"))
})

test_that("ratio() validates its arguments like the SAS macro", {
  use_desp_fixture()
  adsl <- desp_test_adsl()

  expect_error(ratio(adsl, RowStyle = "nobs"), "VarLists not specified")
  expect_error(ratio(adsl, VarLists = "NOPE", RowStyle = "nobs"), "not exist")
  expect_error(ratio(adsl, VarLists = "SEXN", RowStyle = "nostyle"),
               "not exists in StatStyle")
  expect_error(ratio(adsl, VarLists = "SEXN", VarFmts = "NOCOLON",
                     RowStyle = "nobs"), "VAR:FMT")
  expect_error(ratio(adsl, VarLists = "SEXN", VarFmts = "SEXN:SEX",
                     RowStyle = "nobs", IncTotalCol = "X"), "must be Y or N")
  expect_error(ratio("not_a_dataset", VarLists = "SEXN", RowStyle = "nobs"),
               "not exists")
})

test_that("a subset with no records (e.g. a category not present) still returns the layout", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  # e.g. filtering to a category value no subject belongs to -> 0 rows
  empty <- adsl[adsl$TRT01PN == 99, , drop = FALSE]
  expect_equal(nrow(empty), 0L)

  r <- ratio(empty, VarLists = "AGEGRP1N", ColVars = "TRT01PN",
             VarFmts = desp_test_varfmts(),
             IncMissCol = "Y", IncTotalCol = "Y",
             IncMissRow = "Y", IncTotalRow = "Y", RowStyle = "pct")

  expect_equal(r$LSTVAR_DECODE, c("<=60", ">60", "Missing", "Total"))
  expect_equal(ncol(r), 6L + 5L)
  expect_true(all(as.matrix(r[, paste0("COL", 1:5)]) == "0"))
  expect_equal(attr(r, "column.info")$DECODE,
               c("TRT 1", "TRT 2", "Placebo", "Missing", "Total"))
  expect_equal(attr(r, "column.info")$N, rep(0, 5))

  # without ColVars the single Total column is produced as well
  r2 <- ratio(empty, VarLists = "AGEGRP1N", VarFmts = desp_test_varfmts(),
              RowStyle = "pct")
  expect_equal(r2$LSTVAR_DECODE, c("<=60", ">60"))
  expect_equal(r2$COL1, c("0", "0"))
})

test_that("NA and blank values do not trigger not-mapped warnings", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  adsl$SEXN <- as.character(adsl$SEXN)
  adsl$SEXN[1] <- NA_character_
  adsl$SEXN[2] <- ""
  adsl$SEXN[3] <- "   "

  expect_silent(
    r <- ratio(adsl, VarLists = "SEXN", VarFmts = "SEXN:SEX",
               IncMissRow = "Y", RowStyle = "nobs")
  )
  expect_equal(r$LSTVAR_DECODE, c("Male", "Female", "Missing"))
  expect_equal(r$COL1, c("2", "3", "3"))
  expect_warning(
    ratio(transform(adsl, SEXN = replace(SEXN, 4, "9")),
          VarLists = "SEXN", VarFmts = "SEXN:SEX", RowStyle = "nobs"),
    "not mapped"
  )
})
