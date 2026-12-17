test_that("means() prints the uni rows with SAS-style rounding", {
  adsl <- desp_test_adsl()
  r <- means(adsl, VarLists = "AGE", VarLabels = "Age (years)", RowStyle = "uni")

  expect_equal(names(r), c("LSTVAR_ORD", "LSTVAR_LABEL", "GROUP_ORD",
                           "ROW", "ROWLABEL", "COL1"))
  expect_equal(r$ROWLABEL,
               c("N (Missing)", "Mean (STD)", "Median", "Q1, Q3", "Min, Max"))
  expect_equal(r$COL1,
               c("7 (1)", "60.1 (11.91)", "60.0", "50.0, 70.0", "45, 80"))
  expect_equal(attr(r, "row.style"), r$ROWLABEL)
})

test_that("means() prints the uni1 and uni3 styles", {
  adsl <- desp_test_adsl()
  r1 <- means(adsl, VarLists = "AGE", RowStyle = "uni1")
  expect_equal(r1$ROWLABEL,
               c("n", "Min", "MX", "Mean", "Q1", "Median", "Q3", "QIR",
                 "Std", "Stderr"))
  expect_equal(r1$COL1,
               c("7", "45", "80", "60.1", "50.0", "60.0", "70.0", "20.0",
                 "11.91", "4.50"))

  r3 <- means(adsl, VarLists = "AGE", RowStyle = "uni3")
  expect_equal(r3$ROWLABEL[6], "CV%")
  expect_equal(r3$COL1[6], "19.8")
})

test_that("quartiles follow SAS PCTLDEF=5, i.e. R quantile type 2", {
  adsl <- desp_test_adsl()
  age <- adsl$AGE[!is.na(adsl$AGE)]
  q <- stats::quantile(age, c(0.25, 0.5, 0.75), type = 2, names = FALSE)
  expect_equal(q, c(50, 60, 70))

  r <- means(adsl, VarLists = "AGE", RowStyle = "uni")
  expect_equal(r$COL1[r$ROWLABEL == "Q1, Q3"], "50.0, 70.0")
  expect_equal(r$COL1[r$ROWLABEL == "Median"], "60.0")
})

test_that("Std, Stderr and CV follow the SAS formulas", {
  adsl <- desp_test_adsl()
  age <- adsl$AGE[!is.na(adsl$AGE)]

  r1 <- means(adsl, VarLists = "AGE", RowStyle = "uni1")
  expect_equal(r1$COL1[r1$ROWLABEL == "Std"],
               formatC(sqrt(stats::var(age)), format = "f", digits = 2))
  expect_equal(r1$COL1[r1$ROWLABEL == "Stderr"], "4.50")
  expect_equal(as.numeric(r1$COL1[r1$ROWLABEL == "Stderr"]),
               round(sqrt(stats::var(age) / length(age)), 2))

  r3 <- means(adsl, VarLists = "AGE", RowStyle = "uni3")
  expect_equal(r3$COL1[r3$ROWLABEL == "CV%"], "19.8")
  expect_equal(as.numeric(r3$COL1[r3$ROWLABEL == "CV%"]),
               round(100 * sqrt(stats::var(age)) / mean(age), 1))
})

test_that("ColVars and IncTotalCol split the statistics by group", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  r <- means(adsl, VarLists = "AGE", VarLabels = "Age (years)",
             ColVars = "TRT01PN", VarFmts = desp_test_varfmts(),
             IncTotalCol = "Y", RowStyle = "uni")

  expect_equal(names(r)[-(1:5)], c("COL1", "COL2", "COL3", "COL4"))
  expect_equal(r$COL1, c("4 (0)", "56.5 (5.07)", "57.5", "52.5, 60.5", "50, 61"))
  expect_equal(r$COL3, c("3 (1)", "65.0 (18.03)", "70.0", "45.0, 80.0", "45, 80"))
  expect_equal(r$COL4, c("7 (1)", "60.1 (11.91)", "60.0", "50.0, 70.0", "45, 80"))
  expect_equal(attr(r, "column.info")$DECODE,
               c("TRT 1", "TRT 2", "Placebo", "Total"))
})

test_that("a column with only missing values shows 0 (n) and dashes", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  adsl$AGE2 <- c(1, 2, 3, 4, NA, NA, NA, NA)
  r <- means(adsl, VarLists = "AGE2", ColVars = "TRT01PN",
             VarFmts = "TRT01PN:TRTN", IncTotalCol = "Y", RowStyle = "uni")

  # COL3 is Placebo: 0 non-missing, 4 missing
  expect_equal(r$COL3[1], "0 (4)")
  expect_true(all(r$COL3[-1] == "-"))
  expect_equal(r$COL1[2], "2.5 (1.29)")
  expect_equal(r$COL4[1], "4 (4)")
})

test_that("an all-missing variable reports 0 (n) and dashes", {
  adsl <- desp_test_adsl()
  adsl$ALLNA <- NA_real_
  r <- means(adsl, VarLists = "ALLNA", RowStyle = "uni")
  expect_equal(r$COL1, c("0 (8)", "-", "-", "-", "-"))
})

test_that("decimals are derived from the precision of the raw data", {
  adsl <- desp_test_adsl()
  r <- means(adsl, VarLists = "WEIGHTBL", RowStyle = "uni")
  expect_equal(r$COL1,
               c("8 (0)", "73.119 (4.2450)", "71.725",
                 "70.000, 76.350", "68.30, 80.50"))
})

test_that("DecimVars takes the raw precision from the StatDecim sheet", {
  decim <- data.frame(VARNAME = "AGE", VARCODE = "", RAWDECIM = 2L,
                      stringsAsFactors = FALSE)
  local_desp(formats = desp_test_formats(), decim = decim)
  adsl <- desp_test_adsl()
  r <- means(adsl, VarLists = "AGE", RowStyle = "uni", DecimVars = "AGE")
  expect_equal(r$COL1,
               c("7 (1)", "60.143 (11.9084)", "60.000",
                 "50.000, 70.000", "45.00, 80.00"))
})

test_that("DecimVars names a missing sheet entry with a warning", {
  empty <- data.frame(VARNAME = character(0), VARCODE = character(0),
                      RAWDECIM = integer(0), stringsAsFactors = FALSE)
  local_desp(formats = desp_test_formats(), decim = empty)
  adsl <- desp_test_adsl()
  expect_warning(
    r <- means(adsl, VarLists = "AGE", RowStyle = "uni", DecimVars = "AGE:AGE"),
    "not exists in StatDecim"
  )
  expect_equal(r$COL1[2], "60.1 (11.91)")
})

test_that("multiple VarLists follow VarOrder while VarLabels follow VarLists", {
  adsl <- desp_test_adsl()
  r <- means(adsl, VarLists = "AGE WEIGHTBL", VarOrder = c(2, 1),
             VarLabels = "Age (yrs)|Weight (kg)", RowStyle = "uni")

  expect_equal(unique(r$LSTVAR_LABEL), c("Weight (kg)", "Age (yrs)"))
  expect_equal(unique(r$LSTVAR_ORD), c(10000, 20000))
  expect_equal(r$COL1[1:2], c("8 (0)", "73.119 (4.2450)"))
  expect_equal(r$COL1[6:7], c("7 (1)", "60.1 (11.91)"))
})

test_that("RowVars blocks means() by the row variable", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  r <- means(adsl, VarLists = "AGE", RowVars = "SAFFL", VarFmts = "SAFFL:YN",
             RowStyle = "uni")

  expect_equal(names(r)[1:3], c("SAFFL_ORD", "SAFFL_DECODE", "LSTVAR_ORD"))
  expect_equal(unique(r$SAFFL_DECODE), c("Yes", "No"))

  yes <- r$SAFFL_DECODE == "Yes"
  no <- r$SAFFL_DECODE == "No"
  expect_equal(r$COL1[yes], c("5 (1)", "59.2 (7.46)", "60.0", "55.0, 61.0", "50, 70"))
  expect_equal(r$COL1[no], c("2 (0)", "62.5 (24.75)", "62.5", "45.0, 80.0", "45, 80"))
})

test_that("means() validates its arguments", {
  use_desp_fixture()
  adsl <- desp_test_adsl()

  expect_error(means(adsl, RowStyle = "uni"), "VarLists not specified")
  expect_error(means(adsl, VarLists = "AGE", RowStyle = "nope"),
               "not exists in StatStyle")
  expect_error(means(adsl, VarLists = "AGE", RowStyle = "uni", IncTotalCol = "X"),
               "must be Y or N")
  expect_error(means(adsl, VarLists = "NOPE", RowStyle = "uni"), "not exist")
})

test_that("means() handles an input with no records", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  empty <- adsl[0, , drop = FALSE]

  r <- means(empty, VarLists = "AGE", ColVars = "TRT01PN",
             VarFmts = desp_test_varfmts(), IncTotalCol = "Y",
             RowStyle = "uni1", DecimVars = "AGE")

  expect_equal(names(r), c("LSTVAR_ORD", "LSTVAR_LABEL", "GROUP_ORD",
                           "ROW", "ROWLABEL", "COL1", "COL2", "COL3", "COL4"))
  expect_equal(r$ROWLABEL[1], "n")
  expect_equal(r$COL1[1], "0")
  expect_true(all(r$COL1[-1] == "-"))
  expect_true(all(as.matrix(r[, paste0("COL", 1:4)][-1, ]) == "-"))
  expect_equal(attr(r, "column.info")$N, rep(0, 4))

  # RowVars blocks are also built when there is no record
  r2 <- means(empty, VarLists = "AGE", RowVars = "SAFFL",
              VarFmts = desp_test_varfmts(), RowStyle = "uni")
  expect_equal(unique(r2$SAFFL_DECODE), c("Yes", "No"))
  expect_true(all(r2$COL1[c(1, 6)] == "0 (0)"))
})
