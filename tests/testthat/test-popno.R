test_that("popno() counts subjects by PopVar and stores pop1..popN", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  p <- popno(adsl, Where = "SAFFL == 'Y'", PopVar = "TRT01PN",
             PopVarFmt = "TRTN")

  expect_equal(as.numeric(p), c(4, 0, 2, 6))
  expect_equal(names(p), c("pop1", "pop2", "pop3", "pop4"))
  expect_true(exists("pop1", inherits = FALSE))
  expect_equal(pop1, 4)
  expect_equal(pop4, 6)  # last one is the Total row (IncTotal = "Y")

  freq <- attr(p, "freq")
  expect_s3_class(freq, "data.frame")
  expect_equal(freq$LSTVAR_DECODE, c("TRT 1", "TRT 2", "Placebo", "Total"))
  expect_equal(freq$COL1, c("4", "0", "2", "6"))
  expect_equal(freq$ROWLABEL, rep("n", 4))
})

test_that("IncTotal = 'N' drops the Total row from the sequence", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  p <- popno(adsl, Where = "SAFFL == 'Y'", PopVar = "TRT01PN",
             PopVarFmt = "TRTN", IncTotal = "N")
  expect_equal(as.numeric(p), c(4, 0, 2))
  expect_equal(names(p), c("pop1", "pop2", "pop3"))
})

test_that("Assign = 'N' only returns the vector", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  p <- popno(adsl, PopVar = "TRT01PN", PopVarFmt = "TRTN", IncTotal = "N",
             Assign = "N")
  expect_equal(as.numeric(p), c(4, 0, 4))
  expect_false(exists("pop1", inherits = FALSE))
})

test_that("Where accepts NULL, a logical vector and SAS-style expressions", {
  use_desp_fixture()
  adsl <- desp_test_adsl()

  expect_equal(as.numeric(popno(adsl, PopVar = "TRT01PN", PopVarFmt = "TRTN",
                                 IncTotal = "N", Assign = "N")),
               c(4, 0, 4))

  expect_equal(as.numeric(popno(adsl, Where = adsl$SAFFL == "Y", PopVar = "TRT01PN",
                                 PopVarFmt = "TRTN", IncTotal = "N", Assign = "N")),
               c(4, 0, 2))

  expect_equal(as.numeric(popno(adsl, Where = "SAFFL == 'Y' & AGE >= 60",
                                 PopVar = "TRT01PN", PopVarFmt = "TRTN",
                                 IncTotal = "N", Assign = "N")),
               c(2, 0, 1))
})

test_that("several PopVar variables are counted in one call", {
  use_desp_fixture()
  adsl <- desp_test_adsl()
  p <- popno(adsl, PopVar = "TRT01PN SEXN", PopVarFmt = "TRTN|SEX",
             IncTotal = "N", Assign = "N")
  expect_equal(as.numeric(p), c(4, 0, 4, 4, 4))
  expect_equal(attr(p, "pop.vars"), c("TRT01PN", "SEXN"))
  expect_equal(attr(p, "freq")$LSTVAR_LABEL,
               c("TRT01PN", "TRT01PN", "TRT01PN", "SEXN", "SEXN"))
})

test_that("popno() validates its arguments", {
  use_desp_fixture()
  adsl <- desp_test_adsl()

  expect_error(popno(adsl, Assign = "N"), "PopVar not specified")
  expect_error(popno(adsl, PopVar = "TRT01PN", Assign = "N"),
               "not exist in VarFmts mapping")
  expect_error(popno(adsl, PopVar = "TRT01PN SEXN",
                     PopVarFmt = "TRTN|SEX|YN", Assign = "N"),
               "one format per PopVar")
  expect_error(popno(adsl, PopVar = "TRT01PN", PopVarFmt = "TRTN",
                     Assign = "X"), "must be Y or N")
})

test_that("a Where matching no record returns zero counts instead of failing", {
  use_desp_fixture()
  adsl <- desp_test_adsl()

  p <- popno(adsl, Where = "SAFFL == 'Z'", PopVar = "TRT01PN",
             PopVarFmt = "TRTN", Assign = "N")
  expect_equal(as.numeric(p), c(0, 0, 0, 0))
  expect_equal(names(p), c("pop1", "pop2", "pop3", "pop4"))
  expect_s3_class(attr(p, "freq"), "data.frame")
  expect_equal(attr(p, "freq")$LSTVAR_DECODE,
               c("TRT 1", "TRT 2", "Placebo", "Total"))
  expect_equal(attr(p, "freq")$COL1, c("0", "0", "0", "0"))

  p2 <- popno(adsl, Where = adsl$SAFFL == "Z", PopVar = "TRT01PN",
              PopVarFmt = "TRTN", IncTotal = "N", Assign = "Y")
  expect_equal(as.numeric(p2), c(0, 0, 0))
  expect_equal(pop1, 0)
  expect_equal(pop3, 0)
})
