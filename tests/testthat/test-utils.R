test_that("desp_round() rounds half away from zero like SAS", {
  r <- rdesp:::desp_round
  # R's round() would give 0, 2, 2, 0, -2, 2 here
  expect_equal(r(c(0.5, 1.5, 2.5, -0.5, -1.5, 2.25), 0),
               c(1, 2, 3, -1, -2, 2))
  expect_equal(r(2.675, 2), 2.68)
  expect_equal(r(1.005, 2), 1.01)
  expect_true(is.na(r(NA_real_, 1)))
})

test_that("desp_as_key() reproduces the SAS character representation", {
  k <- rdesp:::desp_as_key
  expect_equal(k(c(1, 2.5, 3.0, 100)), c("1", "2.5", "3", "100"))
  expect_equal(k(c(NA_real_, 1.25)), c(NA, "1.25"))
  expect_equal(k(c(TRUE, FALSE, NA)), c("1", "0", NA))
  expect_equal(k(factor(c("B", "A"))), c("B", "A"))
})

test_that("desp_fmt_* format numbers the SAS way", {
  expect_equal(rdesp:::desp_fmt_int(c(3, 0, NA)), c("3", "0", NA))
  expect_equal(rdesp:::desp_fmt_num(c(1.5, NA), 1), c("1.5", NA))
  # percentages follow the SAS w.d width: right aligned in w characters
  expect_equal(rdesp:::desp_fmt_pct(c(8.1, NA), "5.1"), c("  8.1", NA))
  expect_equal(rdesp:::desp_fmt_pct(c(50, NA), "5.1"), c(" 50.0", NA))
  expect_equal(rdesp:::desp_fmt_pct(c(50, NA), "6.0"), c("    50", NA))
  # values wider than the width are not truncated
  expect_equal(rdesp:::desp_fmt_pct(c(100, -12.5), "5.1"), c("100.0", "-12.5"))
})

test_that("desp_pct_style() and desp_pct_digits() follow the pct style", {
  local_desp(pct_style = "5.1")
  expect_equal(rdesp:::desp_pct_style(NULL), "5.1")
  expect_equal(rdesp:::desp_pct_style("6.2"), "6.2")
  expect_equal(rdesp:::desp_pct_digits("5.1"), 1L)
  expect_equal(rdesp:::desp_pct_digits("6.0"), 0L)
  expect_equal(rdesp:::desp_pct_digits("5.2"), 2L)
  expect_equal(rdesp:::desp_pct_width("5.1"), 5L)
  expect_equal(rdesp:::desp_pct_width("6.0"), 6L)
  expect_true(is.na(rdesp:::desp_pct_width("abc")))
})

test_that("desp_fill_template() replaces the longest keys first", {
  fill <- rdesp:::desp_fill_template
  # STD must not eat the beginning of STERR
  expect_equal(fill("STD (STERR)", list(STD = "1.0", STERR = "0.5")),
               "1.0 (0.5)")
  expect_equal(fill("NOBS (PCT)", list(NOBS = "3", PCT = "50.0")), "3 (50.0)")
  expect_equal(fill("MIN, MAX", list(MIN = "1", MAX = "9")), "1, 9")
})

test_that("desp_split_ws(), desp_split_pipe() and desp_parse_varfmts() split lists", {
  expect_equal(rdesp:::desp_split_ws(" A B  C "), c("A", "B", "C"))
  expect_equal(rdesp:::desp_split_ws(NULL), character(0))
  expect_equal(rdesp:::desp_split_pipe("a|b c|"), c("a", "b c"))

  fmt <- rdesp:::desp_parse_varfmts("A:YN|B:SEX")
  expect_equal(fmt, c(A = "YN", B = "SEX"))
  expect_error(rdesp:::desp_parse_varfmts("NOCOLON"), "VAR:FMT")
})

test_that("desp_where() subsets data with NULL, logical or expression filters", {
  adsl <- desp_test_adsl()
  w <- rdesp:::desp_where

  expect_equal(nrow(w(adsl, NULL, globalenv())), 8L)
  expect_equal(nrow(w(adsl, "1", globalenv())), 8L)
  expect_equal(w(adsl, "TRT01PN == 1", globalenv())$USUBJID,
               sprintf("S%02d", 1:4))
  expect_equal(w(adsl, "SAFFL == 'Y' & AGE >= 60", globalenv())$USUBJID,
               c("S03", "S04", "S05"))
  expect_equal(w(adsl, adsl$SAFFL == "Y", globalenv())$USUBJID,
               sprintf("S%02d", 1:6))
  expect_equal(w(adsl, c(TRUE, rep(FALSE, 7)), globalenv())$USUBJID, "S01")

  expect_error(w(adsl, "1:2", globalenv()), "logical vector of length 8")
  expect_error(w(adsl, c(TRUE, FALSE), globalenv()),
               "logical vector of length 8 \\(got 2\\)")
})
