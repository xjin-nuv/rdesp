test_that("event() reports subject counts and event counts per hierarchy level", {
  use_desp_fixture()
  adae <- desp_test_adae()
  adsl <- desp_test_adsl()
  r <- event(adae, VarLists = "SOC PT", ColVars = "TRT01PN",
             VarFmts = desp_test_evfmts(), DenDs = adsl, DenColVars = "TRT01PN",
             RowStyle = "event")

  expect_equal(names(r), c("LEVEL", "LABEL", "ROW", "ROWLABEL",
                           "COL1", "COL2", "COL3", "COL4"))
  expect_equal(r$LEVEL, c(0, 0, 1, 1, 2, 2, 1, 1, 2, 2))
  expect_equal(r$LABEL[1:2], c("At least one TEAE", "At least one TEAE"))
  expect_equal(r$LABEL[5:6], c("    Anaemia", "    Anaemia"))
  expect_equal(r$ROWLABEL[1:2], c("n (%)", "event"))
  expect_equal(attr(r, "row.style"), c("n (%)", "event"))

  # Any TEAE row: 3 of 4, 0 of 0, 2 of 4, 5 of 8
  expect_equal(r$COL1[1:2], c("3 ( 75.0)", "6"))
  expect_equal(r$COL2[1:2], c("0", "0"))
  expect_equal(r$COL3[1:2], c("2 ( 50.0)", "2"))
  expect_equal(r$COL4[1:2], c("5 ( 62.5)", "8"))

  # Blood/Anaemia: 2 subjects, 3 events (TRT 1)
  expect_equal(r$COL1[3:4], c("2 ( 50.0)", "3"))
  # Skin/Rash: 2 subjects, 3 events (TRT 1)
  expect_equal(r$COL1[7:8], c("2 ( 50.0)", "3"))
})

test_that("AnyRow can be switched off", {
  use_desp_fixture()
  r <- event(desp_test_adae(), VarLists = "SOC PT", VarFmts = desp_test_evfmts(),
             RowStyle = "event", IncAnyRow = "N", IncTotalCol = "N")
  expect_false(any(r$LEVEL == 0))
  expect_equal(unique(r$LABEL), c("Blood", "    Anaemia", "Skin", "    Rash"))
})

test_that("IndentSpace controls the indentation of the child level", {
  use_desp_fixture()
  adae <- desp_test_adae()
  r2 <- event(adae, VarLists = "SOC PT", VarFmts = desp_test_evfmts(),
              RowStyle = "event1", IndentSpace = 2, IncAnyRow = "N")
  expect_equal(r2$LABEL, c("Blood", "  Anaemia", "Skin", "  Rash"))
  expect_equal(r2$ROWLABEL, c("n (%) event", "n (%) event", "n (%) event",
                              "n (%) event"))

  r0 <- event(adae, VarLists = "SOC PT", VarFmts = desp_test_evfmts(),
              RowStyle = "event1", IndentSpace = 0, IncAnyRow = "N")
  expect_equal(r0$LABEL, c("Blood", "Anaemia", "Skin", "Rash"))
})

test_that("RankVar in RowVars de-duplicates across RowVars levels", {
  use_desp_fixture()
  # S01 has MILD and SEVERE Anaemia; RankVar = AESEV must keep only SEVERE
  # even though AESEV is also the RowVars block variable.
  adae <- data.frame(
    USUBJID = c("S01", "S01", "S02", "S03"),
    SOC = "Blood", PT = "Anaemia",
    AESEV = c("1", "3", "1", "2"),
    stringsAsFactors = FALSE
  )
  r <- event(adae, VarLists = "SOC PT", RankVar = "AESEV",
             RowVars = "AESEV", VarFmts = "AESEV:AESEV",
             RowStyle = "event", IncAnyRow = "N")

  expect_equal(r$AESEV_DECODE,
               rep(c("MILD", "MODERATE", "SEVERE"), each = 4))
  # E counts every record, N is de-duplicated per subject across grades:
  # MILD has 2 events (S01 and S02) but only 1 subject (S02)
  expect_equal(r$COL1[r$ROWLABEL == "event"],
               c("2", "2", "1", "1", "1", "1"))
  blood_n <- r$COL1[r$LABEL == "Blood" & r$ROWLABEL == "n (%)"]
  expect_equal(blood_n, c("1 ( 50.0)", "1 (100.0)", "1 (100.0)"))
})

test_that("RankVar de-duplication is per hierarchy level when RowVars has it", {
  use_desp_fixture()
  # S01 has Blood/Anaemia MILD and Blood/Rash SEVERE.  At SOC level (Blood)
  # RankVar keeps S01's SEVERE record only; at PT level each preferred term
  # keeps its own selected record (Anaemia MILD survives under Blood/Anaemia).
  adae <- data.frame(
    USUBJID = c("S01", "S01", "S02", "S02", "S03"),
    SOC = c("Blood", "Blood", "Blood", "Skin", "Blood"),
    PT = c("Anaemia", "Rash", "Anaemia", "Rash", "Anaemia"),
    AESEV = c("1", "3", "1", "2", "2"),
    stringsAsFactors = FALSE
  )
  r <- event(adae, VarLists = "SOC PT", RankVar = "AESEV",
             RowVars = "AESEV", VarFmts = "AESEV:AESEV",
             RowStyle = "event", IncAnyRow = "N")

  # SOC blood: one subject per grade block (S02 MILD, S03 MODERATE, S01 SEVERE);
  # E still counts all records in the grade block (MILD has 2 events)
  soc_mild <- r[r$LEVEL == 1 & r$LABEL == "Blood" &
                  r$AESEV_DECODE == "MILD", ]
  expect_equal(soc_mild$COL1, c("1 ( 50.0)", "2"))
  soc_mod <- r[r$LEVEL == 1 & r$LABEL == "Blood" &
                 r$AESEV_DECODE == "MODERATE", ]
  expect_equal(soc_mod$COL1, c("1 ( 50.0)", "1"))
  soc_sev <- r[r$LEVEL == 1 & r$LABEL == "Blood" &
                 r$AESEV_DECODE == "SEVERE", ]
  expect_equal(soc_sev$COL1, c("1 (100.0)", "1"))

  # PT Anaemia still reports S01 together with S02 in the MILD block
  pt_mild <- r[r$LEVEL == 2 & r$AESEV_DECODE == "MILD", ]
  expect_equal(pt_mild$LABEL, c("    Anaemia", "    Anaemia"))
  expect_equal(pt_mild$COL1, c("2 (100.0)", "2"))
  # S01 is reported at SEVERE PT level as Rash
  pt_sev <- r[r$LEVEL == 2 & r$AESEV_DECODE == "SEVERE", ]
  expect_equal(pt_sev$LABEL, c("    Rash", "    Rash"))
  expect_equal(pt_sev$COL1, c("1 (100.0)", "1"))
})

test_that("RankVar keeps the most severe record of each subject; events count all records", {
  use_desp_fixture()
  adae <- desp_test_adae()
  adsl <- desp_test_adsl()
  call_ev <- function(...) {
    event(adae, VarLists = "SOC PT", ColVars = "TRT01PN",
          VarFmts = desp_test_evfmts(), DenDs = adsl, DenColVars = "TRT01PN",
          RowStyle = "event", IncAnyRow = "N", ...)
  }

  # without RankVar S01 has 2 Anaemia records and S03 has 2 Rash records
  r0 <- call_ev()
  expect_equal(r0$COL1[r0$LABEL == "    Anaemia" & r0$ROWLABEL == "event"], "3")
  expect_equal(r0$COL1[r0$LABEL == "    Rash" & r0$ROWLABEL == "event"], "3")

  # with RankVar (descending) the number of subjects does not change and
  # event counts still include every record (SAS __event vs __event_ndp)
  r1 <- call_ev(RankVar = "AESEV")
  expect_equal(r1$COL1[r1$LABEL == "    Anaemia" & r1$ROWLABEL == "event"], "3")
  expect_equal(r1$COL1[r1$LABEL == "    Anaemia" & r1$ROWLABEL == "n (%)"], "2 ( 50.0)")
  expect_equal(r1$COL1[r1$LABEL == "    Rash" & r1$ROWLABEL == "event"], "3")
  expect_equal(r1$COL1[r1$LABEL == "    Rash" & r1$ROWLABEL == "n (%)"], "2 ( 50.0)")
  expect_equal(r1$COL3[r1$LABEL == "    Rash" & r1$ROWLABEL == "event"], "1")
})

test_that("ExcludeRankVarValues keeps the excluded values out of the de-duplication", {
  use_desp_fixture()
  adae <- desp_test_adae()
  adsl <- desp_test_adsl()
  call_ev <- function(...) {
    event(adae, VarLists = "SOC PT", ColVars = "TRT01PN",
          VarFmts = desp_test_evfmts(), DenDs = adsl, DenColVars = "TRT01PN",
          RowStyle = "event", IncAnyRow = "N", RankVar = "AESEV", ...)
  }

  # events count every record; subject count comes from de-duplicated rows
  asc <- call_ev(RankVarOrder = "ascending")
  expect_equal(asc$COL1[asc$LABEL == "    Rash" & asc$ROWLABEL == "event"], "3")
  expect_equal(asc$COL1[asc$LABEL == "    Rash" & asc$ROWLABEL == "n (%)"], "2 ( 50.0)")

  # excluding SEVERE from the ranking keeps S03's SEVERE record in ndp as well
  # as the included MILD record, so ndp has 3 rows for the 2 subjects (SAS)
  ex <- call_ev(RankVarOrder = "ascending", ExcludeRankVarValues = "3")
  expect_equal(ex$COL1[ex$LABEL == "    Rash" & ex$ROWLABEL == "event"], "3")
  expect_equal(ex$COL1[ex$LABEL == "    Rash" & ex$ROWLABEL == "n (%)"], "3 ( 75.0)")

  # several excluded values: MODERATE (2) keeps S01's MODERATE row in ndp and
  # SEVERE (3) keeps S03's SEVERE row
  ex2 <- call_ev(RankVarOrder = "ascending",
                 ExcludeRankVarValues = c("2", "3"))
  expect_equal(ex2$COL1[ex2$LABEL == "    Anaemia" & ex2$ROWLABEL == "event"], "3")
  expect_equal(ex2$COL1[ex2$LABEL == "    Rash" & ex2$ROWLABEL == "event"], "3")
  expect_equal(ex2$COL1[ex2$LABEL == "    Anaemia" & ex2$ROWLABEL == "n (%)"],
               "3 ( 75.0)")
  expect_equal(ex2$COL1[ex2$LABEL == "    Rash" & ex2$ROWLABEL == "n (%)"],
               "3 ( 75.0)")

  # excluding only one of the two values only affects its own term
  only2 <- call_ev(RankVarOrder = "ascending", ExcludeRankVarValues = "2")
  expect_equal(only2$COL1[only2$LABEL == "    Anaemia" & only2$ROWLABEL == "n (%)"],
               "3 ( 75.0)")
  expect_equal(only2$COL1[only2$LABEL == "    Rash" & only2$ROWLABEL == "n (%)"],
               "2 ( 50.0)")
  expect_equal(only2$COL1[only2$LABEL == "    Rash" & only2$ROWLABEL == "event"], "3")

  # comma / pipe separated strings carry several values as well
  ex3 <- call_ev(RankVarOrder = "ascending", ExcludeRankVarValues = "2|3")
  ex4 <- call_ev(RankVarOrder = "ascending", ExcludeRankVarValues = "2,3")
  expect_identical(ex3, ex2)
  expect_identical(ex4, ex2)
})

test_that("NodupVars drives how subjects are counted", {
  use_desp_fixture()
  adae <- desp_test_adae()
  # count unique SOC instead of subjects: one "subject" per SOC value
  r <- event(adae, VarLists = "PT", VarFmts = desp_test_evfmts(),
             RowStyle = "event2", IncAnyRow = "N", IncTotalCol = "N",
             NodupVars = "SOC")
  expect_equal(r$LABEL, c("Anaemia", "Rash"))
  expect_equal(r$COL1, c("1 ( 12.5)", "1 ( 12.5)"))

  # the default counts unique USUBJID instead
  r2 <- event(adae, VarLists = "PT", VarFmts = desp_test_evfmts(),
              RowStyle = "event2", IncAnyRow = "N", IncTotalCol = "N")
  expect_equal(r2$COL1, c("3 ( 37.5)", "3 ( 37.5)"))
})

test_that("SortLists sorts levels by total frequency descending", {
  use_desp_fixture()
  ad <- data.frame(
    USUBJID = c("S01", "S02", "S02", "S03", "S03"),
    SOC = c("1", "2", "2", "2", "2"),
    PT = c("1", "2", "2", "2", "2"),
    TRT01PN = 1,
    stringsAsFactors = FALSE
  )
  r <- event(ad, VarLists = "SOC PT", SortLists = "SOC PT | freqo",
             VarFmts = desp_test_evfmts(), RowStyle = "event2",
             IncAnyRow = "N", IncTotalCol = "N")
  expect_equal(r$LABEL, c("Skin", "    Rash", "Blood", "    Anaemia"))
  expect_equal(r$COL1, c("2 ( 40.0)", "2 ( 40.0)", "1 ( 20.0)", "1 ( 20.0)"))

  # without a frequency key the format order (Blood before Skin) is kept
  r2 <- event(ad, VarLists = "SOC PT", VarFmts = desp_test_evfmts(),
              RowStyle = "event2", IncAnyRow = "N", IncTotalCol = "N")
  expect_equal(r2$LABEL, c("Blood", "    Anaemia", "Skin", "    Rash"))
})

test_that("UncodePosition places the uncoded row top or bottom within its level", {
  use_desp_fixture()
  adae <- desp_test_adae()
  adae$PT[7] <- NA  # S04 Anaemia -> Not coded
  call_ev <- function(...) {
    event(adae, VarLists = "SOC PT", VarFmts = desp_test_evfmts(),
          RowStyle = "event2", IncAnyRow = "N", ...)
  }

  bottom <- call_ev()
  expect_equal(bottom$LABEL, c("Blood", "    Anaemia", "    Not coded",
                               "Skin", "    Rash"))
  expect_equal(bottom$COL1[bottom$LABEL == "    Not coded"], "1 ( 12.5)")

  top <- call_ev(UncodePosition = "TOP")
  expect_equal(top$LABEL, c("Blood", "    Not coded", "    Anaemia",
                            "Skin", "    Rash"))

  # the position also wins over the frequency sort
  top_sort <- call_ev(SortLists = "SOC PT | freqo", UncodePosition = "TOP")
  expect_equal(top_sort$LABEL, c("Blood", "    Not coded", "    Anaemia",
                                 "Skin", "    Rash"))
  bottom_sort <- call_ev(SortLists = "SOC PT | freqo", UncodePosition = "BOTTOM")
  expect_equal(bottom_sort$LABEL, c("Blood", "    Anaemia", "    Not coded",
                                    "Skin", "    Rash"))
})

test_that("an uncoded value at the top level follows UncodePosition as well", {
  use_desp_fixture()
  adae <- desp_test_adae()
  adae$SOC[1] <- NA
  r <- event(adae, VarLists = "SOC PT", VarFmts = desp_test_evfmts(),
             RowStyle = "event2", IncAnyRow = "N", UncodePosition = "TOP")
  expect_equal(r$LABEL[1], "Not coded")
  expect_equal(r$LEVEL[1], 1)
})

test_that("VarLists variables do not need to be mapped in VarFmts", {
  use_desp_fixture()
  # only the column variable is mapped; SOC / PT keep their raw values as
  # levels and labels (cf. SAS %event, which does not pass VarLists to
  # %varfmtmap)
  adae <- desp_test_adae()
  adsl <- desp_test_adsl()
  r <- event(adae, VarLists = "SOC PT", ColVars = "TRT01PN",
             VarFmts = "TRT01PN:TRTN", DenDs = adsl, DenColVars = "TRT01PN",
             RowStyle = "event2", IncAnyRow = "N")
  expect_equal(r$LEVEL, c(1L, 2L, 1L, 2L))
  expect_equal(r$LABEL, c("1", "    1", "2", "    2"))
  expect_equal(r$COL1, c("2 ( 50.0)", "2 ( 50.0)", "2 ( 50.0)", "2 ( 50.0)"))

  # no VarFmts at all, and SortLists variables without a format
  ad <- data.frame(
    USUBJID = c("S1", "S1", "S2", "S3", "S4", "S5"),
    SOC = c("B", "B", "A", "A", "B", "B"),
    PT = c("b1", "b1", "a1", "a1", "b1", "b1"),
    TRT01PN = c(1, 1, 1, 1, 4, 4),
    stringsAsFactors = FALSE
  )
  # without a frequency key the data-derived order (A before B) is kept
  r2 <- event(ad, VarLists = "SOC PT", RowStyle = "event2", IncAnyRow = "N",
              IncTotalCol = "N")
  expect_equal(r2$LABEL, c("A", "    a1", "B", "    b1"))
  # no DenDs: the 6 records of InDs form the denominator
  expect_equal(r2$COL1, c("2 ( 33.3)", "2 ( 33.3)", "3 ( 50.0)", "3 ( 50.0)"))

  # FREQO sorts by the total column count (B before A)
  r3 <- event(ad, VarLists = "SOC PT", SortLists = "SOC PT | freqo",
              RowStyle = "event2", IncAnyRow = "N", IncTotalCol = "N")
  expect_equal(r3$LABEL, c("B", "    b1", "A", "    a1"))
  expect_equal(r3$COL1, c("3 ( 50.0)", "3 ( 50.0)", "2 ( 33.3)", "2 ( 33.3)"))

  # ColVars / RowVars still have to be mapped in VarFmts
  expect_error(event(adae, VarLists = "SOC PT", ColVars = "TRT01PN",
                     VarFmts = "SOC:SOCF", RowStyle = "event2"),
               "TRT01PN not exist in VarFmts mapping")
})

test_that("event() validates its arguments", {
  use_desp_fixture()
  adae <- desp_test_adae()

  expect_error(event(adae, VarLists = "SOC", VarFmts = desp_test_evfmts(),
                     RowStyle = "event", UncodePosition = "X"),
               "can only be BOTTOM or TOP")
  expect_error(event(adae, VarLists = "SOC PT", VarFmts = desp_test_evfmts(),
                     RowStyle = "event", RankVar = "AESEV", RankVarOrder = "bogus"),
               "DESCENDING or ASCENDING")
  expect_error(event(adae, VarLists = "NOPE", RowStyle = "event"), "not exist")
  expect_error(event(adae, RowStyle = "event"), "VarLists not specified")
  expect_error(event(adae, VarLists = "SOC PT", RowStyle = "nostyle"),
               "not exists in StatStyle")
})

test_that("event() handles an input with no records", {
  use_desp_fixture()
  adae <- desp_test_adae()
  empty <- adae[0, , drop = FALSE]

  r <- event(empty, VarLists = "SOC PT", ColVars = "TRT01PN",
             VarFmts = desp_test_evfmts(), RowStyle = "event")
  expect_equal(nrow(r), 0L)
  expect_equal(names(r), c("LEVEL", "LABEL", "ROW", "ROWLABEL",
                           "COL1", "COL2", "COL3", "COL4"))
  expect_equal(attr(r, "column.info")$DECODE,
               c("TRT 1", "TRT 2", "Placebo", "Total"))
  expect_equal(attr(r, "column.info")$N, rep(0, 4))

  # also with RowVars and sort keys / RankVar active
  r2 <- event(empty, VarLists = "SOC PT", RowVars = "TRT01PN",
              VarFmts = desp_test_evfmts(), SortLists = "SOC PT | freqo",
              RankVar = "AESEV", RowStyle = "event2")
  expect_equal(nrow(r2), 0L)
  expect_equal(names(r2), c("TRT01PN_ORD", "TRT01PN_DECODE", "LEVEL", "LABEL",
                            "ROW", "ROWLABEL", "COL1"))
})
