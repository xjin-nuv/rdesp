# Shared fixtures and configuration helpers for the rdesp test suite.

# ---- fixtures ------------------------------------------------------------

desp_test_formats <- function() {
  list(
    YN     = c(Y = "Yes", N = "No"),
    SEX    = c(`1` = "Male", `2` = "Female"),
    AGEGRP = c(`1` = "<=60", `2` = ">60"),
    PARAMF = c(`1` = "Systolic", `2` = "Diastolic"),
    TRTN   = c(`1` = "TRT 1", `2` = "TRT 2", `4` = "Placebo"),
    SOCF   = c(`1` = "Blood", `2` = "Skin"),
    PTF    = c(`1` = "Anaemia", `2` = "Rash"),
    AESEV  = c(`1` = "MILD", `2` = "MODERATE", `3` = "SEVERE")
  )
}

desp_test_varfmts <- function() {
  "SAFFL:YN|TRT01PN:TRTN|SEXN:SEX|AGEGRP1N:AGEGRP"
}

desp_test_evfmts <- function() {
  "SOC:SOCF|PT:PTF|AESEV:AESEV|TRT01PN:TRTN"
}

# 8 subjects: TRT 1 (first 4) / Placebo (last 4), SAFFL N on the last two,
# AGE missing on S06 and WEIGHTBL carrying 0-2 decimals.
desp_test_adsl <- function() {
  data.frame(
    USUBJID  = sprintf("S%02d", 1:8),
    TRT01PN  = rep(c(1, 4), each = 4),
    SEXN     = c(1, 2, 1, 2, 1, 2, 1, 2),
    AGEGRP1N = c(1, 1, 2, 2, 1, 2, 2, 2),
    SAFFL    = c("Y", "Y", "Y", "Y", "Y", "Y", "N", "N"),
    AGE      = c(50, 55, 60, 61, 70, NA, 45, 80),
    WEIGHTBL = c(70.1, 72.25, 68.3, 75, 80.5, 69.9, 71.2, 77.7),
    stringsAsFactors = FALSE
  )
}

# 8 adverse event records on 5 subjects (S01-S03 TRT 1, S04-S05 Placebo):
#   S01: Blood/Anaemia MILD + MODERATE, Skin/Rash MILD
#   S02: Blood/Anaemia MILD
#   S03: Skin/Rash SEVERE + MILD
#   S04: Blood/Anaemia MODERATE
#   S05: Skin/Rash MILD
desp_test_adae <- function() {
  data.frame(
    USUBJID = c("S01", "S01", "S01", "S02", "S03", "S03", "S04", "S05"),
    SOC     = c("1", "1", "2", "1", "2", "2", "1", "2"),
    PT      = c("1", "1", "2", "1", "2", "2", "1", "2"),
    AESEV   = c("1", "2", "1", "1", "3", "1", "2", "1"),
    TRT01PN = c(1, 1, 1, 1, 1, 1, 4, 4),
    stringsAsFactors = FALSE
  )
}

# ---- configuration isolation ---------------------------------------------

desp_snapshot <- function() {
  list(opt = do.call(desp_options, list()),
       formats = desp_get_formats(),
       styles = desp_get_styles(),
       decim = desp_get_decim())
}

desp_reset <- function(snap) {
  do.call(desp_options, snap$opt)
  desp_set_formats(snap$formats)
  desp_set_decim(snap$decim)
  # styles can only be replaced by name through the public setter, so restore
  # the whole registry directly (drops styles added during the test)
  reg <- rdesp:::.rdesp
  reg$styles <- snap$styles
  invisible(NULL)
}

# Install `formats` (and optionally `decim` / options) for the enclosing
# test_that() block and restore the previous registry on exit.
local_desp <- function(formats = NULL, decim = NULL, ..., .env = parent.frame()) {
  snap <- desp_snapshot()
  if (!is.null(formats)) desp_set_formats(formats)
  if (!is.null(decim)) desp_set_decim(decim)
  dots <- list(...)
  if (length(dots)) do.call(desp_options, dots)
  withr::defer(desp_reset(snap), envir = .env)
  invisible(snap)
}

use_desp_fixture <- function(.env = parent.frame()) {
  local_desp(formats = desp_test_formats(), .env = .env)
  invisible(NULL)
}
