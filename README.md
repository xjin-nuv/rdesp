# rdesp

`rdesp` is the R implementation of the SAS `desp` macro family (`%ratio` / `%means` / `%event` / `%popno`).
It exposes only three table-building functions plus one helper function for retrieving counts. Parameter
names are kept consistent with the SAS macros so the same person can maintain both the SAS and R pipelines.

| SAS Macro | R Function | Typical Use |
| --- | --- | --- |
| `%ratio` | `ratio()` | `n (%)` frequency tables for demographics, compliance, medical history, etc. |
| `%means` | `means()` | Descriptive statistics for continuous variables such as lab tests and vital signs |
| `%event` | `event()` | Adverse event SOC/PT hierarchy tables (subject counts + event counts) |
| `%popno` | `popno()` | Subject counts per treatment group, for reference in table headers/footnotes |

## Installation

```r
remotes::install_github("xjin-nuv/rdesp")
library(rdesp)
```

## Configuration: StatStyle / StatFormat / StatDecim

The behavior of the three functions is determined by that same `MainConfig.xlsm` on the SAS side. A copy
is bundled with the package at `inst/extdata/MainConfig.xlsm`, so calling `desp_read_config()` with no
arguments loads the shipped configuration; pass a path to pick up the live workbook instead:

```r
desp_read_config()                                       # bundled copy
#> rdesp config loaded from MainConfig.xlsm: 11 formats, 10 styles, 83 decimal settings.
desp_read_config("//server/.../odstf/MainConfig.xlsm")  # live SAS-side workbook
```

- **StatFormat** (`FMT, VALUE, DECODE, ORD`) → value labels and ordering;
  attach to variables with `VarFmts = "SAFFL:YN|AGEGRP1:AGEGRP"`.
- **StatStyle** (`NAME, TYPE, ROW1..ROW10`) → output row templates;
  `RowStyle = "pct"` picks the `NOBS (PCT)` row. Styles read from a workbook
  overwrite built-in styles with the same name (the whole definition is
  replaced); built-in styles not present in the workbook are kept.
- **StatDecim** → decimal-place overrides for `means()`.

You can also skip Excel entirely:

```r
desp_set_formats(list(YN = c(Y = "Yes", N = "No"),
                      AGEGRP = c(`1` = "<=60", `2` = ">60")))
desp_get_styles()                 # includes the 10 built-in styles shipped with the package
desp_options(pct_style = "6.1")   # corresponds to SAS desp_pctstyle
```

Values not defined in a format are treated as missing by SAS rules (sent to the `Missing` row/column)
with a warning; use `desp_options(lenient_levels = TRUE)` if you want them retained as extra levels.

## Usage

### ratio()

```r
adsl <- data.frame(
  USUBJID  = sprintf("S%03d", 1:40),
  TRT01PN  = rep(c(1, 4), each = 20),
  AGEGRP1N = sample(c(1, 2), 40, TRUE),
  SEXN     = sample(c(1, 2), 40, TRUE)
)

ratio(adsl,
      OutDs     = "demo_freq",                 # also assigns the result to demo_freq
      VarLists  = "AGEGRP1N SEXN",
      VarOrder  = c(1, 2),
      VarLabels = "Age Group|Sex",
      ColVars   = "TRT01PN",
      VarFmts   = "AGEGRP1N:AGEGRP1N|SEXN:ASEXN|TRT01PN:TRTN",
      RowStyle  = "pct",                       # n (%)
      IncTotalCol = "Y")
#>   LSTVAR_ORD LSTVAR_LABEL LSTVAR_DECODE ROW ROWLABEL      COL1      COL4      COL5
#> 1      10001    Age Group          <=60   1    n (%) 12 ( 60.0) 12 ( 60.0) 24 ( 60.0)
```

`RowStyle = "pct1"` splits into two rows (a `n` row and a `(%)` row); `"nobs"` outputs only counts —
exactly the same effect as changing the StatStyle name in SAS.

With several `ColVars` and `IncMissCol = "Y"`, an extra overall `Total` column (ORD 299999,
`VAR = "COL_TOTAL"`) is appended after all column variables. Every record is counted once in that
column and its denominator is all denominator records of the row block.

### means()

```r
means(adsl,
      VarLists = "AGE WEIGHTBL",
      VarLabels = "Age (years)|Weight (kg)",
      ColVars  = "TRT01PN",
      VarFmts  = "AGE:AGE|WEIGHTBL:WEIGHTBL|TRT01PN:TRTN",
      RowStyle = "uni",        # N(Missing) / Mean(STD) / Median / Q1,Q3 / Min,Max
      IncTotalCol = "Y")
#>   LSTVAR_LABEL    ROWLABEL           COL1
#> 1   Age (years) N (Missing)         20 (0)
#> 2   Age (years)  Mean (STD)    66.5 (8.10)
#> 3   Age (years)      Median           66.0
#> 4   Age (years)      Q1, Q3     60.0, 71.5
#> 5   Age (years)    Min, Max         54, 85
```

The decimal rules match SAS: first take the raw data precision (capped at 3 places), then increment
according to `desp_*Decim` (mean/median/quantiles +1, std/stderr +2), with the final value never exceeding
`desp_defaultTotalDecim` (4 places). Override with `DecimVars` + StatDecim. The counts `NOBS` and
`NMISS` (the `N (Missing)` row) are always displayed as plain integers, whatever the raw data precision.
Quantiles use the SAS default `PCTLDEF=5` (equivalent to R's `quantile(type = 2)`).

### event()

```r
event(adae,
      VarLists  = "SOC PT",              # hierarchy: PT indented under SOC
      SortLists = "SOC PT | freqo",      # sort descending by total-column subject count
      ColVars   = "TRT01PN",
      VarFmts   = "SOC:SOCF|PT:PTF|TRT01PN:TRTN",
      RankVar   = "AESEV",               # subject counts keep the highest severity record
      DenDs     = adsl, DenColVars = "TRT01PN",
      RowStyle  = "event")               # two rows: n (%) / event
```

- `VarLists` variables do not need to be mapped in `VarFmts`: unmapped hierarchy variables use
  their data values directly as levels and labels, while a mapping (when given) supplies the
  decode text and order. `ColVars` / `RowVars` are still required in `VarFmts`.
- `NodupVars` determines how "subject count" counts unique values (defaults to `USUBJID`).
- `RankVar` de-duplication matches SAS `%event`: the subject count N comes from de-duplicated
  records (per hierarchy/sort prefix, one record per subject ranked by `RankVarOrder` on the
  `RankVar` format ORD), while the event count E still counts every record. When `RankVar` is
  also one of `RowVars` (e.g. `RowVars = "Grade", RankVar = "Grade"`), it is omitted from the
  de-duplication row key: subject counts are de-duplicated across grades and reported in the
  selected grade block, while E counts all records in every grade block. `ExcludeRankVarValues`
  rows are de-duplicated separately per excluded value (SAS `__exclude_rank_value_ndp`).
- `SortLists` supports the keywords `FREQ` / `FREQO` / `FREQ1..9` / `EVENT..`, where `O` denotes the total column.
- `IndentSpace`, `UncodePosition` (whether the "Not coded" row goes first or last), and
  `IncAnyRow` / `AnyRowTxt` map one-to-one to the SAS parameters of the same name.

### popno()

`%popno` does not build a table; it only extracts "how many subjects are in each group" for use in titles
and footnotes. In SAS it writes the global macro variables `pop1..popN`; in R it correspondingly creates
`pop1..popN` in the calling environment:

```r
popno(adsl,
      Where     = "SAFFL == 'Y'",   # equivalent to the SAS where statement
      PopVar    = "TRT01PN",
      PopVarFmt = "TRTN",           # SAS: VarFmts=PopVar:PopVarFmt
      IncTotal  = "Y")              # includes a Total row by default
#> pop1 pop2 pop3
#>   18   17   35

sprintf("TRT 1 (N=%d)", pop1)       # use directly in table headers
```

- Counting internally is just `ratio(RowStyle = "nobs")`, consistent with the macro's delegation path;
  when `IncTotal = "Y"` the last value is the total, i.e. `pop1`/`pop2` are the group counts and `pop3` is the total.
- The return value is an **invisible** named vector; `attr(x, "freq")` holds that count table.
  `Assign = "N"` only returns it without writing variables.
- `PopVar` accepts multiple variables (space-separated) with `PopVarFmt` matched one-to-one using `|`;
  in that case `popN` is numbered consecutively in table row order.

## Return Value

All three functions return a **wide** data.frame whose column order matches the SAS output dataset:

```
<RowVar>_ORD, <RowVar>_DECODE,      # sort key and display value of RowVars
LSTVAR_ORD, LSTVAR_LABEL, LSTVAR_DECODE,
GROUP_ORD,                          # int(LSTVAR_ORD/10000)*10000
ROW, ROWLABEL,                      # which row of StatStyle, and the row label
COL1 ... COLn                       # formatted text for each column group
```

`attr(x, "column.info")` gives the variable, ORD, label, and denominator N for each column, which can be
used directly to build headers (e.g. `TRT 1 (N=52)`).

When `OutDs` is given a string, the result is also assigned into the calling environment, making it easy
to keep SAS-style code; if omitted, the result is only returned. `Debug = "Y"` prints diagnostics such as
record counts and row counts after deduplication.

## Differences from the SAS Macros (intentional)

1. **`DenColVars` defaults to `ColVars`.** In SAS, leaving it blank means "all columns share one overall
   denominator", which is almost always wrong in by-arm tables. To fall back to the SAS behavior, pass
   `DenColVars = ""` explicitly.
2. **`ratio()` does not deduplicate via `NodupVars`**, consistent with SAS (it counts records);
   to count by subject use `event()` or deduplicate beforehand.
3. **`event()`'s `IncTotalRow` has no effect.** In SAS, the total row from VarLists is dropped in the event
   flow and the "total" is handled by `IncAnyRow`; this is kept consistent and the parameter is retained.
4. **With multiple `ColVars` and `IncMissCol = "Y"`, the overall `Total` column (ORD 299999) is
   counted once.** Every record is emitted into that column once (in the SAS source, each column
   variable outputs that row again, inflating the total column by N times). The column is only
   generated for this combination, consistent with the request that `IncMissCol = "Y"` enables it.
5. **Template keywords are replaced in descending order of length**, so `STD` does not consume the start of
   `STERR` (in the SAS `uni1` style, `STERR` gets mangled).
6. Percentage cells with a missing denominator: `ratio` drops `(%)` and keeps only the count (same as SAS),
   while `event` outputs `"0"` (same as SAS).
7. Percentage text follows the SAS `w.d` format including the width: digits are right aligned in `w`
   characters, so with `PctStyle = "5.1"` the value 8.1 becomes `"  8.1"` (`"100.0"` is not truncated).

## Directory Layout

```
R/utils.R       Low-level helpers: argument lists, SAS rounding, VarFmts/Where parsing
R/config.R      Options and StatFormat / StatStyle / StatDecim registries
R/read_config.R Workbook reader (MainConfig.xlsm → registries), desp_read_config()
R/mapping.R     value→ORD mapping, slot tables, row grid, record expansion, cell counting
R/output.R      Shared output assembly (template filling, denominators, column.info, OutDs)
R/ratio.R       ratio()
R/means.R       means() and its statistics / decimal helpers
R/event.R       event() and its hierarchy / de-duplication / sorting helpers
R/popno.R       popno()
inst/extdata/   MainConfig.xlsm bundled with the package (default for desp_read_config())
tests/          testthat test suite (built with the package, run automatically by R CMD check)
dev/            self-check scripts (selftest.R / edge.R / popno.R), not installed with the package
```

## Tests (testthat)

```r
R CMD check rdesp_0.1.0.tar.gz          # runs tests/testthat.R automatically
# or run only the tests (requires testthat to be installed):
Rscript -e 'library(testthat); library(rdesp); test_dir("rdesp/tests/testthat")'
```

Files in `tests/testthat/`:

| File | Coverage |
| --- | --- |
| `helper-rdesp.R` | Fixture data (adsl / adae) and config isolation: `local_desp()` restores formats / decim / options at the end of each test case |
| `test-ratio.R` | Basic n (%) table, column layout and `column.info`, Missing/Total rows and columns, multiple row styles, VarOrder/VarLabels, RowVars, denominator data, OutDs, PctStyle, unmapped values and `lenient_levels`, errors |
| `test-means.R` | uni / uni1 / uni3 rows, PCTLDEF=5 quantiles, STD/STERR/CV, by-column vs Total, empty and all-missing columns, decimal rules, DecimVars, multiple variables and VarOrder, RowVars, errors |
| `test-event.R` | SOC/PT hierarchy subject counts and event counts, AnyRow, IndentSpace, RankVar / ExcludeRankVarValues, NodupVars, SortLists `freqo`, UncodePosition, errors |
| `test-popno.R` | `pop1..popN` counts, IncTotal, Assign, three forms of Where, multiple PopVar, errors |
| `test-config.R` | StatFormat / StatStyle / StatDecim read/write and merge, `desp_options()`, `desp_reset()`, reading the bundled `MainConfig.xlsm` (no-argument default) and a missing-workbook error |
| `test-utils.R` | SAS-style rounding, key-value conversion, numeric/percentage formatting, longest-key-first template substitution, list splitting, Where evaluation |

## Self-checks

```r
Rscript dev/selftest.R     # reads MainConfig.xlsm + smoke tests for the three functions
Rscript dev/edge.R         # edge cases: missing rows / total rows / multiple column variables / RowVars
Rscript dev/popno.R        # popno() branches: Where / IncTotal / multiple variables / errors
```
