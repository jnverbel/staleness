# Tabular Stream Constructor Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add a strict, auditable `stream_from_data()` entry point and a reusable `validate_stream_data()` diagnostic for prepared tabular meta-analysis data.

**Architecture:** A new focused `R/stream-from-data.R` owns column resolution, row diagnostics, date normalization, fitting, and provenance. It calls the existing `evidence_stream()` for stream construction, so temporal ordering, dependence propagation, snapshot refitting, and detector behavior keep one implementation. The validator and constructor share one private normalization function; the constructor never cleans or subsets invalid input.

**Tech Stack:** R >= 4.2, base R, `metafor`, roxygen2, testthat edition 3.

**Spec:** `docs/superpowers/specs/2026-08-22-tabular-stream-constructor-design.md`

## Global Constraints

- Add no package dependency; `metafor` is already imported.
- Column selectors are single non-empty character strings; do not add tidy evaluation.
- Require exactly one of `vi` and `sei` and never impute, repair, or drop a row.
- One call represents one scalar `measure` and, when supplied, one `outcome_id`.
- Accept numeric years, `Date`, and strict ISO `YYYY-MM-DD`; reject ambiguous character dates.
- Reject duplicate `study_id` values unless `allow_dependence = TRUE`.
- Expose only `method` and `test` as fitting controls; do not add `...`.
- Preserve the public signature and behavior of `evidence_stream()` and all downstream functions.
- Rows received and rows used must always be equal.

## File structure

- Create `R/stream-from-data.R`: public API, diagnostic class, private column/date/row validation, model fitting, and provenance attachment.
- Create `tests/testthat/test-stream-from-data.R`: all contract, diagnostic, equivalence, provenance, and downstream regression tests.
- Modify `README.md`: make the direct tabular route the first usage example and retain the manual route.
- Modify `vignettes/methods.Rmd`: explain the canonical input contract, conversions, dependence, and equivalence with `evidence_stream()`.
- Modify `NEWS.md`: announce the two public functions and their boundaries.
- Regenerate `NAMESPACE`, `man/stream_from_data.Rd`, and `man/validate_stream_data.Rd` from roxygen comments; do not hand-edit generated files.

---

### Task 1: Diagnostic object and structural validation

**Files:**
- Create: `R/stream-from-data.R`
- Create: `tests/testthat/test-stream-from-data.R`
- Generated: `man/validate_stream_data.Rd`
- Generated: `NAMESPACE`

**Interfaces:**
- Produces: `validate_stream_data(data, yi, vi = NULL, sei = NULL, date, study_id, measure, ni = NULL, outcome_id = NULL, allow_dependence = FALSE)` returning class `stream_data_diagnostic`.
- Produces: private `validate_and_normalize_stream_data(...)` returning the diagnostic plus private normalized values when valid.
- Produces: private issue records with fields `level`, `code`, `field`, `rows`, `count`, and `message`.
- Consumes: existing package constants and base R only.

- [ ] **Step 1: Write failing tests for the public diagnostic shape**

Create `tests/testthat/test-stream-from-data.R` with a minimal valid fixture and assertions that the new function is exported and returns a compact structured object:

```r
stream_table <- function() {
  data.frame(
    effect = c(log(0.80), log(0.74), log(0.70), log(0.67)),
    variance = c(0.04, 0.03, 0.025, 0.02),
    published = 2018:2021,
    trial = paste0("T", 1:4),
    n = c(120, 150, 180, 210),
    outcome = "mortality",
    stringsAsFactors = FALSE
  )
}

test_that("validate_stream_data returns a compact structured diagnostic", {
  d <- stream_table()
  x <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n",
    outcome_id = "outcome"
  )

  expect_s3_class(x, "stream_data_diagnostic")
  expect_true(x$valid)
  expect_length(x$errors, 0)
  expect_named(x$columns,
               c("yi", "vi", "sei", "date", "study_id", "ni", "outcome_id"))
  expect_equal(x$summary$rows_received, 4L)
  expect_equal(x$summary$rows_used, 4L)
  expect_equal(x$summary$measure, "RR")
  expect_false(any(vapply(x, identical, logical(1), d)))
})
```

- [ ] **Step 2: Run the focused test and verify the missing API failure**

Run:

```bash
Rscript -e 'testthat::test_file("tests/testthat/test-stream-from-data.R", reporter="summary")'
```

Expected: FAIL because `validate_stream_data()` does not exist.

- [ ] **Step 3: Implement the diagnostic skeleton and shared result builder**

Add roxygen documentation and these concrete internal shapes to `R/stream-from-data.R`:

```r
new_stream_issue <- function(level, code, field, rows = integer(), message) {
  list(level = level, code = code, field = field,
       rows = as.integer(rows), count = as.integer(length(rows)),
       message = message)
}

new_stream_diagnostic <- function(errors, warnings, columns, transformations,
                                  summary, normalized = NULL) {
  structure(
    list(valid = length(errors) == 0L, errors = errors, warnings = warnings,
         columns = columns, transformations = transformations,
         summary = summary, normalized = normalized),
    class = "stream_data_diagnostic"
  )
}

#' Validate prepared data for an evidence stream
#'
#' Checks the complete tabular contract used by [stream_from_data()] without
#' fitting a model. Invalid rows are reported and are never removed or repaired.
#'
#' @param data A data frame containing one effect estimate per row.
#' @param yi,date,study_id Single character strings naming the effect,
#'   publication-time, and study-identifier columns.
#' @param vi,sei Exactly one single character string naming a variance or
#'   standard-error column.
#' @param measure A single effect-measure label accepted by [metafor::rma()].
#' @param ni Optional single character string naming sample sizes.
#' @param outcome_id Optional single character string naming the outcome.
#' @param allow_dependence Whether repeated study identifiers are accepted.
#' @return A `stream_data_diagnostic` with `valid`, structured `errors` and
#'   `warnings`, resolved `columns`, planned `transformations`, and `summary`.
#' @export
validate_stream_data <- function(data, yi, vi = NULL, sei = NULL, date,
                                 study_id, measure, ni = NULL,
                                 outcome_id = NULL,
                                 allow_dependence = FALSE) {
  x <- validate_and_normalize_stream_data(
    data, yi, vi, sei, date, study_id, measure, ni, outcome_id,
    allow_dependence
  )
  x$normalized <- NULL
  x
}
```

Initially make `validate_and_normalize_stream_data()` resolve arguments and return a valid diagnostic for the fixture. Keep `normalized` private by removing it in the public wrapper.

- [ ] **Step 4: Run the focused test and generate documentation**

Run:

```bash
Rscript -e 'devtools::document(); testthat::test_file("tests/testthat/test-stream-from-data.R", reporter="summary")'
```

Expected: PASS and `NAMESPACE` contains `export(validate_stream_data)`.

- [ ] **Step 5: Add failing tests for structural errors**

Append table-driven assertions for non-data-frame input, non-scalar/empty selectors, missing columns, both/neither uncertainty selectors, non-scalar measure, and non-logical `allow_dependence`:

```r
test_that("structural mistakes are returned as coded diagnostics", {
  d <- stream_table()
  neither <- validate_stream_data(
    d, yi = "effect", date = "published", study_id = "trial", measure = "RR"
  )
  both <- validate_stream_data(
    d, yi = "effect", vi = "variance", sei = "variance",
    date = "published", study_id = "trial", measure = "RR"
  )
  absent <- validate_stream_data(
    d, yi = "not_there", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )

  expect_false(neither$valid)
  expect_true(any(vapply(neither$errors, `[[`, "", "code") ==
                    "uncertainty_required"))
  expect_true(any(vapply(both$errors, `[[`, "", "code") ==
                    "uncertainty_exclusive"))
  expect_true(any(vapply(absent$errors, `[[`, "", "code") ==
                    "column_missing"))
})
```

- [ ] **Step 6: Run tests to verify that structural cases fail**

Run the focused file. Expected: FAIL because the skeleton does not yet emit the required issue codes.

- [ ] **Step 7: Implement deterministic structural validation**

Implement private helpers with no conditions thrown for ordinary invalid input:

```r
is_column_selector <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

selected_stream_columns <- function(yi, vi, sei, date, study_id, ni,
                                    outcome_id) {
  list(yi = yi, vi = vi, sei = sei, date = date, study_id = study_id,
       ni = ni, outcome_id = outcome_id)
}
```

Accumulate issues in argument order. If shape or column-existence checks fail, return a diagnostic without indexing invalid columns. Validate `measure` as one non-empty string and `allow_dependence` as one non-missing logical. Set `rows_used` to `0L` for invalid structural input and equal it to `rows_received` only after all row checks pass.

- [ ] **Step 8: Run the focused tests and commit Task 1**

Run:

```bash
Rscript -e 'testthat::test_file("tests/testthat/test-stream-from-data.R", reporter="summary")'
git add R/stream-from-data.R tests/testthat/test-stream-from-data.R NAMESPACE man/validate_stream_data.Rd
git commit -m "Add tabular stream diagnostics"
```

Expected: PASS; commit contains only diagnostic structure and structural validation.

---

### Task 2: Row validation and date normalization

**Files:**
- Modify: `R/stream-from-data.R`
- Modify: `tests/testthat/test-stream-from-data.R`

**Interfaces:**
- Consumes: `validate_and_normalize_stream_data(...)` and issue records from Task 1.
- Produces: private `decimal_year(date)` returning numeric years and a transformation label.
- Produces: valid private `normalized` list with `yi`, `vi`, `date`, `study_id`, `ni`, and `outcome_id` in original row order.

- [ ] **Step 1: Write failing row-validation tests**

Add tests that mutate a copy of the fixture and inspect exact codes, row indices, and counts:

```r
test_that("required analytic values are checked by row without dropping", {
  d <- stream_table()
  d$effect[c(2, 4)] <- c(NA_real_, Inf)
  d$variance[3] <- 0
  d$trial[1] <- NA_character_

  x <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )

  codes <- vapply(x$errors, `[[`, "", "code")
  expect_true(all(c("effect_non_finite", "variance_non_positive",
                    "study_id_missing") %in% codes))
  effect_issue <- x$errors[[match("effect_non_finite", codes)]]
  expect_equal(effect_issue$rows, c(2L, 4L))
  expect_equal(effect_issue$count, 2L)
  expect_equal(x$summary$rows_used, 0L)
})

test_that("optional sample sizes may be missing but observed values are positive", {
  d <- stream_table()
  d$n[2] <- NA_real_
  ok <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n"
  )
  d$n[3] <- -1
  bad <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n"
  )

  expect_true(ok$valid)
  expect_true(any(vapply(ok$warnings, `[[`, "", "code") == "ni_incomplete"))
  expect_false(bad$valid)
  expect_true(any(vapply(bad$errors, `[[`, "", "code") == "ni_non_positive"))
})
```

- [ ] **Step 2: Run the focused tests and verify failure**

Expected: FAIL because row-level issue collection is absent.

- [ ] **Step 3: Implement row validation and `sei` conversion**

Validate `yi`, selected uncertainty, `date`, `study_id`, optional `ni`, and optional `outcome_id` without allowing `metafor` to omit rows. Use `which()` to preserve exact one-based row numbers. For a valid `sei` route, construct `vi <- as.numeric(sei)^2` and record:

```r
transformations$uncertainty <- list(
  source = "sei",
  rule = "vi = sei^2"
)
```

For `vi`, record `source = "vi"` and `rule = "identity"`. Require finite, strictly positive `vi` and `sei`; require observed `ni` values to be finite and positive while retaining `NA`.

- [ ] **Step 4: Add failing date-normalization tests**

```r
test_that("Date and strict ISO input become leap-aware decimal years", {
  d <- stream_table()
  d$published <- as.Date(c("2020-01-01", "2020-07-02",
                           "2020-12-31", "2021-01-01"))
  date_diag <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  d$published <- format(d$published, "%Y-%m-%d")
  iso_diag <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )

  expect_true(date_diag$valid)
  expect_true(iso_diag$valid)
  expect_equal(date_diag$transformations$date$rule,
               "decimal year using elapsed days / days in calendar year")
  expect_equal(iso_diag$transformations$date$rule,
               date_diag$transformations$date$rule)
})

test_that("ambiguous and impossible character dates are rejected", {
  d <- stream_table()
  d$published <- c("2020-01-01", "03/04/2021", "2022-02-30", "2023-01-01")
  x <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  expect_false(x$valid)
  expect_true(any(vapply(x$errors, `[[`, "", "code") == "date_invalid"))
})
```

- [ ] **Step 5: Implement strict, leap-aware date conversion**

Implement the conversion using base R:

```r
dates_to_decimal_year <- function(x) {
  year <- as.integer(format(x, "%Y"))
  start <- as.Date(sprintf("%04d-01-01", year))
  next_start <- as.Date(sprintf("%04d-01-01", year + 1L))
  year + as.numeric(x - start) / as.numeric(next_start - start)
}
```

Numeric dates must be finite. `Date` is converted directly. Character dates must match `^[0-9]{4}-[0-9]{2}-[0-9]{2}$`; parse with `as.Date()`, suppressing only its expected parse warning, and reject every `NA`. Reject factors and POSIX date-times because they are not among the approved representations. Record original class and either `identity (numeric years)` or the decimal-year rule.

- [ ] **Step 6: Add failing outcome and dependence tests**

```r
test_that("one call contains one outcome", {
  d <- stream_table()
  d$outcome[4] <- "hospitalisation"
  x <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", outcome_id = "outcome"
  )
  expect_false(x$valid)
  expect_true(any(vapply(x$errors, `[[`, "", "code") == "multiple_outcomes"))
})

test_that("dependence requires an explicit opt-in and remains visible", {
  d <- stream_table()
  d$trial[2] <- d$trial[1]
  refused <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  allowed <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", allow_dependence = TRUE
  )
  expect_true(any(vapply(refused$errors, `[[`, "", "code") ==
                    "dependent_estimates"))
  expect_true(allowed$valid)
  expect_true(allowed$summary$dependent)
  expect_true(any(vapply(allowed$warnings, `[[`, "", "code") ==
                    "dependence_allowed"))
})
```

- [ ] **Step 7: Implement outcome and dependence checks, then run tests**

Require non-missing `outcome_id` values and `length(unique(outcome)) == 1L`. Detect duplicated IDs with `duplicated()` in both directions so the issue rows name every row in a repeated group. Emit an error unless opted in; otherwise emit `dependence_allowed` and set `summary$dependent = TRUE`.

Run the focused test file. Expected: PASS.

- [ ] **Step 8: Commit Task 2**

```bash
git add R/stream-from-data.R tests/testthat/test-stream-from-data.R
git commit -m "Validate and normalize tabular evidence"
```

---

### Task 3: Constructor, fitting, and provenance

**Files:**
- Modify: `R/stream-from-data.R`
- Modify: `tests/testthat/test-stream-from-data.R`
- Generated: `man/stream_from_data.Rd`
- Generated: `NAMESPACE`

**Interfaces:**
- Consumes: the private normalized diagnostic from Tasks 1–2 and existing `evidence_stream(ma, date, study_id, ni = NULL, allow_dependence = FALSE)`.
- Produces: `stream_from_data(...)` returning `staleness_stream` with additive `$provenance$tabular`.

- [ ] **Step 1: Write failing constructor equivalence tests**

```r
test_that("stream_from_data is equivalent to the manual metafor route", {
  d <- stream_table()
  direct <- stream_from_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n", method = "FE"
  )
  ma <- metafor::rma(yi = d$effect, vi = d$variance, ni = d$n,
                     measure = "RR", method = "FE", test = "z")
  manual <- evidence_stream(ma, date = d$published, study_id = d$trial)

  fields <- c("yi", "vi", "ni", "date", "study_id", "dependent",
              "measure", "method", "test", "weighted", "tau2_fix", "k")
  expect_equal(direct[fields], manual[fields])
  expect_equal(snapshot_at(direct, 2020), snapshot_at(manual, 2020),
               tolerance = 1e-12)
  expect_equal(eligibility(direct), eligibility(manual))
})

test_that("sei and vi routes create equivalent streams", {
  d <- stream_table()
  d$se <- sqrt(d$variance)
  by_vi <- stream_from_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  by_se <- stream_from_data(
    d, yi = "effect", sei = "se", date = "published",
    study_id = "trial", measure = "RR"
  )
  expect_equal(by_se$vi, by_vi$vi, tolerance = 1e-15)
})
```

- [ ] **Step 2: Run tests and verify the constructor is missing**

Expected: FAIL because `stream_from_data()` does not exist.

- [ ] **Step 3: Implement constructor and diagnostic condition**

Add roxygen documentation mirroring the approved signature. Use a single private condition formatter whose message includes each issue's field, count, and at most the first ten rows:

```r
stop_stream_diagnostic <- function(x, call = sys.call(-1L)) {
  messages <- vapply(x$errors, function(issue) issue$message, character(1))
  cond <- structure(
    list(message = paste(messages, collapse = "\n"), call = call,
         diagnostic = x),
    class = c("stream_data_error", "error", "condition")
  )
  stop(cond)
}
```

Implement the constructor flow:

```r
stream_from_data <- function(data, yi, vi = NULL, sei = NULL, date,
                             study_id, measure, ni = NULL,
                             outcome_id = NULL, method = "REML", test = "z",
                             allow_dependence = FALSE) {
  checked <- validate_and_normalize_stream_data(
    data, yi, vi, sei, date, study_id, measure, ni, outcome_id,
    allow_dependence
  )
  if (!checked$valid) stop_stream_diagnostic(checked)
  x <- checked$normalized

  fit_args <- list(yi = x$yi, vi = x$vi, measure = measure,
                   method = method, test = test)
  if (!is.null(x$ni)) fit_args$ni <- x$ni
  ma <- do.call(metafor::rma, fit_args)
  stream <- evidence_stream(ma, date = x$date, study_id = x$study_id,
                            allow_dependence = allow_dependence)
  stream$provenance <- list(tabular = checked$provenance)
  stream
}
```

Validate `method` and `test` as scalar non-empty strings before fitting. Wrap only fitting errors to prefix them with `stream_from_data()` context while preserving the original condition text; do not convert warnings or suppress `metafor` diagnostics.

- [ ] **Step 4: Run equivalence tests and correct fitting details**

Run the focused file. Expected: PASS. Confirm that partial `ni` reaches `ma$ni` and `evidence_stream()` without passing `ni` explicitly; if `metafor::rma()` does not retain an explicitly supplied partial vector, assign only `ma$ni <- x$ni` immediately after fitting and add a test pinning that narrow compatibility bridge.

- [ ] **Step 5: Write failing provenance and invalid-constructor tests**

```r
test_that("tabular provenance records every transformation without source data", {
  d <- stream_table()
  d$published <- as.Date(sprintf("%d-07-01", 2018:2021))
  s <- stream_from_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n",
    outcome_id = "outcome", method = "FE"
  )
  p <- s$provenance$tabular
  expect_equal(p$columns$yi, "effect")
  expect_equal(p$measure, "RR")
  expect_equal(p$outcome, "mortality")
  expect_equal(p$date$original_class, "Date")
  expect_equal(p$uncertainty$source, "vi")
  expect_equal(p$rows_received, p$rows_used)
  expect_equal(p$rows_used, 4L)
  expect_false(any(vapply(p, identical, logical(1), d)))
})

test_that("the constructor stops with its complete diagnostic", {
  d <- stream_table()
  d$variance[2] <- 0
  err <- expect_error(
    stream_from_data(d, yi = "effect", vi = "variance",
                     date = "published", study_id = "trial", measure = "RR"),
    class = "stream_data_error"
  )
  expect_false(err$diagnostic$valid)
  expect_equal(err$diagnostic$errors[[1]]$rows, 2L)
})
```

- [ ] **Step 6: Implement exact provenance and bounded messages**

Populate `checked$provenance` before returning the private diagnostic with:

```r
list(
  constructor = "stream_from_data",
  columns = checked$columns,
  measure = measure,
  outcome = normalized_outcome,
  date = checked$transformations$date,
  uncertainty = checked$transformations$uncertainty,
  method = method,
  test = test,
  rows_received = nrow(data),
  rows_used = nrow(data),
  ni_available = if (is.null(x$ni)) 0L else sum(is.finite(x$ni)),
  dependence_detected = anyDuplicated(x$study_id) > 0L,
  allow_dependence = allow_dependence,
  call = match.call()
)
```

Because `method`, `test`, and `call` exist only in the constructor, add them to provenance there after shared validation rather than adding fictitious defaults to the public validator.

- [ ] **Step 7: Test allowed dependence and partial sample sizes end to end**

Add assertions that the constructor emits the existing dependence warning, returns `$dependent = TRUE`, preserves partial `$ni`, and makes `barrowman()` ineligible only when a requested cut sums missing sample sizes. Run both the focused file and existing dependence tests:

```bash
Rscript -e 'testthat::test_file("tests/testthat/test-stream-from-data.R", reporter="summary"); testthat::test_file("tests/testthat/test-dependence-propagation.R", reporter="summary")'
```

Expected: PASS.

- [ ] **Step 8: Generate docs and commit Task 3**

```bash
Rscript -e 'devtools::document()'
git add R/stream-from-data.R tests/testthat/test-stream-from-data.R NAMESPACE man/stream_from_data.Rd man/validate_stream_data.Rd
git commit -m "Construct evidence streams from tables"
```

---

### Task 4: Downstream behavior and compatibility regression

**Files:**
- Modify: `tests/testthat/test-stream-from-data.R`
- Modify only if a failing regression proves necessary: `R/evidence_stream.R`

**Interfaces:**
- Consumes: completed `stream_from_data()` and all existing downstream public functions.
- Produces: regression evidence that the new route does not alter existing behavior.

- [ ] **Step 1: Add downstream equivalence tests**

Use a six-study fixture so yearly backtests have enough cuts. Build one stream by each route, then compare:

```r
test_that("tabular and manual streams have identical downstream behavior", {
  d <- data.frame(
    yi = log(c(.95, .90, .84, .80, .75, .72)),
    vi = c(.08, .07, .06, .05, .04, .03),
    year = 2000:2005,
    id = paste0("S", 1:6)
  )
  tabular <- stream_from_data(
    d, yi = "yi", vi = "vi", date = "year", study_id = "id",
    measure = "RR", method = "FE"
  )
  manual <- evidence_stream(
    metafor::rma(d$yi, d$vi, measure = "RR", method = "FE"),
    date = d$year, study_id = d$id
  )

  methods <- c("rcma", "ottawa", "barrowman")
  expect_equal(check_currency(snapshot_at(tabular, 2002),
                              window_between(tabular, 2002, 2005),
                              methods = methods),
               check_currency(snapshot_at(manual, 2002),
                              window_between(manual, 2002, 2005),
                              methods = methods))
  expect_equal(backtest(tabular, cuts = 2002:2004,
                        methods = methods)$results,
               backtest(manual, cuts = 2002:2004,
                        methods = methods)$results)
})
```

- [ ] **Step 2: Run the focused test and investigate any real mismatch**

Expected: PASS. The test compares documented analytic results rather than whole
backtest objects because only the tabular stream should carry tabular
provenance. Do not delete that provenance or modify existing numerical behavior
to force whole-object equality.

- [ ] **Step 3: Run the complete test suite before documentation changes**

```bash
Rscript -e 'testthat::test_local(reporter="summary", stop_on_failure=TRUE)'
```

Expected: all existing and new tests PASS. Any failure in an existing `evidence_stream()` test is a compatibility regression and must be fixed before continuing.

- [ ] **Step 4: Commit the regression coverage**

```bash
git add tests/testthat/test-stream-from-data.R R/evidence_stream.R
git commit -m "Verify tabular stream compatibility"
```

Omit `R/evidence_stream.R` from `git add` when it did not require a change.

---

### Task 5: User documentation and release note

**Files:**
- Modify: `README.md`
- Modify: `vignettes/methods.Rmd`
- Modify: `NEWS.md`
- Modify: `R/stream-from-data.R`
- Generated: `man/stream_from_data.Rd`
- Generated: `man/validate_stream_data.Rd`

**Interfaces:**
- Consumes: final public APIs from Tasks 1–3.
- Produces: runnable examples and an explicit boundary between preparation, construction, and screening.

- [ ] **Step 1: Add the direct tabular route to the README**

Before the current manual `rma()` route, add a runnable example using the existing `es` data:

```r
stream <- stream_from_data(
  es,
  yi = "yi",
  vi = "vi",
  date = "year",
  study_id = "trial",
  measure = "RR"
)
```

State immediately that inputs are already extracted and screened, that no rows are silently removed, and that `validate_stream_data()` previews issues without fitting. Retain the manual `evidence_stream()` example for analysts who already have an `rma.uni` model.

- [ ] **Step 2: Add the canonical contract to the methods vignette**

Add a short “Preparing a stream from a table” section containing:

- the required fields (`study_id`, `date`, `yi`, one of `vi`/`sei`, scalar `measure`);
- optional `ni` and single-outcome `outcome_id`;
- strict ISO and decimal-year behavior;
- the `allow_dependence` warning;
- an example calling the validator, checking `diagnostic$valid`, and constructing the stream;
- a statement that table construction and manual `rma()` construction delegate to the same `evidence_stream()` logic.

- [ ] **Step 3: Add NEWS and complete roxygen examples**

At the top of `NEWS.md` under version `0.2.0`, add a subsection announcing:

- `stream_from_data()` as a canonical strict tabular entry point;
- `validate_stream_data()` as a non-fitting structured diagnostic;
- supported date formats and recorded conversions;
- explicit non-goals: no searching, screening, imputation, mixed outcomes, or automatic dependence correction.

Ensure both help pages contain small examples based only on `data.frame()` and installed imports; examples must not require `metadat`.

- [ ] **Step 4: Regenerate documentation and run documentation tests**

```bash
Rscript -e 'devtools::document(); testthat::test_file("tests/testthat/test-documentation.R", reporter="summary"); testthat::test_file("tests/testthat/test-readme.R", reporter="summary")'
```

Expected: PASS; generated Rd usage matches the approved signatures exactly.

- [ ] **Step 5: Commit Task 5**

```bash
git add README.md vignettes/methods.Rmd NEWS.md R/stream-from-data.R NAMESPACE man/stream_from_data.Rd man/validate_stream_data.Rd
git commit -m "Document tabular stream construction"
```

---

### Task 6: Full package verification

**Files:**
- Modify only when a verification failure identifies a feature-related defect.

**Interfaces:**
- Consumes: all implementation and documentation tasks.
- Produces: a clean source tree and package-level verification evidence.

- [ ] **Step 1: Run formatting and static repository checks**

```bash
git diff --check
Rscript -e 'parse(file="R/stream-from-data.R"); cat("parse: OK\n")'
```

Expected: no whitespace errors and `parse: OK`.

- [ ] **Step 2: Run the complete R test suite**

```bash
Rscript -e 'testthat::test_local(reporter="summary", stop_on_failure=TRUE)'
```

Expected: all tests PASS with no unexpected warnings.

- [ ] **Step 3: Build and check the package**

Use a temporary directory outside the repository for artifacts:

```bash
check_dir=$(mktemp -d)
(cd "$check_dir" && R CMD build "/Users/Apps/Desktop/Proyectos R/Staleness")
R CMD check --no-manual "$check_dir"/staleness_0.2.0.tar.gz --output="$check_dir"
```

Expected: `R CMD check` completes with no errors or warnings. Record any pre-existing NOTE separately; do not conceal it by weakening checks.

- [ ] **Step 4: Inspect the final diff and repository state**

```bash
git status --short
git diff HEAD~5 --stat
git log -6 --oneline
```

Expected: only intended feature files are present; no build artifacts, caches, or unrelated user changes are included.

- [ ] **Step 5: Commit any verification-only correction**

If verification required a correction, rerun the narrow failing command and then the full suite before committing:

Stage each concrete file named by `git status --short` only after confirming it
belongs to this feature, then commit with:

```bash
git commit -m "Fix tabular stream verification findings"
```

If no correction was necessary, do not create an empty commit.
