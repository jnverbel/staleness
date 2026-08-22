# Tabular stream constructor design

## Purpose

`staleness` currently constructs a `staleness_stream` from an already fitted
`metafor::rma.uni` object. This preserves the fitted analysis faithfully, but
requires users and future connectors to prepare and fit that object themselves.

This change adds a strict tabular entry point without expanding the package into
literature search, screening, deduplication, or a general data-cleaning system.
It must make common prepared data easier to use while preserving the package's
current safeguards against changing the estimand or looking ahead in time.

## Scope

The first increment provides:

- a public validator for the canonical tabular contract;
- a public constructor that fits a supported `metafor` model and delegates to
  `evidence_stream()`;
- explicit date normalization and provenance metadata;
- documentation, examples, and regression tests.

It does not provide adapters for `meta`, RevMan, or living-review platforms.
Those can be added later by translating their inputs into this contract. Search,
screening, deduplication, imputation, effect-size calculation from arm-level
data, and automatic resolution of dependent effects remain out of scope.

## Public API

```r
validate_stream_data(
  data,
  yi,
  vi = NULL,
  sei = NULL,
  date,
  study_id,
  measure,
  ni = NULL,
  outcome_id = NULL,
  allow_dependence = FALSE
)

stream_from_data(
  data,
  yi,
  vi = NULL,
  sei = NULL,
  date,
  study_id,
  measure,
  ni = NULL,
  outcome_id = NULL,
  method = "REML",
  test = "z",
  allow_dependence = FALSE
)
```

Column selectors are single character strings. Tidy evaluation is deliberately
not supported. `measure`, `method`, and `test` are scalar values, not column
selectors. The API exposes no `...` argument.

Exactly one of `vi` and `sei` is required. `ni` and `outcome_id` are optional.
One call represents one effect measure and one outcome. When `outcome_id` is
provided, all non-missing values must identify the same outcome, and missing
values are invalid.

## Canonical input contract

Each row is one effect estimate at one evidence time point.

| Value | Requirement |
|---|---|
| `study_id` | Present, non-missing, and unique unless dependence is explicitly allowed |
| `date` | Numeric year, `Date`, or unambiguous ISO `YYYY-MM-DD` text |
| `yi` | Numeric and finite effect on the declared analysis scale |
| `vi` | Numeric, finite, and strictly positive variance |
| `sei` | Numeric, finite, and strictly positive standard error |
| `measure` | One supported `metafor` measure for the entire call |
| `ni` | Optional numeric sample size; missing values are preserved |
| `outcome_id` | Optional column containing exactly one non-missing outcome identity |

No required analytic row may contain a missing value. The constructor never
imputes values, removes rows, chooses among duplicate rows, or repairs malformed
dates. A validation failure occurs before model fitting.

## Time normalization

Numeric values are treated as years in the same scale already accepted by
`evidence_stream()`. `Date` values and ISO date strings are converted to decimal
years. The conversion uses the fraction of the actual calendar year elapsed,
so leap years are handled by their true length. The beginning of a year is the
integer year and later dates are monotonically larger within that year.

Character dates must match ISO `YYYY-MM-DD` and form real calendar dates.
Ambiguous formats such as `03/04/2022` are rejected. Mixed date representations
within one column are rejected rather than guessed.

The provenance records the original date class and the conversion rule. The
normalized decimal years are the values passed to `evidence_stream()`.

## Validation and diagnostics

Both public functions use one internal validation and normalization pipeline.
This prevents a table from passing `validate_stream_data()` and then failing a
duplicated, inconsistent set of constructor checks.

Validation proceeds in this order:

1. Confirm that `data` is data-frame-like and each selector is one string.
2. Confirm that selected columns exist and that exactly one of `vi` and `sei`
   is supplied.
3. Validate IDs, effects, uncertainty, optional sample sizes, and dates by row.
4. Validate the scalar measure against the measures supported by the package.
5. Require one outcome when `outcome_id` is supplied.
6. Detect repeated study IDs and enforce `allow_dependence`.
7. Convert `sei` to `vi` using `sei^2` and normalize dates.
8. Return normalized analytic values and provenance for downstream fitting.

`validate_stream_data()` returns a documented diagnostic object rather than a
bare Boolean. It contains:

- `valid`;
- structured errors and warnings with codes, affected fields, row indices, and
  counts;
- the resolved column mapping;
- planned transformations;
- a compact summary of row count, measure, outcome, sample-size availability,
  and dependence status.

The diagnostic does not contain a second full copy of the input table. For
invalid input, user-facing messages show a bounded sample of affected row
indices while the structured condition records the total count.

`stream_from_data()` stops with the same structured diagnostic condition when
validation is unsuccessful. It does not proceed with the valid subset.

## Dependence

Repeated `study_id` values are rejected by default because multiple estimates
from one study are generally statistically dependent. Setting
`allow_dependence = TRUE` permits construction without attempting to model or
repair that dependence. The opt-in is recorded in provenance and propagated
through the same dependence mechanism currently used by `evidence_stream()` so
that eligibility and summaries remain auditable.

## Model fitting and delegation

After successful validation, `stream_from_data()`:

1. builds the minimal internal analytic data needed for fitting;
2. fits `metafor::rma(yi = yi, vi = vi, ni = ni, measure = measure,
   method = method, test = test)`, omitting `ni` when no sample-size column was
   selected;
3. calls `evidence_stream()` with normalized years, study IDs, optional sample
   sizes from the fitted model, and the declared measure;
4. attaches tabular-constructor provenance to the resulting
   `staleness_stream`.

Only `method` and `test` are exposed as fitting choices. They are validated
before fitting. There is no pass-through `...`: moderators, custom weights,
subsetting during the fit, Mantel-Haenszel or Peto fits, and other options that
historical cuts cannot reproduce remain unsupported.

When `ni` is selected, missing sample sizes are permitted but every observed
value must be finite and positive. Passing `ni` into the fit lets
`evidence_stream()` treat partial availability as model metadata, preserving its
current rule that an explicitly supplied incomplete `ni` vector is invalid.
Detectors that require sample sizes remain ineligible at cuts where the needed
values are unavailable.

The new route does not implement a second stream class or duplicate temporal
cut logic. Given equivalent inputs, the tabular route and the manual
`metafor::rma()` to `evidence_stream()` route must produce equivalent streams
and detector results.

## Provenance

The constructed stream records:

- that it originated from `stream_from_data()`;
- the original column mapping;
- measure and optional outcome identity;
- original date class and normalization rule;
- whether uncertainty came from `vi` or from squared `sei`;
- `method` and `test`;
- rows received and rows used, which must be equal;
- sample-size availability;
- whether dependence was detected and explicitly allowed;
- the constructor call.

The stream does not add a complete duplicate of the source table. The fitted
`metafor` object continues to hold the analytic data it needs; provenance
describes how those data were obtained.

## Errors and warnings

Errors must identify the violated rule, relevant column, total number of
affected rows, and a bounded sample of row indices when applicable. Important
error classes include:

- missing or invalid column selectors;
- absent columns;
- both or neither of `vi` and `sei`;
- missing or non-finite required values;
- non-positive variance or standard error;
- invalid or ambiguous dates;
- unsupported measure;
- multiple outcomes;
- repeated IDs without explicit dependence permission;
- unsupported `method` or `test`;
- a `metafor` fit that cannot satisfy `evidence_stream()` invariants.

Warnings are reserved for conditions that do not change the rows or estimand,
such as explicitly allowed dependence or incomplete optional `ni`. No warning
authorizes silent repair.

## Compatibility

`evidence_stream()` retains its current signature and behavior. Existing
detectors, `eligibility()`, `backtest()`, metrics, and serialized objects are not
changed by this feature. The new provenance field must be additive and must not
alter existing print or summary output unless that output explicitly requests
provenance.

The implementation adds no package dependency. `metafor` is already required.

## Testing

Tests cover:

- every structural and row-level validation rule;
- exact equivalence of supplied `vi` and squared `sei`;
- numeric years, `Date`, ISO strings, leap years, and rejected ambiguous dates;
- one-outcome enforcement;
- repeated IDs with and without `allow_dependence`;
- absent, partial, and complete optional `ni`;
- validation diagnostics and bounded row reporting;
- preservation of all provenance fields;
- equivalence between `stream_from_data()` and a manual `rma()` plus
  `evidence_stream()` flow;
- equivalence of downstream eligibility, detector, and backtest behavior;
- regression coverage for the unchanged `evidence_stream()` API;
- executable examples and a clean `R CMD check`.

Documentation updates include generated Rd pages, `NAMESPACE`, `README.md`, the
methods vignette, and `NEWS.md`.

## Success criteria

The feature is complete when a user with a prepared table can create an
auditable stream without first learning how to construct an `rma.uni` object,
while invalid or scientifically ambiguous inputs fail before fitting. The new
route must produce the same statistical and temporal behavior as the existing
manual route and must not weaken any current estimand or look-ahead safeguard.
