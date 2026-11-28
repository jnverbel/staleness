---
title: 'staleness: applying and calibrating published signals for updating meta-analyses in R'
tags:
  - R
  - meta-analysis
  - systematic reviews
  - evidence synthesis
  - research methodology
authors:
  - name: Javier Núñez
    orcid: 0009-0003-9770-4986
    affiliation: 1
affiliations:
  - name: Independent researcher
    index: 1
date: 27 November 2026
bibliography: paper.bib
---

# Summary

A meta-analysis is a photograph, not a standing fact. Because studies accrue
gradually and selectively over time [@xing2026], roughly a quarter of
systematic reviews go out of date within two years of publication and half
within five and a half [@shojania2007]. Between 1999 and 2007, five statistical
methods were proposed to detect when new evidence has rendered a completed
meta-analysis stale: recursive cumulative meta-analysis [@ioannidis1999;
@ioannidis2001], sufficiency and stability indicators [@mullen2001],
Barrowman's participant-ratio rule [@barrowman2003], the quantitative half of
the Ottawa method [@shojania2007; @mickenautsch2013], and prospective-power
simulation [@sutton2007].

`staleness` is an open-source R package that applies all five detectors to an
existing meta-analysis and the evidence published since, and backtests them
chronologically over any longitudinal stream of studies — built either from a
validated study table via `stream_from_data()` or from an `rma.uni` model via
`evidence_stream()` — so their domain eligibility, sensitivity, specificity, and
lead time can be measured rather than assumed. It performs no literature
searching or study screening [@marshall2019] and fits no models of its own,
delegating all meta-analytic estimation to `metafor` [@viechtbauer2010].

# Statement of need

Evidence-synthesis methodologists, clinical guideline developers, and review
surveillance teams [@ahmadzai2013; @garner2016; @elliott2014; @elliott2017]
periodically face a triage question: given limited capacity, which completed
reviews have accumulated enough quantitative movement to warrant a formal
update, and how reliable are published quantitative triggers at answering that
question? In the only comparative study to run all five statistical signals
side by side, two flagged zero of 80 Cochrane reviews and the remaining three
agreed at Kappa = 0.14, indistinguishable from chance [@pattanittum2012].

That comparison has remained unrepeated for over a decade because each signal
was published only as prose in a methods paper. Anyone wishing to evaluate a
published signal — or benchmark a newly proposed rule against the historical
ones — must first reimplement five procedures from disparate descriptions,
inviting silent discrepancies in scale handling, edge-case guards, and
evaluation targets. `staleness` provides a single, auditable measurement
harness designed around the methodological traps of retrospective evaluation:
preventing look-ahead bias across historical cuts, separating domain
inapplicability from negative verdicts, tracking definitional circularity
between detectors and evaluation criteria, and quantifying lead time ahead of
eventual shifts.

# State of the field

We could not find a reusable implementation of any of the five detectors on
CRAN. A reproducible audit of all 24,734 CRAN package descriptions as of
2026-08-09 (archived with its runner and per-hit adjudications in
`inst/cran-search/`) returns no implementation of the Ottawa quantitative
signals, Barrowman's participant ratio, or recursive cumulative meta-analysis as
an updating diagnostic; the claim is *we could not find one* rather than *none
exists* because the search inspects package metadata rather than source code
(`metafor` itself matches neither "cumulative meta-analysis" nor "fail-safe" in
its metadata while exporting `cumul()` and `fsn()`). Related R packages solve
adjacent or underlying pieces of the synthesis workflow: `metafor`
[@viechtbauer2010] and `meta` fit fixed- and random-effects models and compute
cumulative meta-analyses (`cumul()`) and fail-safe numbers (`fsn()`, also in
`fsn`) [@becker2005]; `RTSA` implements trial sequential analysis boundaries for
type-I error control under repeated testing [@wetterslev2008; @simmonds2017];
and `metagear` supports title and abstract screening [@marshall2019].

Building `staleness` as a dedicated package on top of `metafor` rather than
contributing individual functions upstream reflects a clear architectural
boundary. `metafor` is a general-purpose model-fitting engine operating on a
single dataset at a time. Evaluating updating triggers requires longitudinal
stream construction, chronological refitting across censored cut horizons,
cross-detector agreement matrices, review-clustered bootstrap calibration
(`pooled_calibration()`), and explicit tracking of target contamination —
abstractions orthogonal to model estimation that belong in a dedicated
surveillance and benchmarking layer.

# Software design

Four design choices govern the package's behaviour:

1. **Non-destructive tabular contract.** `validate_stream_data()` and
   `stream_from_data()` validate study tables before any model is fitted,
   returning structured `stream_data_diagnostic` objects rather than silently
   dropping incomplete rows, imputing values, or pooling repeated `study_id`
   entries. When dependence is explicitly permitted (`allow_dependence = TRUE`),
   a `dependent` flag travels on every downstream calibration and summary row,
   and `pooled_calibration()` withholds cluster-bootstrap intervals unless
   explicitly overridden.
2. **Three-way verdicts and contamination tracking.** A detector whose domain
   preconditions are unmet (for example, `barrowman()` on an already-significant
   prior, `ottawa()` or `rcma()` on single-group summaries, or `simulation()`
   with fewer than three prior studies) returns `not_applicable` with an
   explicit reason rather than `current`, preventing abstentions from inflating
   specificity. Three operational evaluation targets (`truth_shift()`,
   `truth_surprise()`, and `truth_conclusion()`) are provided for `backtest()`,
   and the detector–target pair that shares algebra (`rcma` against
   `truth_shift`) is recorded in `CONTAMINATED_PAIRS` and flagged on every
   output row.
3. **Declared, calibrated substitutions.** Two published procedures cannot be
   reproduced literally from study-level summaries without statistical
   invalidity or unavailable participant tables. `sufficiency_changepoint()`
   replaces the ordinary-least-squares slope on cumulative means [@mullen2001] —
   which lacks a valid null distribution and fired on 209 of 300 unchanging
   simulated series — with a permutation change-point statistic (`max_m |Z_m|`),
   renaming the function so the substitution is visible at the call site while
   retaining `detail$slope` as a non-deciding diagnostic. `simulation()`
   implements the study-level conditional-power operationalisation of
   @pattanittum2012 (Appendix S1) rather than the participant-level predictive
   formulation of @sutton2007 and @higgins2009. Both stochastic detectors report
   Wilson Monte Carlo intervals (`mc_se`, `mc_lo`, `mc_hi`, `near_threshold`)
   and restore `.Random.seed` on exit.
4. **Explicit scope boundaries.** Deciding when to update a review involves
   clinical relevance, emerging harms, and certainty of evidence [@garner2016;
   @ahmadzai2013]. `staleness` deliberately scores quantitative signals against
   transparent operational rules, serving as a measuring instrument rather than
   an automated updating policy.

# Research impact statement

`staleness` directly underpins a companion two-arm methodological investigation
archived on Zenodo (`10.5281/zenodo.22050351`). Using the reproducible scripts
bundled in `inst/applicability/` and `inst/calibration/`, the package enabled
the first unselected longitudinal sweep across 17 historical meta-analyses in
`metadat` (185 yearly cuts) and a pre-specified confirmatory evaluation across
6,686 consecutive Cochrane review version pairs from Europe PMC, uncovering why
two detectors are structurally inapplicable on 91% of historical cuts and why
the Ottawa risk-reduction ratio becomes unstable near the null. Community
readiness is enforced through 1,413 `testthat` expectations verified by mutation
testing, zero warnings or notes under `R CMD check`, three long-form vignettes,
and continuous integration across macOS, Windows, and Linux from R 4.2 to
R-devel.

# AI usage disclosure

Generative AI tools — Anthropic Claude (Claude 4 Sonnet and Opus model
families) and Google Gemini — were used during software development and
manuscript preparation to assist with adversarial edge-case auditing, unit and
mutation test scaffolding, documentation copy-editing, and literature
cross-checking. Every statistical formula, detector implementation, calibration
seed, test assertion, and sentence in `paper.md` and the package documentation
was independently inspected, executed against `metafor` and published benchmark
fixtures, and verified by the author, who assumes full responsibility for the
software and manuscript.

# Acknowledgements

`staleness` relies entirely on `metafor` [@viechtbauer2010] for meta-analytic
estimation and uses historical datasets curated in `metadat` for vignette
examples and longitudinal sweeps.

# References
