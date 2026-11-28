# staleness

<!-- badges: start -->
[![R-CMD-check](https://github.com/jnverbel/staleness/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/jnverbel/staleness/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.22050351.svg)](https://doi.org/10.5281/zenodo.22050351)
<!-- badges: end -->

A meta-analysis is a photograph, not a standing fact. Roughly a quarter of
systematic reviews are out of date within two years of publication, and half
within five and a half (Shojania et al., 2007). Five statistical methods for
detecting this were published between 1999 and 2007, and we could not find a
reusable software implementation of any of them. Searching the metadata of all
24,734 CRAN packages on 2026-08-09 returns no implementation of the Ottawa
method, of Barrowman, or of recursive cumulative meta-analysis as an updating
diagnostic; every hit on those names is a false positive, listed one by one in
`inst/cran-search/`. The building blocks are there — `metafor` computes
cumulative meta-analyses and Rosenthal's fail-safe N, `fsn` and `meta` cover
pieces of the same ground, and `metagear` screens literature, which is the half
of the problem this package does not touch — but the assembled detectors are
not. Which is also why nobody has ever been able to run all five against real
history and see how they behave.

**We did, and they failed.** All five are implemented here and were run against
held-out historical evidence under a protocol frozen before the evidence was
opened. On 560 consecutive pairs of Cochrane review versions, the three that
can be evaluated from pooled estimates alone say `out_of_date` on 1.5%, 6.2%
and 4.8% of the pairs they answer, while between 8.6% and 52% of those pairs
carry a changed conclusion depending on whether the outcome is read off
Cochrane's controlled vocabulary alone or off the calibrated text screen. None
comes near the 0.60 sensitivity the protocol asked for under any labelling.
The result, including a defect in its pre-specified outcome threshold and a
six-arm post-hoc audit, is in [`corpus/RESULTS.md`](https://github.com/jnverbel/staleness/blob/main/corpus/RESULTS.md).

**And even where the estimate can move, the detectors barely stir.** Within the
560 pre-specified pairs — selected by matching the first reported abstract
effect, which favours minimally edited abstracts (75.2% carry an identical estimate)
— 45% of pairs with a changed conclusion show zero movement in that matched
estimate, capping sensitivity at 0.55 on that set. Expanding post hoc across
*all* effects in each abstract (`n = 933` pairs) and restricting to updates
where the study count demonstrably grew (`n = 230`, where the ceiling rises to
0.62) still leaves all three detectors at or below 0.21 sensitivity.

So this package will not tell you when to update a review, and there is now
evidence rather than suspicion behind that sentence. What it is for is
everything that produced those two paragraphs: running a published detector
against real history, measuring how often it can be asked at all, and finding
out where it breaks. The five are worked examples of methods failing in public.
The machinery is for whatever gets proposed next.

That search is reproducible and dated, and it says *we did not find one*
rather than *none exists*: it reads package metadata, not source code, and
`metafor` itself would not turn up under "cumulative meta-analysis" because
its `Description` never uses the phrase. See `inst/cran-search/README.md`.

`staleness` does two things:

- Applies the five published detectors to an existing meta-analysis and the
  evidence published since, reporting what each signal says and when it
  declines to answer.
- Backtests those detectors against historical evidence, so their
  sensitivity, specificity and — a metric prior evaluations of these five
  signals have not reported — lead time can be measured with data rather than
  assumed from the methods papers.

Applying a published method is not the same as endorsing it, and the second
job keeps finding that out. Where a source's own statistic turns out to be
invalid — not merely weak, but unable to distinguish change from no change —
the package substitutes a calibrated one, keeps computing and reporting the
original as a diagnostic, and **renames the detector** so the substitution
travels with the name instead of hiding behind it. That is why the third
detector is `sufficiency_changepoint()` and not `sufficiency()`.

The package performs no literature searching, no study screening, and no
meta-analysis fitting of its own. It is built entirely on `metafor`.

## What this establishes, and what it does not

Read this before the numbers, because it bounds every one of them.

**It is a measuring instrument, not an updating strategy.** Deciding when to
update a review is not a statistical question alone: the consensus checklist
(Garner et al., 2016) treats the pooled estimate as one input among several,
alongside whether the question is still relevant and whether a recommendation
would change. Four of the six signals in the Ottawa method itself are
qualitative and no program can infer them from `yi` and `vi`. If you want a
tool that tells a review team when to update, this is not it and cannot become
it.

**The evaluation targets are not outcomes.** `calibration()` scores a detector
against `truth_shift()`, `truth_surprise()` or `truth_conclusion()`, and all
three observe *the pooled estimate moving*. None of them observes what a
review team did, whether a recommendation changed, or whether anyone was
harmed by acting on the old estimate. A sensitivity of 0.32 means "agreed with
a stated rule about the estimate 32% of the time", not "was right 32% of the
time". And `truth_shift` and `truth_surprise` share the identical numerator —
they are one distance on two scales, not two independent checks.

**The historical evidence is 17 reviews, and they are not a sample.** The
sweep in `inst/applicability/` covers the 17 of `metadat`'s 110 data frames
that can carry a backtest. 54 of the 93 exclusions are for the single reason
that the dataset records no per-study publication year. Datasets that do
record one skew towards the well-curated classics, so the surviving 17 are a
convenience set whose selection may correlate with what is being measured.
Which direction, if any, is unknown.

**Only Arm B is held out.** In Arm A — the 91% figure, `ottawa`'s specificity
of 0.14 on a null review, the six reviews with no true negatives — everything
comes from those same 17 `metadat` datasets, so Arm A is **exploratory**. Arm B
was held out behind a frozen protocol (`corpus/PROTOCOL.md`) and tests the
three pooled-estimate detectors against recorded Cochrane conclusion changes.

**Two of the five are not the published procedure.** `sufficiency_changepoint()`
substitutes a calibrated statistic for one that could not distinguish change
from no change, and `simulation()` simulates effects rather than participants
because the package never sees participant-level data. Both are named and
measured; neither is a literal reproduction. See below.

What survives all of that is worth having, and it is what the package is for:
a reproducible platform for studying these signals, plus three findings about
them that hold up — two of the five are structurally unable to answer on
ordinary evidence, one is unstable by construction, and one rests on a
statistic with no valid null distribution.

## Installation

`staleness` is not yet on CRAN. Install the development version from
GitHub:

```r
# install.packages("remotes")
remotes::install_github("jnverbel/staleness")
```

`metafor` does all the model fitting and is installed alongside. Building the
vignettes additionally needs `knitr`, `rmarkdown` and `metadat`:

```r
remotes::install_github("jnverbel/staleness", build_vignettes = TRUE)
```

## Usage

The table route begins after evidence has been extracted and screened. It does
not search or screen studies, impute values, or correct dependence between
estimates; repeated study identifiers require an explicit choice.

```r
library(staleness)
library(metafor)

dat <- metadat::dat.bcg
es  <- escalc(measure = "RR", ai = tpos, bi = tneg, ci = cpos, di = cneg,
              data = dat)

# The canonical route starts with an already extracted and screened table.
# No rows are silently removed. `validate_stream_data()` previews any issues
# without fitting a model.
stream <- stream_from_data(
  es,
  yi = "yi",
  vi = "vi",
  date = "year",
  study_id = "trial",
  measure = "RR"
)

# Analysts who already have an rma.uni fit can still construct the same kind
# of stream manually with evidence_stream().
ma <- rma(yi, vi, data = es)
manual_stream <- evidence_stream(ma, date = es$year, study_id = es$trial)
prev   <- snapshot_at(stream, 1970)
new    <- window_between(stream, 1970, 1980)

check_currency(prev, new, methods = c("rcma", "ottawa", "sufficiency_changepoint"))
#> <staleness_check>
#>   studies: 7 prior + 6 new
#>   I2 (updated): 92.2 %
#>   note: heterogeneity above 75%; the pooled estimate is itself debatable
#>
#> rcma                    current
#>   signal: 1.21
#> ottawa                  current
#>   signal: 0.86
#> sufficiency_changepoint current
#>   signal: 4.24

bt <- backtest(stream, cuts = "yearly")
summary(bt)
plot(bt)

# What series those rates are rates over: how many estimates from how many
# studies, over what span, on what measure, under what model, and whether
# sample sizes are there for barrowman() to use.
eligibility(bt)
```

## The five detectors

| Detector | Idea | Known limitation |
|---|---|---|
| `rcma` | Signal when the pooled effect moves by 50% or more. | Undefined for difference measures with a prior effect near zero; returns `not_applicable` rather than a spurious number. |
| `ottawa` | Change in significance (p < 0.04) or effect size (≥ 50%). | Four qualitative signals in the original method are not automated; supplied by the analyst instead. |
| `barrowman` | Ratio of participants contributed by new studies to the number needed to reach significance. | Only applies when the prior meta-analysis was not significant. |
| `sufficiency_changepoint` | Rosenthal's fail-safe N and the stability of the cumulative effect. | Fail-safe N has been discredited since Becker (2005); implemented for fidelity to the published method, not as an endorsement. |
| `simulation` | Simulated power of the next batch of studies. | Flagged none of 80 reviews in the one published comparison of all five methods. |

The two signals above differ because they measure different things:
`rcma` compares the pooled effects, `ottawa` compares the relative risk
reductions. See `?ottawa`.

### Where the implementation departs from its source

The column above lists limitations of the *methods*. Two detectors also depart
from the *procedure* their sources describe, and the results of those two
should not be read as a literal reproduction:

- **`sufficiency_changepoint`** tests stability with a change-point statistic
  (`max_m |Z_m|`) under an order-permutation null, not with the ordinary least
  squares slope of the cumulative series the source specifies. That slope has
  no valid null distribution — the cumulative mean is autocorrelated by
  construction and convergent by the law of large numbers — and fired on 209
  of 300 samples containing no change at all. The published slope is still
  computed and reported in `detail$slope`; it decides nothing. The detector
  carries the substitution in its name for that reason: its sufficiency half
  is the published one, its stability half is not, and a function called
  `sufficiency()` would have implied otherwise.
- **`simulation`** departs in exactly one way, and it cannot be removed: the
  source simulates at the level of **participants** and computes an effect from
  them, while this package never sees participant-level data and simulates the
  effect directly from `yi` and `vi`. Its other three distinctive choices — a
  *t* distribution rather than a normal, one simulated study carrying the
  combined precision of the recent ones rather than one per study, and a strict
  threshold — are not departures at all: each is what Pattanittum et al. (2012),
  Appendix S1, specifies. See `?simulation`.

`vignette("methods")` measures each departure and says where it degrades.

`vignette("methods", package = "staleness")` covers each of these in full,
including the formula, the original source, and the critique in more
detail.

## Backtesting

In the one published comparison that ran all five side by side, on 80
Cochrane reviews, two of them flagged nothing at all: the sufficiency and
stability method
and the simulation method each identified zero out-of-date reviews. The three
that did discriminate — Ottawa (34 reviews), recursive CMA (7) and Barrowman
(7) — agreed at Kappa = 0.14, essentially chance (Pattanittum et al., 2012). `staleness`
exists to make that comparison repeatable, on any body of evidence, with a
design that avoids the trap of defining the evaluation target using the same rule a
detector is scored against: three operational targets are implemented and
described as what they are, contaminated detector-target pairs are marked in
the data itself, and `lead_time()` measures how far ahead of the evidence a detector
actually fires, not just whether it eventually fires at all.

What that repeatability buys is agreement with a stated criterion, measured
over evidence that really accumulated in the order it accumulated. It does not
buy a verdict on which method is correct, because no target here is an
outcome — see the scope section above.

See `vignette("backtesting", package = "staleness")` for the full argument
and a worked backtest.

## Contributing

Bug reports — including statistical behaviour where a detector fires or stays
silent unexpectedly — and pull requests are welcome at
<https://github.com/jnverbel/staleness/issues>. Please see `CONTRIBUTING.md`
for testing and documentation guidelines and `CODE_OF_CONDUCT.md` for community
standards.

## License

MIT. See `LICENSE`.

## Citing this work

The findings are described in a preprint, archived on Zenodo under CC BY 4.0:

> Núñez, J. (2026). *Five published signals for updating meta-analyses, applied
> and evaluated: an exploratory and confirmatory study of when they work and
> when they can be used at all.* Zenodo.
> <https://doi.org/10.5281/zenodo.22050351>

**It is a preprint: it has not been peer reviewed.** `10.5281/zenodo.22050351`
is the concept DOI, which always resolves to the newest version (`preprint-v1`
is `10.5281/zenodo.22050352`; `preprint-v2`, containing the confirmatory
evaluation, is `10.5281/zenodo.22057504`).

To cite the software as such — a specific version, or the implementation rather
than the findings:

```r
citation("staleness")
```
