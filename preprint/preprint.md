---
title: "Five published signals for updating meta-analyses, applied and evaluated: an exploratory and confirmatory study of when they work and when they can be used at all"
author:
  - "Javier Núñez — Independent researcher · ORCID: 0009-0003-9770-4986 · jnverbel@gmail.com"
date: "28 November 2026"
keywords: [systematic review updating, meta-analysis, evidence synthesis, living systematic reviews, surveillance signals, reproducibility]
---

**Running title:** Updating signals for meta-analyses evaluated

# Abstract

**Background.** Five statistical signals for detecting out-of-date systematic
reviews were published between 1999 and 2007 and compared side by side once, on
80 non-significant Cochrane reviews (Kappa = 0.14). No reusable implementation
existed to repeat or audit that comparison.

**Methods.** We implemented all five signals in the open-source R package
`staleness` and evaluated them in two arms. Arm A (exploratory) replays all five
across 185 yearly cuts of 17 longitudinal meta-analyses in `metadat`. Arm B
(confirmatory, under a frozen protocol) tests the three summary-estimate
detectors across 560 comparable consecutive Cochrane version pairs (from 6,686
Europe PMC updates) against recorded conclusion changes, followed by a six-arm
post-hoc audit (933 multi-outcome pairs; 230 with added trials).

**Results.** In Arm A, 91% of cuts had an already-significant prior
meta-analysis, leaving Barrowman's and Sutton's methods undefined in 13 and 12
of 17 reviews. Ottawa's quantitative ratio divides by prior relative risk
reduction, diverging near the null and firing on 64% of unchanging null
simulations (specificity 0.14 on a null review). Mullen's cumulative slope
lacks a valid null distribution, firing on 209 of 300 unchanging series. In
Arm B, `rcma`, `ottawa` and `barrowman` fired on 1.5%, 6.2% and 4.8% of answered
pairs; across pre-specified, prevalence-corrected, language-model-free
Cochrane-vocabulary (8.6% prevalence) and trial-growth analyses, sensitivity
never exceeded 0.21 against the 0.60 benchmark.

**Conclusions.** Standalone pooled-estimate triggers fail through domain
restriction, algebraic instability, invalid null behaviour and insensitivity to
qualitative or certainty-driven conclusion changes. Software, sweeps and corpus
are openly reproducible.

**Keywords:** systematic review updating; meta-analysis; living systematic
reviews; surveillance signals; evidence synthesis; reproducibility.

# Highlights

## What is already known

- Five statistical signals proposed between 1999 and 2007 aim to detect when a
  meta-analysis has gone out of date from summary or cumulative estimates, and
  were compared side by side once in 2012 on 80 non-significant Cochrane
  reviews (Kappa = 0.14).
- Agency surveillance programmes and consensus updating checklists treat
  quantitative shifts as one input alongside clinical judgement, emerging harms
  and certainty of evidence, yet no open software existed to audit how the
  standalone statistical triggers behave across real update histories.

## What is new

- We provide `staleness`, the first open-source R implementation and
  backtesting harness for all five published signals, built on `metafor` and
  separating domain inapplicability from negative verdicts and target
  circularity.
- Two signals (`barrowman` and `simulation`) are undefined on 91% of unselected
  historical cuts because the prior meta-analysis is already significant;
  Ottawa's risk-reduction ratio diverges near the null (64% false-alarm rate on
  unchanging null series); and Mullen's cumulative slope has no valid null
  distribution (69.7% false-alarm rate).
- In a pre-specified confirmatory evaluation of 560 Cochrane update pairs —
  reinforced by a six-arm post-hoc audit covering a language-model-free
  Cochrane-vocabulary outcome (8.6% prevalence), 933 multi-outcome pairs and
  230 updates with added trials — the three summary-level detectors fire on
  1.5%–6.2% of pairs and never exceed 0.21 sensitivity.

## Potential impact for Research Synthesis Methods readers

- Review groups and guideline developers should not rely on standalone
  pooled-estimate triggers to triage reviews for updating; quantitative
  surveillance must incorporate study and information growth alongside
  qualitative clinical and GRADE-certainty signals.
- Methodologists proposing new updating rules gain a reproducible R benchmark
  suite, longitudinal testbed and rebuildable Cochrane update corpus against which
  candidate signals can be calibrated without look-ahead bias or definitional
  circularity.

---

# 1. Introduction

A meta-analysis is a photograph, not a standing fact. Evidence accrues
gradually and selectively over time — through classical and inverse time-lag
bias, non-monotone temporal patterns, and localised anomalous windows
[@xing2026] — and about a quarter of systematic reviews are out of date within
two years of publication and half within five and a half [@shojania2007]. Deciding *when* a particular review
needs updating remains largely a matter of judgement: operational agency
surveillance combines abbreviated searches and clinical expert review with
quantitative triggers [@chung2012; @ahmadzai2013], the consensus updating
checklist [@garner2016] treats the pooled estimate as one input among several,
and living systematic reviews [@elliott2014; @elliott2017] pair continuous
surveillance with sequential error-control boundaries [@higgins2011;
@wetterslev2008; @simmonds2017].

Before those frameworks matured, five standalone statistical signals were
proposed to inform the quantitative part of that decision, published between
1999 and 2007: recursive cumulative
meta-analysis [@ioannidis1999; @ioannidis2001], the sufficiency-and-stability
indicators [@mullen2001], Barrowman's participant-ratio criterion
[@barrowman2003], the quantitative half of the Ottawa method [@shojania2007],
and prospective-power simulation [@sutton2007].

They have been run side by side exactly once. Pattanittum and colleagues
[@pattanittum2012] applied all five to 80 Cochrane reviews and reported that
two flagged nothing at all, while the three that did discriminate — Ottawa
flagging 34 reviews, recursive CMA 7, Barrowman 7 — agreed at Kappa = 0.14,
indistinguishable from chance. Only one review was flagged by all three.

That result has stood unexamined for over a decade, and the reason is
mundane. Each method was published as a description in a paper, and we could
not find a reusable software implementation of any of them. A search of the
metadata of all 24,734 CRAN packages on 2026-08-09 returns no implementation of
the Ottawa method, of Barrowman, or of recursive cumulative meta-analysis as an
updating diagnostic; every hit on those names is a false positive, and each is
adjudicated in the package's `inst/cran-search/`. The claim is *we did not find
one*, not *none exists*: the search reads package metadata rather than source
code, and `metafor` itself matches neither "cumulative meta-analysis" nor
"fail-safe" in its own metadata while exporting `cumul()` and `fsn()`.

The consequence is that a team wanting to know which updating signal to trust
must first reimplement five methods from prose, and each reimplementation is a
fresh opportunity to differ from every other.

This paper reports what happens when the five are implemented once, in the
open, and run against real history. The findings are mostly negative, and the
most useful of them is about **when the methods can be used at all** rather
than about whether they are right.

# 2. What this study can and cannot establish

We state the bounds before the results, because they qualify every number that
follows.

**The evaluation targets are not outcomes.** Arm A scores each detector against
three operational definitions of the pooled estimate having moved between a cut
point and a later target. None of the three observes what a review team did,
whether a recommendation changed, or whether anyone was harmed by acting on the
old estimate. A sensitivity of 0.32 therefore means "agreed with a stated
criterion about the estimate 32% of the time", not "was right 32% of the time".
Two of the three share an identical numerator and differ only in which standard
error divides it, so they are one distance on two scales rather than
independent checks; agreement between them is expected and disagreement is the
informative case.

**Arm A is 17 reviews and nothing is held out.** The 17 are what survives from
the 110 data frames in `metadat`, and 54 of the 93 exclusions are for a single
reason: the dataset records no per-study publication year. Sets that do record
one skew towards the well-curated classics, so the 17 are a convenience sample
whose selection may correlate with what is being measured, in a direction we do
not know. Every figure reported from Arm A is generated and stated on the same
17.

**Two of the five detectors are not literal reproductions.** The stability half
of the sufficiency method is replaced by a change-point statistic, for reasons
given in §5.3, and the substitution is carried in the function's name. The
simulation detector simulates study-level effects rather than individual
participants, following the conditional-power operationalisation in Appendix S1
of @pattanittum2012 rather than the full predictive variance of @sutton2007 and
@higgins2009 (under which epistemic variance around the prior estimate drives
power towards 1 for large future trials even at an exact null), and declines
two-study priors where a *t*-distribution with `k - 1` degrees of freedom is
Cauchy. Both departures are measured; neither is hidden.

**Arm B does not reach the per-study data.** Cochrane full text is behind a
paywall, and the analysis tables are absent from the openly available full text
in Europe PMC (checked on five reviews: no data tables in any). The finest
grain available at scale is therefore the pooled estimate, which supports
`rcma`, `ottawa` and `barrowman`, and not `sufficiency_changepoint` or
`simulation`. That is a property of data access, not of the design.

# 3. Methods

## 3.1 Implementation

All five detectors are implemented in `staleness`, an MIT-licensed R package
built entirely on `metafor` [@viechtbauer2010] for model fitting. Streams of
time-ordered evidence can be constructed either from a validated study table
(`validate_stream_data()` and `stream_from_data()`, enforcing explicit
provenance and dependence checks before fitting) or from an existing `rma.uni`
model (`evidence_stream()`). Each detector is a pure function with a common
signature and returns a verdict, a signal and a detail record. A detector that
cannot answer returns `not_applicable` rather than `current`, so declining to
answer is never scored as a correct call.

Backtesting refits the meta-analysis at every cut point from the studies
available at that date, so no detector sees evidence that did not yet exist.
Cuts too close to the end of the series to have an observable future are marked
censored and excluded from the metrics rather than scored against a target that
cannot be known.

Where a published procedure is ambiguous, the reading adopted is stated and
justified from worked examples in the applying literature rather than chosen
for convenience. §5.2 gives the case where this mattered most.

## 3.2 Arm A: historical sweep with per-study data

Every data frame in `metadat` was screened for a per-study publication year, a
two-group effect measure constructible with `escalc()`, at least eight studies,
one effect per study-year, and at least three uncensored cuts. Seventeen
survived. Each was backtested with one set of parameters (`horizon = 3`,
`window = 5`, `min_k = 3`) so the comparison is like for like, and all five
detectors were run at every yearly cut.

## 3.3 Arm B: version chains with an editorial outcome

Cochrane assigns each review a stable identifier and each version a suffix
within the DOI: `10.1002/14651858.CD005343.pub7` is review `CD005343`, version
7. Grouping by identifier and sorting by suffix therefore reconstructs a
review's full version history from metadata alone, with no additional lookup;
Crossref independently exposes `update-to` and `updated-by` relations with
dates.

We harvested 17,247 review versions from Europe PMC's open REST API, covering
9,862 distinct reviews. Of these, 4,132 have more than one version and so
contribute the 6,686 consecutive pairs that carry an update; the rest have a
single version and cannot. The authors'
conclusions section is present in the free abstract of each version, giving the
editorially recorded position at both ends of a pair.

Comparing pooled estimates across a pair requires that both quote the same
outcome. We require the same effect measure and a text-similarity of at least
0.80 between the words preceding each estimate; 746 pairs meet this, of which
560 also carry conclusions at both ends.

Nothing in Arm B touches cochranelibrary.com. Every input is served by Europe
PMC under its normal terms, so anyone can rebuild the corpus without a
subscription: `corpus/01-harvest.py` to `corpus/03-screen.py` regenerate it,
although counts drift as Cochrane publishes new versions, and `key.json` pins
the 120 coded pairs. The corpus outputs — the frozen confirmatory and post-hoc
results and the coding key — are in the repository. The harvested records and
the intermediate files built from them are not, because they carry Cochrane
text verbatim.

## 3.4 Arm B is held out for the detectors, and not for the screen

The version-controlled chronology supports this separation and makes the
relevant implementation history auditable. Detector behaviour was frozen at
commit `f59bb41` (2026-08-09 19:30 -0500); the Arm B corpus was first
introduced at commit `c7e9505` (2026-08-10 07:56 -0500). Since that second
commit, `git diff` reports **zero non-comment lines changed** in any detector
source file: the only edits are documentation.

That is what the repository demonstrates, and it is worth being exact about its
limits. Version control shows that no *versioned* detector behaviour changed
after the corpus existed; it cannot show that no unversioned file or external
exploration preceded the freeze. So the remaining part is a declaration by the
authors rather than a property of the history: **no parameter, threshold, or
interpretation of an ambiguous published criterion was chosen after inspecting
Arm B, and no detector has been run against it at all.** The second half of
that is itself checkable — nothing in `corpus/` calls a detector, and the
harvested records carry no verdict field — but the first half rests on our word,
and we prefer to say so than to let a commit graph appear to prove more than it
can.

Arm B is therefore a genuine held-out set **for the detectors**. It is not one
for the conclusion screen, which was developed and calibrated inside the corpus
and is validated only to the extent that its stratified sample has been coded.
The two are separate claims and we do not merge them:

| | status |
|---|---|
| Arm A | development and exploratory |
| Arm B, detector evaluation | held out |
| Arm B, conclusion screen | development, partially validated |

The consequence is that a confirmatory evaluation of the detectors does not
require assembling new evidence. It requires specifying the analysis before
running it, and that specification now exists: `corpus/PROTOCOL.md` fixes the
unit and estimand, which detectors are evaluable and why, the three-way
separation of eligible-and-answered from eligible-but-declined from
not-evaluable, the outcome and two pre-specified sensitivity analyses for its
partial validation, the exclusions, review-clustered uncertainty, and — before
anything is run — what would count as a positive, a negative and an
inconclusive result.

It was written so that the argument of this paper does not depend on which of
the three outcomes occurs, which is the condition under which held-out evidence
is worth spending. **It has now been executed once, on 2026-08-22, and §5.6
reports what came back** — together with a defect in its own outcome
definition, found afterwards and stated there rather than in a footnote.

# 4. Reproducibility

Three sweeps regenerate every quantitative claim below from public sources:
`inst/applicability/` produces Arm A, `inst/calibration/` regenerates each
calibration figure from its original seeds **and reconstructs the statistics
that were replaced**, so the before-and-after can be re-derived rather than
taken on trust, and `corpus/` rebuilds Arm B in about ten minutes.

The package carries 1,413 test expectations and the corpus 38 tests, with
mutation testing as the standard: for each guard, the code is changed and the
test is required to turn red. This is reported because it caught errors that
reading did not, including four in the corpus pipeline described in §5.5.

# 5. Results

## 5.1 Two of five detectors are structurally unable to answer

Across the 17 reviews of Arm A and their 185 yearly cuts, **168 cuts (91%) had
an already-significant prior meta-analysis**. In 11 of the 17 reviews, every
cut did.

`barrowman` and `simulation` both require a non-significant prior: the former
asks how many participants would be needed to reach significance, the latter
simulates the power of the next batch to achieve it. Neither question is
defined once the prior is already significant. They can therefore be asked in
only **4 and 5 of the 17 reviews** respectively.

| Detector | Published? | Can answer | Mean sensitivity | Reviews scoring zero |
|---|---|---|---|---|
| `ottawa` | as published | 17 of 17 | 0.320 | 8 |
| `rcma` | as published | 17 of 17 | 0.309 | 9 |
| `barrowman` | as published | **4 of 17** | 0.167 | 2 of 3 |
| `simulation` | effect-level | **5 of 17** | 0.167 | 2 of 3 |
| `sufficiency_changepoint` | **substitute** | 17 of 17 | 0.041 | 11 |

The second column is not decoration. `sufficiency_changepoint` runs a statistic
its source never described, so **0.041 is a property of our substitute and
carries no information about the published sufficiency method** — whose own
stability statistic is shown in §5.3 to have no valid null distribution and
therefore no meaningful sensitivity to report. `simulation` simulates effects
rather than participants. Neither row may be read as evidence about the
procedure its name refers to, and no conclusion below does so.

This is not a finding about those methods being wrong. It is a finding about
when they can be used, and it was **invisible to the published comparison
because its 80 reviews were selected for having a non-significant pooled
result** — the one cohort in which these two detectors can always be asked.

The figure does not depend on the backtest configuration: run at `horizon = 6`
the sweep returns the same 17 reviews, the same 168 of 185 cuts, and the same
coverage. That is expected rather than reassuring — whether a prior was already
significant is a fact about the evidence at a cut — but it means the finding is
a property of the reviews and not of this parameterisation.

## 5.2 The Ottawa effect criterion is unstable where the method is meant to be used

The Ottawa method states its quantitative signals as "changes in statistical
significance or relative changes in effect magnitude of at least 50%"
[@shojania2007]. The phrasing does not say *of what*, and the choice matters:
the two readings give materially different detectors.

Two independent applications resolve it the same way, on data that can be
checked. Pattanittum et al. [@pattanittum2012], Table 1, computes the change on
relative risk *reductions*, `(1 - RR_new) / (1 - RR_prev)`; of the ten reviews
with the largest Ottawa indicator in that study's appendix, all ten fire under
that reading and none fires under the ratio of the risk ratios. Mickenautsch
and Yengopal [@mickenautsch2013] work two further examples — RR 2.10 to 1.51
and RR 2.61 to 1.66 — describing both in their own words as "a change in
relative effect size of over 50%". Neither meets that on the ratio of the
effects (0.719, 0.636) nor as a percentage change in the estimate (28%, 36%);
a fourth candidate, the change expressed over the *new* estimate, gives 39% and
57% and so clears the bar on one example and not the other. Only the ratio of
risk reductions fits all four worked examples across the two papers.

The correction carries a finding. The denominator `1 - RR_prev` approaches zero
as the prior effect approaches no effect, so the criterion is unstable
precisely on the null meta-analyses the method targets (Figure 1). On simulated evidence
containing **no change at all**, the effect signal fires on **64% of samples
under a null effect** and on **0%** once the effect is real and precise.
Confirmed outside simulation on `metadat::dat.laopaiboon2015`, a null review
where this detector's specificity falls to **0.14** while the other four hold
at 1.00.

![**Figure 1.** The Ottawa effect criterion as written, `(1 - RR_new) / (1 - RR_prev)`, for an update that moves the pooled risk ratio towards benefit by a fixed small amount *d*. The ratio equals `1 + d / (1 - RR_prev)`, so it enters the firing region (shaded, at least 1.5) once the prior is within *2d* of no effect: the weaker the prior effect, the smaller the change that triggers it. An equal move away from benefit gives `1 - d / (1 - RR_prev)` and crosses the lower bound of 0.5 at the same point. Generated by `preprint/figures/figures.R`.](figures/fig1-ottawa-ratio.png){alt="Line chart of the Ottawa ratio against the prior pooled risk ratio from 0.4 to 1. Three curves, for updates that move the risk ratio by 0.02, 0.05 and 0.10, rise slowly from just above 1 at a prior risk ratio of 0.4 and then steeply as the prior approaches 1, entering the shaded firing region above 1.5 at prior risk ratios of 0.96, 0.90 and 0.80 respectively." width="100%"}

This is not an implementation artefact; it follows from the criterion as
written. It also accounts for the published comparison: Ottawa flagged 34 of 80
reviews where recursive CMA and Barrowman each flagged 7, on a cohort of null
meta-analyses by inclusion criterion.

We did not correct it. Correcting it would mean implementing a different
method, and the point of the exercise is to find out how the published ones
behave. What we corrected is the silence: the verdict now reports the
denominator it divided by, and flags when that denominator is near zero.

## 5.3 The sufficiency stability statistic has no valid null distribution

The stability half of the sufficiency method is described as the "absolute
slope of the linear regression fitted across the cumulative treatment effects
versus information increment" [@pattanittum2012]. Taken literally the rule is
degenerate — on continuous data that slope is never exactly zero — so a
significance rule has to stand in for it.

Three implementations were tried and measured:

1. **The ordinary least-squares t-test.** A cumulative mean is
   near-perfectly autocorrelated by construction and converges on the pooled
   effect by the law of large numbers, so the test detects *convergence* and
   reports *instability*. Over 300 samples of genuinely unchanging evidence it
   returned `out_of_date` **209 times**, where `rcma` and `ottawa` returned it
   none.

2. **Permuting study order, keeping the slope.** This brings the false-alarm
   rate to 16 of 300, nominal on average, but the slope of a cumulative series
   is dominated by its first few points, so a *late* change cannot clear the
   permutation null: power against ten new studies at RR 0.30 was **1 in 200**,
   falling to zero as the shift grew larger. Worse, the permutation null is
   itself invalid when study variances change over calendar time: with early
   small trials, later large ones and no drift at all, it fired on **28%** of
   samples, and on a schedule of 20 small then 10 large trials, on **42%**.

3. **A change-point statistic** — the largest standardised difference between
   the studies before and after any split — assessed against the same
   order-permutation null. False alarms 15 of 300 (5.0%); power 200 of 200
   against ten new studies at each of four effect sizes; and the
   heteroscedastic no-drift false-alarm rate falls to 5.3%, 6.7% and 6.7% on
   the schedules that produced 28% and 42% above.

The third is what the package runs, and the detector is named
`sufficiency_changepoint()` rather than `sufficiency()` so the substitution is
visible at the call site and in every results table. The published slope is
still computed and returned as a diagnostic; it decides nothing.

The substitute is not uniformly calibrated either, and we report where it
fails as carefully as where the original does. Across eleven variance regimes
the false-alarm rate runs from 2.4% (conservative) to 11.1%, roughly twice
nominal, with the worst case a smooth 650:1 monotone precision ramp. The
pattern is not the direction of the trend — growth and decay are equally bad —
but its smoothness, monotonicity and range: the same `dat.bcg` variances
rearranged into sorted order move the rate from 5.0% to 9.4%, which is the
cleanest demonstration that it is the arrangement and not the numbers.

A second limit matters more for interpretation, and it is the one place where
this paper corrects a figure the package itself had published. The statistic is
a maximum over split points, and the split isolating a single study is among
them, so a lone discordant study arriving last can carry it. Measured by
`inst/persistence/persistence.R` over 400 replicates per cell, against a
baseline with no outlier at all:

| k | no outlier | one 5-SE study, last | one 5-SE study, mid-series |
|---|---|---|---|
| 20 | 0.050 | 0.035 | 0.005 |
| 30 | 0.052 | 0.207 | 0.003 |
| 40 | 0.043 | 0.395 | 0.000 |

So the effect is real and grows with `k` — at 40 studies a single discordant
final study forces `unstable` about eight times more often than chance — but it
is confined to studies arriving **last**. One in mid-series does essentially
nothing, because the split isolating it leaves large blocks on both sides.

An earlier version of this claim, in the package documentation, reported far
higher rates (0.995 at `k` = 40) and stated that such a study forces `unstable`
"almost always from about `k` = 25". We could not reproduce those figures. An
independent reimplementation that agrees with the shipped statistic exactly on
200 random inputs, and that reproduces the no-outlier control row, returns
0.44–0.48 at `k` = 40 when the last study is fixed at five standard errors from
the exact mean (against 0.395 in `persistence.R`, which adds a five-SE shift on
top of that study's own normal draw), and saturates near 0.55 even at twenty.
The documented table had no generating script in the repository, which is why
it survived; the figures above do, and the qualitative claim — that this is
substantially a single-outlier detector at the tail — survives with it while
the magnitude does not.

### A persistence requirement fixes most of it

If a shift has to persist to count, the split isolating one study stops being
available. Requiring both sides of a split to hold at least `r` studies gives,
averaged over `k` = 20, 30 and 40:

| r | drift detected | one outlier, last | one outlier, mid | no change |
|---|---|---|---|---|
| 1 (shipped) | 0.802 | 0.212 | 0.003 | 0.048 |
| 2 | 0.815 | 0.226 | 0.003 | 0.051 |
| 3 | 0.825 | 0.147 | 0.006 | 0.054 |
| 5 | 0.845 | **0.083** | 0.013 | 0.052 |

Requiring five is strictly better on this evidence: power against a real late
shift rises slightly (0.802 to 0.845), the single-outlier false positive falls
by more than half (0.212 to 0.083), and calibration under no change is
untouched (0.048 to 0.052). At `k` = 40 the outlier rate falls from 0.395 to
0.090.

We have not adopted it. The measurement is four regimes on simulated evidence
with one variance schedule, and the package ships the statistic these results
question rather than the one they favour, because changing it on the strength
of a single experiment would repeat the error this section documents. It is
stated as the next test to run, with the script that runs it.

## 5.4 An editorial outcome is reachable, for three of the five detectors

Arm B attaches to each version pair the authors' conclusions as recorded at
both ends. Of 6,686 consecutive pairs, 4,530 carry conclusions at both ends once
duplicated records are removed, and 560 additionally carry pooled estimates
that can be compared.

A screen combining text similarity with Cochrane's own controlled vocabulary —
GRADE certainty tiers, the standardised hedging statements, and the appearance
or disappearance of "insufficient evidence" — was applied to all pairs, and a
sample of 120 was drawn stratified across the score range and coded in a single
blind pass (`corpus/data/coding/blind.txt`, with no score, flags or stratum
visible) by a Large Language Model (Anthropic Claude; output archived in
`corpus/data/coding/codes-claude.json`) against the three-category definition
of French et al. [@french2005], for whom a changed conclusion is one that
"alter[s] the substance or meaning of a section or alter[s] the
interpretation", with style rewrites explicitly excluded.

| Stratum | n | Major | Minor | None | % major (95% CI) |
|---|---|---|---|---|---|
| High | 40 | 34 | 6 | 0 | 85% (71–93) |
| Medium | 40 | 26 | 14 | 0 | 65% (50–78) |
| Low | 40 | 3 | 20 | 17 | 8% (3–20) |

The screen separates 11.3-fold, which is what makes it usable to order the
remaining pairs. The sample was stratified rather than taken from the top of
the ranking precisely so that this could be measured: a top-N sample would have
shown a high rate and said nothing about what the screen misses.

**The resulting rate of 52% (on the 1,825-pair sampled pool; 23% when
reweighted to the 560 comparable pairs) exceeds the 9% French et al. measured
over 254 updated reviews, and we report it as a working figure rather than a
finding.** Four explanations are available, and an objective audit in
`corpus/07-posthoc-sensitivity.R` bounds the largest two. Selection matters
first: French's denominator is all updated reviews, whereas the sampled pool
requires a parseable effect at both ends. Second, Cochrane restructured
conclusions around GRADE certainty statements from ~2011, and a single LLM
coder without human double-coding tends to classify broad template rewrites as
substantive: of the 63 pairs coded `major`, 41 carry an explicit GRADE-tier,
insufficient-evidence, direction or significance flip, while 20 are broad
rewrites with text similarity below 0.50. When the LLM coder and threshold are
dropped altogether in favour of an objective rule requiring an explicit flip in
Cochrane's controlled vocabulary (`certainty_moved`, `no_evidence_flipped` or
`no_difference_flipped`), the event rate on the 560 comparable pairs is **8.6%
(48/560)** — virtually identical to French's 9%. We therefore evaluate the
detectors below under both ends of that spectrum rather than trusting one
unvalidated automated coder.

## 5.5 What the tests caught that reading did not

Four defects in the corpus pipeline were silent, and three of them produced
well-formed output that would have entered the analysis unnoticed.

An unsuffixed DOI was read as version 1; because Europe PMC carries several
index records under the same bare DOI, 551 reviews had multiple "version 1"
records and 681 pairs (9%) had the same version at both ends. What surfaced it
was a **range check**: the gap between versions came back as -13 years, and a
negative gap cannot exist.

142 pairs had a byte-identical abstract at both ends. This is not the same as
an update whose conclusions stood — that case is real and common, 662 pairs
have identical conclusions with the Main results section visibly rewritten —
but the same record reaching the index twice.

The count of pairs usable for the detector analysis was initially reported as
1,907 and is 746, because nothing checked that two versions quoted the same
outcome; 42% name clearly different ones and 12% do not share an effect
measure. It surfaced from one case read by eye.

And 14 pairs carried an interval that does not contain its own point estimate.
Here the parser was correct and **the published abstracts are wrong**:
`MD -2.76, 95% CI 3.57 to 1.96` with the minus signs dropped, `RD 0.03, 95% CI
-0.01 to -0.07` running backwards. These are refused rather than repaired,
since guessing which digit is wrong invents data, and not reordered either,
since a sign lost on both bounds is not fixed by swapping them.

We report these because a corpus assembled from bibliographic metadata invites
exactly this class of error, and because the checks that caught them were
mostly range checks rather than sophisticated tests.

## 5.6 The confirmatory evaluation: all three fail, and the ceiling is lower than the bar

`corpus/PROTOCOL.md` was frozen on 2026-08-10, its SHA-256 recorded, and
executed once on 2026-08-22. Two decisions it had left open were settled in a
dated amendment beforehand, because neither could be settled after: the outcome
had no per-pair definition, and `barrowman`'s participant counts had never been
parsed out of the abstracts.

On 560 pairs in 483 reviews:

| detector | eligibility | sensitivity | specificity | fires on |
|---|---|---|---|---|
| `rcma` | 1.00 | 0.03 [0.01–0.05] | 1.00 | 1.5% of 541 |
| `ottawa` † | 0.89 | 0.11 [0.07–0.15] | 0.98 | 6.2% of 499 |
| `barrowman` | 0.33 | 0.04 [0.00–0.11] | 0.94 | 4.8% of 62 |

† `ottawa` shares logic with a conclusion-change outcome and is flagged
contaminated throughout, as it is elsewhere in the package. Its is the most
favourable row and the least informative one.

§7 of the protocol required a sensitivity and specificity of 0.60 with both
lower bounds above 0.50, on eligibility of 0.50, and fixed in advance that a
negative result was publishable. The result is negative for all three.

**The outcome definition is defective, and the defect is ours.** The threshold
was set at the score reproducing a reweighted event prevalence of 52%. That
figure estimates the prevalence of the population the coded sample was drawn
from — 1,825 pairs parsing an effect at both ends — and the detectors run on a
different set: the 560 whose two effects are *comparable*. Comparability
selects pairs whose abstracts repeat the same outcome, and those score low: 74%
of the 560 fall in the bottom stratum against 33% of the sampled population.
Rebuilt from its own composition, the analysed set's prevalence is 23%. About
291 pairs were labelled events where roughly 131 are expected, and half of the
surplus sat where 8% of pairs are real events. Every sensitivity above is
therefore computed against a labelling with a large one-directional
false-positive load, and none should be quoted as a measurement.

A post-hoc re-analysis at the corrected 23%, labelled post hoc because it was
written after these results were seen, moves nothing that matters: sensitivities
of 0.03, 0.16 and 0.07 against a bar of 0.60. The firing rates are identical to
three significant figures, because they never depended on the labelling at all.

**A six-arm post-hoc audit tests whether design artefacts explain the
failure.** Regenerated by `corpus/07-posthoc-sensitivity.R` (archived in
`corpus/data/posthoc-sensitivity.json`), four distinct objections bite on the
560-pair run, and none rescues any detector:

1. *Filter selection bias.* Because 78.2% of abstracts with effects at both
   ends report two or more pooled estimates (median 3, mean 4.38), matching
   only the *first* estimate at ≥ 0.80 context similarity selects unrewritten
   abstracts: **75.2% (421/560)** of retained pairs carry an identical point
   estimate and interval, against **11.1% (140/1,265)** of excluded pairs (and
   only 1.4% vs 29.8% move by ≥ 50% on ratio measures). Matching instead across
   *all* parsed effects in both abstracts after stripping trial and participant
   counts from each effect's local context (**P5**) expands the sample by 67%
   to **933 pairs in 735 reviews**: firing rates rise modestly to 3.0%, 10.7%
   and 4.4%, and sensitivities stay at **0.050 [0.029–0.074], 0.172
   [0.130–0.217] and 0.038 [0.000–0.087]**.
2. *Strict Ottawa domain and removal of numerical circularity.* `05-confirmatory.R`
   passed 32 `HR` pairs to `ottawa()` where only its significance signal can
   speak, and `03-screen.py` included `significance_flipped` and
   `direction_flipped` inside `screen.score`. Restricting `ottawa` to `RR` and
   `OR` (`n = 467`, **P1**) and stripping both numerical flags for a pure-text
   outcome score (**P2**) yields sensitivities of **0.032, 0.168 and 0.071** (P1)
   and **0.031, 0.159 and 0.037** (P2).
3. *Eliminating the LLM coder and threshold altogether.* Scoring against an
   explicit flip in Cochrane's controlled vocabulary alone (`certainty_moved`,
   `no_evidence_flipped`, or `no_difference_flipped`, **P3**, 8.6% prevalence)
   yields sensitivities of **0.021 [0.000–0.070], 0.095 [0.021–0.191] and 0.000
   [0.000–0.000]**.
4. *Separating the no-movement ceiling from detector insensitivity.* Within the
   560 pre-specified pairs, 45.3% of events at the 23% prevalence threshold
   (60.5% at 52%; 49.0% across the 933 multi-outcome pairs) carry an identical
   matched estimate, capping any detector that reads that single estimate at a
   sensitivity of 0.40 to 0.55 on those sets. Part of that ceiling reflects
   updates where no new trials entered the matched analysis, or where only the
   qualitative signals of the full Ottawa method (new harms, opposing context
   [@shojania2007; @ahmadzai2013]) moved the conclusion. Restricting to updates
   where the parsed study count demonstrably grew (`k_to > k_from`: `n = 99` in
   **P4**, `n = 230` in **P5b**) lifts the ceiling above the protocol's bar to
   **0.731** and **0.624** — yet sensitivities in **P5b** remain **0.030
   [0.007–0.061] for `rcma`, 0.209 [0.137–0.289] for `ottawa` (specificity
   0.836), and 0.022 [0.000–0.068] for `barrowman`**. Where the estimate stands
   still, no estimate-only trigger can fire; where new trials enter and the
   estimate *does* move, these three published rules still miss nearly four
   in five editorial updates (Figure 2).

![**Figure 2.** Arm B: sensitivity of the three summary-estimate detectors, with the 95% confidence intervals stored in the frozen outputs, in the pre-specified primary analysis (above the dotted line) and in each post-hoc analysis, against the pre-specified bar of 0.60. No estimate and no upper bound reaches it; the highest estimate is `ottawa` in P4, 0.21 [0.09–0.35]. Data: `corpus/data/confirmatory.json`, `posthoc-prevalence.json` and `posthoc-sensitivity.json`; generated by `preprint/figures/figures.R`.](figures/fig2-arm-b-sensitivity.png){alt="Dot-and-interval chart. Rows are eight analyses: the pre-specified one and seven post-hoc ones. In every row the three detectors, rcma, ottawa and barrowman, have sensitivities between 0 and 0.21, and every confidence interval ends below 0.36, far left of a dashed vertical line at the pre-specified bar of 0.60." width="100%"}

# 6. Discussion

The results are of two kinds and should not be read as one. `barrowman` and
`simulation` are **not defined** once the prior meta-analysis is significant,
which is the case at 91% of cuts in this sample. That is a property of the
questions they ask — how many participants would be needed to reach
significance, and what power the next batch has to achieve it — and neither is
a defect. It does mean that on evidence taken as it comes, they usually cannot
be asked.

The Ottawa effect criterion and the sufficiency stability slope are a different
matter, because both fail where they do apply: the first has a denominator that
approaches zero precisely on the null meta-analyses its method targets, and the
second has no valid null distribution at all. `rcma` is implementable as
described and behaves unremarkably.

These are not new methods and this is not a proposal to replace them. The
contribution is that the question can now be asked at all, repeatedly, by
anyone, on any body of evidence — and that when it is asked, the answers are
mostly unflattering.

**Coverage belongs beside sensitivity and specificity, not inside a
footnote.** The conventional way to compare detectors is a contingency table,
and a contingency table has no cell for "this method had no right to answer".
Our results suggest the first question is not which detector is most accurate
but *in what fraction of situations a detector is defined at all* — and that
those two questions can have opposite answers, since a method that answers
rarely can look excellent on the few occasions it does. The package therefore
returns a row with `n = 0` and `NA` metrics for a detector that never applied,
rather than omitting it, so that an absence is a value in the table instead of
something a reader has to notice.

The applicability result deserves emphasis because it changes how the one
existing comparison should be read — and connects directly to how evidence
accumulates over time [@xing2026]. Under classical time-lag bias, statistically
significant or larger effects tend to appear earlier while null or attenuating
studies arrive later, so early meta-analyses are disproportionately significant
already; non-monotone temporal patterns and localised anomalous windows
similarly violate the directional assumptions of simple cumulative slopes or
single-split statistics. Pattanittum et al. did not find that `barrowman` and
`simulation` flag nothing because those methods are insensitive; they found it
on a cohort selected for the one condition under which those methods are
defined. On evidence taken as it comes, the problem is more basic: they usually
cannot be asked.

The route to a stronger claim is visible and partly built. Agency surveillance
systems [@chung2012; @ahmadzai2013] and the full Ottawa method rely heavily on
qualitative triggers — newly identified harms, opposing pivotal trials, or
obsolete comparators — that cannot be read from `yi` and `vi`, while living
systematic reviews address repeated testing directly through sequential
boundaries [@higgins2011; @wetterslev2008; @simmonds2017]. Arm B shows why
both shifts away from standalone summary-ratio triggers were warranted: even
across 933 outcome-matched Cochrane updates and 230 updates with newly added
trials, the three summary-level triggers miss roughly 80% to 97% of conclusion
changes. What Arm B still cannot reach, because Cochrane's analysis tables are
paywalled, is the per-study series that `sufficiency_changepoint` and
`simulation` require.

# 7. Limitations

Restated compactly, because each has already qualified a result above.

Arm A is 17 reviews, selected by data availability rather than sampled, with
nothing held out; its figures are exploratory. Its evaluation targets observe
the pooled estimate moving and not any decision, so its rates measure agreement
with a stated criterion. Two of the five detectors depart from their published
procedure, and both are named or documented for it. Arm B reaches only
abstract-level pooled estimates, supporting three detectors and not five, and
evaluates only the quantitative half of `ottawa` because qualitative signals
are unavailable in metadata. Its 120-pair calibration sample was coded in a
single blind pass by an LLM (Anthropic Claude) without independent human
double-coding; while an LLM-free sensitivity check using Cochrane's controlled
vocabulary reproduces both French et al.'s ~9% base rate and the negative
verdict for all three detectors, human adjudication of the stratified sample
remains desirable before treating stratum-reweighted prevalences as standalone
estimates. Likewise, the pre-specified single-effect comparability filter
strongly selects minimally edited abstracts (75.2% identical estimates); the
933-pair multi-outcome expansion and study-growth subset (`k_to > k_from`)
mitigate that selection bias post hoc rather than prospectively.

The confirmatory run adds three protocol-level caveats of its own. Its outcome
threshold was fixed on a prevalence belonging to the 1,825-pair sampled
population rather than to the 560-pair analysed subset, so its primary
per-detector sensitivities carry one-directional false-positive label noise;
the label-independent firing rates and the six-arm post-hoc sensitivity suite
are what the substantive conclusion rests on. The pre-specified S1 collapsed
from 120 pairs to 42 after comparability filtering, too few to stand alone. And
the 0.40 interval width separating an inconclusive result from a negative one
in `classify()` was written in the analysis script before execution rather than
in `PROTOCOL.md`, while 32 `HR` pairs entered `ottawa` in the primary script
before being separated in **P1**.

# 8. Data and Software Availability

The package is public and MIT-licensed at
<https://github.com/jnverbel/staleness>, archived on Zenodo under concept DOI
`10.5281/zenodo.22050351` (`preprint-v1`: `10.5281/zenodo.22050352`;
`preprint-v2`: `10.5281/zenodo.22057504`). The pre-specified protocol
(`corpus/PROTOCOL.md`, SHA-256 `c55593ec5ca8eb27…`), dated amendment
(`corpus/AMENDMENT-01.md`), frozen confirmatory output
(`corpus/data/confirmatory.json`), prevalence re-analysis
(`corpus/06-posthoc-prevalence.R`) and six-arm methodological audit
(`corpus/07-posthoc-sensitivity.R`, `corpus/data/posthoc-sensitivity.json`) are
all kept separate and reproducible from the repository. The blind codes for the
120-pair calibration subsample (`corpus/data/coding/codes-claude.json`) and their
key — review, version pair, stratum and screen score for each coded pair
(`corpus/data/coding/key.json`) — are published, because a single
language-model pass cannot be regenerated. The coding sheet itself
(`blind.txt`) is not redistributed, since it reproduces Cochrane conclusions
verbatim; it can be rebuilt by hand from the key and the Europe PMC records
harvested by `corpus/01-harvest.py`. Continuous integration runs the 1,413
package expectations across eight platforms from R 4.2.3 to R-devel; the 38
corpus tests (`corpus/test_corpus.py`) are run locally, 25 of them, with two
skipped, without the harvested data. Arm A is regenerated by
`inst/applicability/applicability.R`, the calibration figures by
`inst/calibration/calibration.R`, and Arm B by the scripts in `corpus/`. The
dated CRAN search behind §1 is in `inst/cran-search/`.

# Impact Statement

Systematic reviews underpin clinical guidelines and public policy, yet deciding
when new trials have made a review out of date still lacks validated
quantitative triggers. This study provides the first open-source implementation
of all five published statistical updating signals (1999–2007) and evaluates
them across unselected historical meta-analyses and 6,686 Cochrane version
updates. We show that two methods cannot be applied in 91% of historical cuts,
two rest on algebraically unstable or statistically invalid quantities, and the
summary-level triggers miss more than three-quarters of recorded conclusion
changes in every analysis.
These findings prevent false reassurance from legacy triggers and establish an
open benchmark for next-generation surveillance methods.

# Declarations

**Author contributions.** Javier Núñez: Conceptualisation, Methodology,
Software, Validation, Formal analysis, Investigation, Data curation, Writing –
original draft, Writing – review & editing.

**Acknowledgements.** `staleness` relies on `metafor` [@viechtbauer2010] for
meta-analytic estimation and `metadat` for curated historical datasets, and Arm
B draws open bibliometric records from Europe PMC.

**Funding statement.** This research received no specific grant from any
funding agency in the public, commercial, or not-for-profit sectors.

**Competing interests.** The author declares none.

**Ethical standards.** This study analyses publicly available aggregate data
from published systematic reviews and clinical trials; no human participants or
animal subjects were involved and ethics committee approval was not required.

**Declaration of generative AI and AI-assisted technologies.** As documented in
§5.4 and §7, the 120-pair calibration subsample in Arm B
(`corpus/data/coding/codes-claude.json`) was coded in a single blind pass over
`corpus/data/coding/blind.txt` using Anthropic Claude, accessed through Claude
Code on 10 August 2026, against the three categories of @french2005; the exact
model version and the prompt text were not recorded at the time. The codes are
published unchanged. The coding was compared with an LLM-free
controlled-vocabulary outcome in `corpus/07-posthoc-sensitivity.R`. Generative AI tools (Anthropic
Claude and Google Gemini) were also used during software engineering to assist
with adversarial edge-case auditing, test authoring, and prose editing. The
author verified every calculation, script, test, citation, and claim, and takes
sole responsibility for the integrity of the work.

# References
