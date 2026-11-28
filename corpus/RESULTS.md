# Confirmatory evaluation on Arm B — result, and what is wrong with it

Executed **2026-08-22 07:09 −0500**, commit `347a281`, against
[`PROTOCOL.md`](PROTOCOL.md) (SHA-256 `c55593ec5ca8eb27…`, frozen 2026-08-10 and
quoted in the preprint) and [`AMENDMENT-01.md`](AMENDMENT-01.md) (2026-08-21).
Output: `data/confirmatory.json`. One run, per §8, and the script refuses to
overwrite it.

## The result

**Negative for all three detectors**, which §7 fixed in advance as a publishable
outcome: after two decades, no published updating signal shows confirmatory
utility against a recorded editorial outcome on held-out evidence.

560 pairs in 483 reviews. Threshold 0.104, 291 events (52.0%).

| detector | eligibility | sensitivity | specificity | n answered |
|---|---|---|---|---|
| `rcma` | 1.00 [1.00–1.00] | 0.03 [0.01–0.05] | 1.00 [0.99–1.00] | 541 |
| `ottawa` | 0.89 [0.86–0.92] | 0.11 [0.07–0.15] | 0.98 [0.97–1.00] | 499 |
| `barrowman` | 0.33 [0.29–0.37] | 0.04 [0.00–0.11] | 0.94 [0.80–1.00] | 62 |

No detector raised an error on any pair, so the 2% rule in §3 never bit.

`ottawa` is flagged **contaminated** throughout, as `CONTAMINATED_PAIRS` in the
package requires: it shares logic with the conclusion-change outcome, and that
is the outcome here. Its 0.11 is the most favourable number in the table and
the least trustworthy.

## What is wrong with it

**The outcome threshold was fixed on a prevalence belonging to a different
population.** `AMENDMENT-01 §A` set the threshold at the score reproducing a
reweighted prevalence of 52%, taken from `04-analyse-coding.py`, which reported
that figure as the prevalence of "pairs with comparable effects", i.e. the 560
the detectors run on.

That was wrong, and the error was in `04-analyse-coding.py`, not in the coding
or the sample. The stratified sample of 120 was drawn in `03-screen.py` from
pairs parsing an effect **at both ends** — 1,825 of them — and `04` reweighted
the strata by the size of a different and much smaller set. The 52% estimates
the prevalence of the 1,825.

The two sets are not interchangeable, because requiring the two effects to be
*comparable* selects pairs whose abstracts repeat the same outcome, and those
score low:

| stratum | share of the 1,825 sampled | share of the 560 analysed | measured event rate |
|---|---|---|---|
| alto | 33% | 6% | 85% [71–93] |
| medio | 33% | 19% | 65% [50–78] |
| bajo | 33% | 74% | 8% [3–20] |

Rebuilt from its own composition, the prevalence of the analysed set is **23%**,
about 131 events, not 52% and 291. The confirmatory run therefore labelled
roughly 291 pairs as events, and **147 of those sat in the bottom stratum**,
where 8% of pairs are real events. The primary outcome carries a large and
one-directional false-positive load, which depresses every sensitivity in the
table above.

Two smaller defects, both stated rather than discovered later:

- **S1 collapsed to 42 pairs of the 120**, for the same reason: only 42 of the
  coded pairs survive the comparability requirement. §4 expected S1 to carry
  the comparison against a code not produced by a threshold, and 42 pairs with
  8 events cannot carry it.
- **`classify()` treats an interval wider than 0.40 as inconclusive.** That
  0.40 appears in neither the protocol nor the amendment. It was written before
  any result was seen, but it was not pre-specified, and it decides the label
  printed next to each detector.

`04-analyse-coding.py` is fixed as of this commit: it now takes its population
from the same definition `03-screen.py` uses, and reports the analysed subset's
prevalence separately instead of conflating the two.

## What survives, and what does not

**Does not survive:** the individual sensitivities as point estimates. They are
computed against a labelling that is wrong often enough to matter, and they
should not be quoted as the measured sensitivity of these detectors.

**Survives:** the firing rate, which does not depend on the labelling at all.

| detector | fires on | of pairs answered | rate |
|---|---|---|---|
| `rcma` | 8 | 541 | **1.5%** |
| `ottawa` | 31 | 499 | **6.2%** |
| `barrowman` | 3 | 62 | **4.8%** |

A detector that says `out_of_date` on 1.5% of the pairs it answers cannot
detect a quarter of them, nor a half, whatever the labelling. That is the
finding, and it is arithmetic rather than inference.

The pre-specified **S2** already bounded this across the extremes the stratum
intervals allow — prevalence 0.41 and 0.63 — and the sensitivities moved from
0.02 to 0.12 across that whole range. The corrected 23% falls outside it, which
is why the post-hoc re-analysis below was run rather than argued.

## Post-hoc re-analysis at the corrected prevalence

`06-posthoc-prevalence.R`, run after the results were seen and **labelled post
hoc**, per the protocol's own instruction. It does not replace
`data/confirmatory.json`. Threshold 1.346, 128 events (22.9%):

| detector | sensitivity | specificity | firing rate |
|---|---|---|---|
| `rcma` | 0.032 [0.007–0.067] | 0.990 | 1.5% |
| `ottawa` | 0.158 [0.095–0.227] | 0.966 | 6.2% |
| `barrowman` | 0.071 [0.000–0.179] | 0.971 | 4.8% |

**Negative for all three, again.** Correcting the prevalence roughly halves the
event count and moves `ottawa` from 0.11 to 0.16; §7 asked for 0.60 with a
lower bound above 0.50. Nothing here comes near it, and the firing rates are
identical to three significant figures, because they never depended on the
labelling.

## Post-hoc methodological audit and sensitivity suite (`07-posthoc-sensitivity.R`)

Four further objections apply to the design of the 560-pair run above, and each
is measured directly in `07-posthoc-sensitivity.R` (output:
`data/posthoc-sensitivity.json`) rather than argued away:

1. **Selection bias of the first-effect filter, and audit of the 45% ceiling.**
   78.2% of abstracts carrying pooled estimates at both ends report two or more
   effects (median 3, mean 4.38). Taking only the *first* regex match and
   requiring ≥ 0.80 context similarity retains 560 pairs and excludes 1,265.
   Because any rewrite that reorders outcomes or updates trial counts ahead of
   the first number lowers text similarity, **75.2% (421/560) of the retained
   pairs carry a byte-identical estimate and interval**, against **11.1%
   (140/1,265)** of the excluded pairs (and only 1.4% vs 29.8% move by ≥ 50% on
   ratio measures). Within the 560 pairs, 45.3% of events at the 23% prevalence
   threshold (and 60.5% at the 52% threshold) have an identical estimate,
   capping sensitivity on *that* subset at 0.547 (and 0.395).
2. **Numerical circularity in `screen.score` and 32 `HR` pairs in `ottawa`.**
   `03-screen.py` added `significance_flipped` and `direction_flipped` from the
   parsed effect into `screen.score`, and `05-confirmatory.R` passed 32 `HR`
   pairs to `ottawa()` where only its significance half can speak (contrary to
   `PROTOCOL.md` §2). Restricting `ottawa` to `RR` and `OR` (`n = 467`, **P1**)
   and stripping both numerical flags from `screen.score` (**P2**) leaves every
   verdict unchanged: sensitivities 0.031, 0.159 and 0.037, all negative.
3. **Eliminating the LLM coder and the threshold altogether (**P3**).** The 120
   calibration pairs in `data/coding/codes-claude.json` were coded in a single
   blind pass by an LLM (Anthropic Claude) without human double-coding. Defining
   events instead directly from Cochrane's controlled vocabulary in the
   conclusions text (`certainty_moved | no_evidence_flipped |
   no_difference_flipped`) requires neither an LLM nor a prevalence cutoff: the
   event prevalence drops to **8.6% (48/560)** — matching French et al.'s
   published 9% — and sensitivities are **0.021 (`rcma`), 0.095 (`ottawa`) and
   0.000 (`barrowman`)**.
4. **Recovering multi-outcome matches and requiring study-count growth (**P4,
   P5, P5b**).** Matching across *all* parsed effects in both abstracts from
   `versions.jsonl` after stripping trial and participant counts from each
   effect's local context recovers **933 pairs in 735 reviews** (+67%, **P5**):
   firing rates move only to 3.0%, 10.7% and 4.4%, with sensitivities 0.050,
   0.172 and 0.038. Restricting further to updates where the parsed study count
   explicitly grew (`k_to > k_from`: `n = 99` in **P4**, `n = 230` in **P5b**)
   raises the theoretical ceiling above the 0.60 bar (**0.731** and **0.624**,
   showing that estimates do move when new trials enter), yet the three
   detectors still score **0.030 [0.007–0.061], 0.209 [0.137–0.289] and 0.022
   [0.000–0.068]** in **P5b** (with `ottawa` specificity falling to 0.836).

## How to report this

The defensible sentence is not "the sensitivity of `rcma` is 0.03", nor an
unqualified claim that estimate-based detection is capped at 0.55 everywhere.
It is:

> On 560 pre-specified Cochrane version pairs, the three detectors evaluable
> from pooled estimates alone fire on 1.5%, 6.2% and 4.8% of the pairs they
> answer, and none approaches the 0.60 sensitivity bar under the pre-specified
> labelling, the prevalence-corrected labelling, a pure-text score free of
> numerical flags, or an LLM-free Cochrane controlled-vocabulary outcome (8.6%
> prevalence). Across 933 multi-outcome matched pairs — and within the 230
> updates where study counts demonstrably grew and the theoretical ceiling
> clears 0.62 — sensitivities remain at or below 0.21 for all three methods.
