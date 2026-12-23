## Resubmission

This is a resubmission. In response to the review by Leonie Gamer
(23 December 2026):

* Single quotes in `DESCRIPTION` are now used only for package, software and
  API names. They were removed from the function name
  sufficiency_changepoint() and from the name of the methods vignette.
* The example in `man/plot.staleness_backtest.Rd` no longer calls `par()`. It
  saved and restored the graphical parameters without changing any of them, so
  both lines were removed. No example or vignette changes `par()`, `options()`
  or the working directory.

An earlier resubmission replaced the relative link `corpus/RESULTS.md` in
`README.md` with its full URL.

## Submission

This is a new submission.

This is version 0.2.0. Version 0.1.0 was prepared but never submitted: a
methodological review found five problems of validity before it went out, two
of which required breaking changes to the interface, and a non-destructive
tabular constructor (`stream_from_data()` and `validate_stream_data()`) was
added alongside an explicit `metafor (>= 5.0-1)` floor, so the version was
raised rather than sending an API that would have to change immediately.

## Test environments

* macOS 27.3 (arm64), R 4.6.1 — local
* macOS latest (arm64), R release — GitHub Actions
* Windows Server 2022 (ucrt), R release — GitHub Actions
* Ubuntu 24.04, R devel (4.7.0) — GitHub Actions
* Ubuntu 24.04, R release (4.6.1) — GitHub Actions
* Ubuntu 24.04, R 4.5.3, 4.4.3, 4.3.3 and 4.2.3 — GitHub Actions
* Windows, R release & R devel — win-builder (`check_win_release()` / `check_win_devel()`)

## R CMD check results

0 errors | 0 warnings | 1 note

The note is `New submission` from the incoming-feasibility check, and it is
the only one in the resubmitted package: verified on a public repository with a full `--as-cran` run
including the PDF manual, and on win-builder under both R-release and R-devel.
Both win-builder runs were repeated on this version on 23 December 2026, with
the same single note and the tests taking 229s and 222s respectively.

That note also lists two words as possibly misspelled in `DESCRIPTION`, and
both are correct as written:

* **Shojania** is a surname — Kaveh G. Shojania, first author of the survival
  analysis the package cites and of the AHRQ technical review the Ottawa
  method comes from.
* **backtesting** is the standard term for evaluating a rule against the
  history it would have been applied to, and it is what the package's second
  half does.

They are in `inst/WORDLIST`, which silences `spelling::spell_check_package()`
locally but is not read by the incoming-feasibility check, so they surface
there and nowhere else.

`checking examples ... OK` and `checking tests ... OK` on all of the above.

The PDF manual is built and checked locally and on one CI job, not on all of
them: the other seven pass `--no-manual` to keep them light. That split exists
because of a failure it caused. An earlier version passed eight platforms with
`--no-manual` everywhere, so no job built the manual at all, and a single Greek
letter in an `.Rd` file broke LaTeX where only CRAN would have seen it.

The repository is public, so the URLs in `DESCRIPTION` resolve; an earlier
draft of this file said they would 404 because the repository was private
while the submission was prepared, and that is no longer the case.

## Maintainer

Javier Núñez <jnverbel@gmail.com>. A personal address rather than an
institutional one, deliberately: it will outlive any affiliation, and CRAN
needs a maintainer address that keeps working.

## Notes for the reviewer

* `Language: en-GB`. The prose is consistently British throughout (21
  occurrences of `-ise`/`-ised` forms, none American). `inst/WORDLIST` holds
  the remaining flagged tokens, which are variable names (`yi`, `vi`, `ni`),
  author surnames from the bibliography, and domain terms (`backtest`,
  `metafor`, `pivotality`).

* `metaanalyses` appears once, in `vignette("methods")`. It is not a typo: it
  is the spelling used in the title of Ioannidis & Lau (2001), *PNAS*
  98(3):831–836, and the citation reproduces it verbatim.

* The package depends on `metafor` for all model fitting and does no fitting
  of its own. `metadat` is used only to supply an example dataset in the
  vignettes and is in `Suggests`.

* `sufficiency_changepoint()` implements a published method with one declared deviation:
  the stability half is tested with a change-point statistic under a
  permutation null rather than with an OLS slope on the cumulative series.
  The reason is that the published test has no valid null distribution — a
  *t*-test on a cumulative mean is autocorrelated by construction — and fired
  on 209 of 300 samples containing no change. The deviation, the measured
  calibration of the replacement, and the regimes where it loses power are
  documented in `vignette("methods")` and in `?sufficiency_changepoint`. The published
  slope is still computed and returned.

* No function writes to the user's home filespace, options, or par. The two
  detectors that randomise restore the caller's `.Random.seed` on exit,
  including on error, and leave a session that had no random stream with none.
