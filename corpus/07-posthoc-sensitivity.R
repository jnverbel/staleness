#!/usr/bin/env Rscript
#
# POST HOC SENSITIVITY AND AUDIT SUITE ON ARM B.
#
# Runs AFTER the pre-specified confirmatory evaluation (05-confirmatory.R) and
# the prevalence correction (06-posthoc-prevalence.R). Per PROTOCOL.md §8,
# neither corpus/data/confirmatory.json nor corpus/data/posthoc-prevalence.json
# is touched; every number computed here is written to
# corpus/data/posthoc-sensitivity.json and labelled POST HOC throughout.
#
# Purpose: audit and test every methodological objection that applies to the
# Arm B design:
#
#   Audit A -- Filter selection bias and the 45% ceiling:
#     Quantifies how the single-first-effect filter (560 vs 1,265 excluded
#     pairs) selects identical estimates (75.2% vs 11.1%), and reproduces the
#     exact identical-effect shares among labelled events (60.5% at threshold
#     0.104 -> ceiling 0.395; 45.3% at threshold 1.346 -> ceiling 0.547).
#
#   P1 -- Strict Ottawa domain (RR and OR only, excluding 32 HR pairs):
#     PROTOCOL.md §2 states that the significance signal alone is not the
#     published Ottawa detector, while 05-confirmatory.R included HR in
#     RATIO_MEASURES. Evaluates ottawa on RR and OR only (n = 467).
#
#   P2 -- Pure-text outcome score (removing numerical circularity):
#     Removes `significance_flipped` and `direction_flipped` from `screen.score`
#     so the outcome label never inspects `effect_from` or `effect_to`.
#
#   P3 -- Objective Cochrane vocabulary outcome (zero LLM, zero threshold):
#     Defines an event directly as a change in Cochrane's controlled vocabulary
#     (`certainty_moved | no_evidence_flipped | no_difference_flipped`),
#     requiring neither the LLM calibration sample nor a prevalence threshold.
#
#   P4 -- Pairs with documented new studies (`k_to > k_from`):
#     Restricts evaluation to updates where the parsed study count grew,
#     separating genuine evidence accumulation from zero-new-trial rewrites.
#
#   P5 -- Multi-outcome abstract matching (`versions.jsonl`, all parsed effects):
#     78.2% of abstracts with effects at both ends report two or more pooled
#     estimates (median 3). Matches across ALL effects in both abstracts after
#     stripping study/participant counts from each effect's local context,
#     recovering 933 comparable pairs (+67%), and re-runs all three detectors.
#
#   Audit B -- Breakdown of the 120 LLM-coded calibration pairs:
#     Audits `codes-claude.json` against objective flags and text similarity.
#
# Usage:
#   Rscript corpus/07-posthoc-sensitivity.R --selftest
#   Rscript corpus/07-posthoc-sensitivity.R

if (!requireNamespace("staleness", quietly = TRUE)) {
  if (file.exists("DESCRIPTION") && requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(".", quiet = TRUE)
  } else {
    stop("this script runs against the staleness package, which is not installed.\n",
         "  Install first with: R CMD INSTALL .", call. = FALSE)
  }
}
suppressMessages({
  if ("staleness" %in% loadedNamespaces()) {
    if (!("package:staleness" %in% search())) attachNamespace("staleness")
  } else {
    library(staleness)
  }
  library(metafor)
  library(jsonlite)
})

HERE <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
if (is.na(HERE) || !nzchar(HERE)) HERE <- "corpus"
source(file.path(HERE, "05-confirmatory.R"), local = FALSE)

DATA <- file.path(HERE, "data")
OUT_SENS <- file.path(DATA, "posthoc-sensitivity.json")
STRICT_OTTAWA_MEASURES <- c("RR", "OR")

same_effect <- function(ef, et) {
  identical(as.numeric(ef$est), as.numeric(et$est)) &&
    identical(as.numeric(ef$lo), as.numeric(et$lo)) &&
    identical(as.numeric(ef$hi), as.numeric(et$hi))
}

pure_text_score <- function(p) {
  s <- p$screen
  round(
    2.0 * (1 - as.numeric(s$similarity)) +
      1.0 * isTRUE(s$certainty_moved) +
      1.0 * isTRUE(s$hedge_moved) +
      1.5 * isTRUE(s$no_evidence_flipped) +
      1.0 * isTRUE(s$no_difference_flipped),
    3
  )
}

vocab_event <- function(p) {
  s <- p$screen
  isTRUE(s$certainty_moved) ||
    isTRUE(s$no_evidence_flipped) ||
    isTRUE(s$no_difference_flipped)
}

moved_50pct <- function(ef, et) {
  m <- toupper(ef$measure)
  if (!(m %in% c("RR", "OR", "HR", "IRR"))) return(NA)
  if (!is.finite(ef$est) || !is.finite(et$est) || ef$est <= 0 || et$est <= 0) return(NA)
  r <- et$est / ef$est
  r <= 0.5 || r >= 1.5
}

evaluate_custom <- function(pairs, event_vec, ottawa_measures = STRICT_OTTAWA_MEASURES) {
  rows <- vector("list", length(pairs))
  for (i in seq_along(pairs)) {
    p <- pairs[[i]]
    ef <- p$effect_from; et <- p$effect_to
    prev <- as_pooled(ef); new <- as_pooled(et)
    measure <- toupper(ef$measure)

    n_prev <- p$counts_from$n_participants
    n_to   <- p$counts_to$n_participants
    n_prev <- if (is.null(n_prev) || !length(n_prev)) NA_real_ else as.numeric(n_prev)
    n_to   <- if (is.null(n_to)   || !length(n_to))   NA_real_ else as.numeric(n_to)
    barrowman_ok <- is.finite(n_prev) && is.finite(n_to) && n_to > n_prev
    n_new <- if (barrowman_ok) n_to - n_prev else NA_real_
    have_both <- !is.null(prev) && !is.null(new)

    rows[[i]] <- list(
      review_id = p$review_id,
      measure   = measure,
      event     = isTRUE(event_vec[i]),
      identical = same_effect(ef, et),
      rcma      = ask(function() rcma(prev, new), have_both),
      ottawa    = ask(function() ottawa(prev, new),
                      have_both && measure %in% ottawa_measures),
      barrowman = ask(function() barrowman(prev, n_prev = n_prev, n_new = n_new),
                      have_both && barrowman_ok)
    )
  }
  rows
}

summarise_arm <- function(rows, contaminated = CONTAMINATED_PAIRS$method, R = BOOT_R) {
  detectors <- c("rcma", "ottawa", "barrowman")
  ev <- vapply(rows, function(r) isTRUE(r$event), logical(1))
  id <- vapply(rows, function(r) isTRUE(r$identical), logical(1))
  dets <- stats::setNames(lapply(detectors, function(d) {
    m <- rates_for(rows, d)
    st <- vapply(rows, function(r) r[[d]]$state, character(1))
    fired <- vapply(rows, function(r) isTRUE(r[[d]]$fired), logical(1))
    ans <- sum(st == "answered")
    ci <- list(
      sensitivity = boot_ci(rows, d, "sensitivity", R = R),
      specificity = boot_ci(rows, d, "specificity", R = R),
      eligibility = boot_ci(rows, d, "eligibility", R = R)
    )
    c(m, list(
      fired = sum(fired),
      firing_rate = if (ans > 0) sum(fired) / ans else NA_real_,
      ci = ci,
      result = classify(m, ci),
      contaminated = d %in% contaminated
    ))
  }), detectors)

  id_among_events <- if (sum(ev) > 0) mean(id[ev]) else NA_real_
  list(
    n_pairs = length(rows),
    n_reviews = length(unique(vapply(rows, function(r) r$review_id, character(1)))),
    n_events = sum(ev),
    prevalence = if (length(rows) > 0) mean(ev) else NA_real_,
    identical_effect_rate = if (length(rows) > 0) mean(id) else NA_real_,
    identical_among_events = id_among_events,
    estimate_detector_ceiling = if (is.finite(id_among_events)) 1 - id_among_events else NA_real_,
    detectors = dets
  )
}

extract_multi_outcome_pairs <- function(data_dir) {
  py <- paste(
    "import json, os, re, sys",
    "from difflib import SequenceMatcher",
    "D = sys.argv[1]",
    "EFF = re.compile(r'\\b(RR|OR|HR|MD|SMD|RD|IRR)\\s*[=:]?\\s*(-?\\d+\\.\\d+)[,;]?\\s*(?:95%\\s*(?:CI|confidence interval)\\s*[:=]?\\s*)(-?\\d+\\.\\d+)\\s*(?:to|,|-|\\u2013)\\s*(-?\\d+\\.\\d+)', re.I)",
    "def clean_ctx(abstract, start, prev_end):",
    "    raw = re.sub(r'<[^>]+>', ' ', abstract[max(prev_end, start - 140):start])",
    "    parts = re.split(r'\\.\\s+', raw)",
    "    seg = parts[-1] if len(parts[-1].strip()) >= 15 else raw",
    "    seg = re.sub(r'\\([^)]*\\d[^)]*\\)', ' ', seg)",
    "    seg = re.sub(r'\\b\\d[\\d,.]*\\s*(?:studies|trials|RCTs|participants|women|men|patients|infants|children|events|people|adults)\\b', ' ', seg, flags=re.I)",
    "    seg = re.sub(r'\\b(?:one|two|three|four|five|six|seven|eight|nine|ten)\\s+(?:studies|trials|RCTs)\\b', ' ', seg, flags=re.I)",
    "    seg = re.sub(r'\\b(?:probably|may|might|appear to|appears to|likely|slightly)?\\s*(?:reduces?|increased?|increases?|improves?|improved|decreases?|decreased|lowers?|lowered|prevented|prevents?)\\b', ' ', seg, flags=re.I)",
    "    return re.sub(r'\\s+', ' ', seg).strip().lower()",
    "def all_eff(ab):",
    "    out, pe = [], 0",
    "    for m in EFF.finditer(ab or ''):",
    "        est, lo, hi = float(m.group(2)), float(m.group(3)), float(m.group(4))",
    "        if lo <= est <= hi:",
    "            out.append({'measure': m.group(1).upper(), 'est': est, 'lo': lo, 'hi': hi, 'ctx': clean_ctx(ab, m.start(), pe)})",
    "        pe = m.end()",
    "    return out",
    "V = {}",
    "with open(os.path.join(D, 'versions.jsonl')) as fh:",
    "    for l in fh:",
    "        r = json.loads(l); V[(r['review_id'], r['version'])] = r.get('abstract') or ''",
    "S = [json.loads(l) for l in open(os.path.join(D, 'screened.jsonl'))]",
    "counts_per_abs = []",
    "matched = []",
    "for r in S:",
    "    if not (r.get('effect_from') and r.get('effect_to')): continue",
    "    fd, td = r.get('from_date'), r.get('to_date')",
    "    if not fd or not td or not (td > fd): continue",
    "    e1 = all_eff(V.get((r['review_id'], r['from_version']), ''))",
    "    e2 = all_eff(V.get((r['review_id'], r['to_version']), ''))",
    "    counts_per_abs.append(len(e1))",
    "    best, bsim = None, 0.0",
    "    for x in e1:",
    "        for y in e2:",
    "            if x['measure'] != y['measure'] or len(x['ctx']) < 12 or len(y['ctx']) < 12: continue",
    "            sim = SequenceMatcher(None, x['ctx'], y['ctx']).ratio()",
    "            if sim >= 0.80 and sim > bsim:",
    "                bsim, best = sim, (x, y, round(sim, 3))",
    "    if best:",
    "        r2 = dict(r); r2['effect_from'] = best[0]; r2['effect_to'] = best[1]; r2['matched_sim'] = best[2]",
    "        matched.append(r2)",
    "c_sorted = sorted(counts_per_abs)",
    "meta = {'n_both_effect': len(counts_per_abs), 'median_effects_per_abstract': c_sorted[len(c_sorted)//2], 'mean_effects_per_abstract': round(sum(counts_per_abs)/len(counts_per_abs), 3), 'share_ge2_effects': round(sum(1 for c in counts_per_abs if c >= 2)/len(counts_per_abs), 4)}",
    "print(json.dumps({'meta': meta, 'pairs': matched}))",
    sep = "\n"
  )
  tf <- tempfile(fileext = ".py")
  on.exit(unlink(tf), add = TRUE)
  writeLines(py, tf)
  raw <- system2("python3", c(tf, data_dir), stdout = TRUE)
  fromJSON(paste(raw, collapse = "\n"), simplifyVector = FALSE)
}

selftest_sens <- function() {
  cat("selftest (07-posthoc-sensitivity): synthetic pairs, corpus/data/ untouched\n")
  mk <- function(id, est_f, est_t, measure = "RR", sim = 0.4, cert = TRUE, k_f = 5, k_t = 8) {
    list(
      review_id = id, same_abstract = FALSE, comparable_effects = TRUE,
      from_date = "2016-01-01", to_date = "2020-01-01",
      conclusions_from = "a", conclusions_to = "b",
      effect_from = list(measure = measure, est = est_f, lo = est_f * 0.8, hi = est_f * 1.25),
      effect_to   = list(measure = measure, est = est_t, lo = est_t * 0.8, hi = est_t * 1.25),
      counts_from = list(n_participants = 500, k_studies = k_f),
      counts_to   = list(n_participants = 900, k_studies = k_t),
      screen = list(
        similarity = sim, certainty_moved = cert, hedge_moved = FALSE,
        no_evidence_flipped = FALSE, no_difference_flipped = FALSE,
        significance_flipped = TRUE, direction_flipped = FALSE,
        score = round(2 * (1 - sim) + 1 * cert + 1, 3)
      )
    )
  }
  ps <- list(
    mk("R1", 0.80, 0.80, "RR", sim = 0.3, cert = TRUE),
    mk("R2", 0.80, 0.35, "RR", sim = 0.3, cert = TRUE),
    mk("R3", 0.85, 0.40, "HR", sim = 0.9, cert = FALSE),
    mk("R4", 0.90, 0.90, "OR", sim = 1.0, cert = FALSE)
  )
  # Pure text score strips the +1.0 from significance_flipped
  stopifnot(all.equal(pure_text_score(ps[[4]]), 0))
  rows <- evaluate_custom(ps, vapply(ps, vocab_event, logical(1)), STRICT_OTTAWA_MEASURES)
  arm <- summarise_arm(rows, R = 50)
  # HR is excluded under strict Ottawa domain (1 not_evaluable out of 4)
  stopifnot(arm$detectors$ottawa$n_not_eval == 1)
  # Ceiling = 1 - identical_among_events (1 of 2 events has identical effect -> 0.5)
  stopifnot(all.equal(arm$estimate_detector_ceiling, 0.5))
  cat("selftest passed\n")
  invisible(TRUE)
}

main_sens <- function() {
  args <- commandArgs(TRUE)
  if ("--selftest" %in% args) return(selftest_sens())

  screened_path <- file.path(DATA, "screened.jsonl")
  versions_path <- file.path(DATA, "versions.jsonl")
  if (!file.exists(screened_path) || !file.exists(versions_path)) {
    stop("corpus/data/screened.jsonl and versions.jsonl are required to regenerate ",
         "posthoc-sensitivity.json (run 01-harvest.py, 02-chains.py, 03-screen.py first).",
         call. = FALSE)
  }

  pairs_all <- read_pairs(screened_path)
  pairs_560 <- eligible_set(pairs_all)$pairs

  # --- Audit A: Filter selection bias & the 45% ceiling ---------------------
  both_eff <- Filter(function(p) !is.null(p$effect_from) && !is.null(p$effect_to), pairs_all)
  excl_eff <- Filter(function(p) !isTRUE(p$comparable_effects), both_eff)

  id_560  <- vapply(pairs_560, function(p) same_effect(p$effect_from, p$effect_to), logical(1))
  id_excl <- vapply(excl_eff,  function(p) same_effect(p$effect_from, p$effect_to), logical(1))

  mv_560  <- vapply(pairs_560, function(p) moved_50pct(p$effect_from, p$effect_to), logical(1))
  mv_excl <- vapply(excl_eff,  function(p) moved_50pct(p$effect_from, p$effect_to), logical(1))

  scores_orig <- vapply(pairs_560, function(p) as.numeric(p$screen$score), numeric(1))
  thr_52 <- outcome_threshold(scores_orig, 0.52)
  thr_23 <- outcome_threshold(scores_orig, 0.23)
  ev_52  <- scores_orig >= thr_52
  ev_23  <- scores_orig >= thr_23

  filter_audit <- list(
    n_both_effects = length(both_eff),
    n_analysed_comparable = length(pairs_560),
    n_excluded_by_context_or_measure = length(excl_eff),
    identical_rate_analysed = mean(id_560),
    identical_rate_excluded = mean(id_excl),
    moved_50pct_analysed = mean(mv_560, na.rm = TRUE),
    moved_50pct_n_ratio_analysed = sum(!is.na(mv_560)),
    moved_50pct_excluded = mean(mv_excl, na.rm = TRUE),
    moved_50pct_n_ratio_excluded = sum(!is.na(mv_excl)),
    ceiling_at_prespecified_52pct = list(
      threshold = thr_52,
      n_events = sum(ev_52),
      identical_among_events = mean(id_560[ev_52]),
      max_sensitivity = 1 - mean(id_560[ev_52])
    ),
    ceiling_at_corrected_23pct = list(
      threshold = thr_23,
      n_events = sum(ev_23),
      identical_among_events = mean(id_560[ev_23]),
      max_sensitivity = 1 - mean(id_560[ev_23])
    )
  )

  # --- P1: Strict Ottawa domain (RR & OR only, corrected 23% prevalence) ----
  p1_strict_ottawa <- summarise_arm(
    evaluate_custom(pairs_560, ev_23, STRICT_OTTAWA_MEASURES)
  )

  # --- P2: Pure-text score (no significance_flipped / direction_flipped) ----
  scores_pure <- vapply(pairs_560, pure_text_score, numeric(1))
  thr_pure_23 <- outcome_threshold(scores_pure, 0.23)
  p2_pure_text <- summarise_arm(
    evaluate_custom(pairs_560, scores_pure >= thr_pure_23, STRICT_OTTAWA_MEASURES),
    contaminated = character(0)
  )
  p2_pure_text$threshold <- thr_pure_23

  # --- P3: Objective Cochrane controlled-vocabulary outcome (no LLM) --------
  ev_vocab_560 <- vapply(pairs_560, vocab_event, logical(1))
  p3_cochrane_vocab <- summarise_arm(
    evaluate_custom(pairs_560, ev_vocab_560, STRICT_OTTAWA_MEASURES),
    contaminated = character(0)
  )

  # --- P4: Subset with documented study-count growth (k_to > k_from) --------
  has_k_growth <- vapply(pairs_560, function(p) {
    kf <- p$counts_from$k_studies; kt <- p$counts_to$k_studies
    !is.null(kf) && !is.null(kt) && is.finite(kf) && is.finite(kt) && kt > kf
  }, logical(1))
  pairs_kgrew <- pairs_560[has_k_growth]
  scores_kgrew <- vapply(pairs_kgrew, pure_text_score, numeric(1))
  # Apply the same pure-text threshold calibrated on the comparable set
  p4_k_studies_grew <- summarise_arm(
    evaluate_custom(pairs_kgrew, scores_kgrew >= thr_pure_23, STRICT_OTTAWA_MEASURES),
    contaminated = character(0)
  )

  # --- P5: Multi-outcome abstract matching across all parsed effects --------
  multi <- extract_multi_outcome_pairs(DATA)
  pairs_multi <- multi$pairs
  scores_multi_pure <- vapply(pairs_multi, pure_text_score, numeric(1))
  # Estimate stratum-reweighted prevalence on the 933-pair set using the 120-pair coding
  key   <- fromJSON(file.path(DATA, "coding", "key.json"), simplifyDataFrame = TRUE)
  codes <- fromJSON(file.path(DATA, "coding", "codes-claude.json"), simplifyVector = TRUE)
  usable_scores <- sort(vapply(both_eff, function(p) as.numeric(p$screen$score), numeric(1)),
                        decreasing = TRUE)
  n_us <- length(usable_scores)
  cut_alto  <- usable_scores[n_us %/% 3]
  cut_medio <- usable_scores[2 * (n_us %/% 3)]
  multi_orig_scores <- vapply(pairs_multi, function(p) as.numeric(p$screen$score), numeric(1))
  w_alto  <- mean(multi_orig_scores >= cut_alto)
  w_medio <- mean(multi_orig_scores < cut_alto & multi_orig_scores >= cut_medio)
  w_bajo  <- mean(multi_orig_scores < cut_medio)
  prev_multi <- 0.85 * w_alto + 0.65 * w_medio + 0.08 * w_bajo
  thr_multi_pure <- outcome_threshold(scores_multi_pure, prev_multi)

  p5_multi_outcome <- summarise_arm(
    evaluate_custom(pairs_multi, scores_multi_pure >= thr_multi_pure, STRICT_OTTAWA_MEASURES),
    contaminated = character(0)
  )
  p5_multi_outcome$meta <- multi$meta
  p5_multi_outcome$reweighted_prevalence <- prev_multi
  p5_multi_outcome$threshold_pure_text <- thr_multi_pure

  # Also evaluate multi-outcome restricted to documented k_studies growth
  multi_kgrew_idx <- vapply(pairs_multi, function(p) {
    kf <- p$counts_from$k_studies; kt <- p$counts_to$k_studies
    !is.null(kf) && !is.null(kt) && is.finite(kf) && is.finite(kt) && kt > kf
  }, logical(1))
  p5b_multi_k_grew <- summarise_arm(
    evaluate_custom(pairs_multi[multi_kgrew_idx],
                    scores_multi_pure[multi_kgrew_idx] >= thr_multi_pure,
                    STRICT_OTTAWA_MEASURES),
    contaminated = character(0)
  )

  # --- Audit B: LLM coder audit on the 120 sampled pairs --------------------
  key$code <- unname(codes[as.character(key$n)])
  by_id <- stats::setNames(
    pairs_all,
    vapply(pairs_all, function(p) paste(p$review_id, p$from_version, p$to_version), character(1))
  )
  maj_rows <- key[key$code == "major", ]
  hard_vocab_or_stat <- 0L; deep_rewrite <- 0L; other_major <- 0L
  for (i in seq_len(nrow(maj_rows))) {
    pid <- paste(maj_rows$review_id[i], maj_rows$from_version[i], maj_rows$to_version[i])
    sc <- by_id[[pid]]$screen
    if (isTRUE(sc$certainty_moved) || isTRUE(sc$no_evidence_flipped) ||
        isTRUE(sc$no_difference_flipped) || isTRUE(sc$significance_flipped) ||
        isTRUE(sc$direction_flipped)) {
      hard_vocab_or_stat <- hard_vocab_or_stat + 1L
    } else if (as.numeric(sc$similarity) < 0.50) {
      deep_rewrite <- deep_rewrite + 1L
    } else {
      other_major <- other_major + 1L
    }
  }
  coder_audit <- list(
    coder_type = "Large Language Model (Anthropic Claude, blind single-pass coding of corpus/data/coding/blind.txt)",
    human_adjudicated = FALSE,
    n_sampled = nrow(key),
    counts = as.list(table(key$code)),
    major_breakdown = list(
      explicit_tier_evidence_or_stat_flip = hard_vocab_or_stat,
      substantial_rewrite_sim_below_050 = deep_rewrite,
      higher_similarity_without_explicit_flag = other_major
    )
  )

  out <- list(
    label = "POST HOC SENSITIVITY AND AUDIT SUITE -- does not replace confirmatory.json",
    filter_and_ceiling_audit = filter_audit,
    P1_strict_ottawa_domain = p1_strict_ottawa,
    P2_pure_text_score = p2_pure_text,
    P3_cochrane_controlled_vocabulary_no_llm = p3_cochrane_vocab,
    P4_documented_study_growth = p4_k_studies_grew,
    P5_multi_outcome_matching = p5_multi_outcome,
    P5b_multi_outcome_with_study_growth = p5b_multi_k_grew,
    coder_audit = coder_audit
  )
  write(toJSON(out, auto_unbox = TRUE, digits = 6, pretty = TRUE), OUT_SENS)

  cat("\n=== POST-HOC SENSITIVITY & AUDIT SUMMARY ===\n")
  cat(sprintf("Filter audit: %d analysed (%.1f%% identical, %.1f%% >=50%% move) vs %d excluded (%.1f%% identical, %.1f%% >=50%% move)\n",
              filter_audit$n_analysed_comparable,
              100 * filter_audit$identical_rate_analysed,
              100 * filter_audit$moved_50pct_analysed,
              filter_audit$n_excluded_by_context_or_measure,
              100 * filter_audit$identical_rate_excluded,
              100 * filter_audit$moved_50pct_excluded))
  cat(sprintf("Ceiling (560 pairs): %.1f%% identical among events at 23%% -> ceiling %.3f (at 52%%: %.1f%% -> ceiling %.3f)\n",
              100 * filter_audit$ceiling_at_corrected_23pct$identical_among_events,
              filter_audit$ceiling_at_corrected_23pct$max_sensitivity,
              100 * filter_audit$ceiling_at_prespecified_52pct$identical_among_events,
              filter_audit$ceiling_at_prespecified_52pct$max_sensitivity))

  show_arm <- function(tag, a) {
    cat(sprintf("\n[%s] n=%d pairs (%d reviews), events=%d (%.1f%%), ceiling=%.3f\n",
                tag, a$n_pairs, a$n_reviews, a$n_events, 100 * a$prevalence,
                a$estimate_detector_ceiling))
    for (d in c("rcma", "ottawa", "barrowman")) {
      m <- a$detectors[[d]]
      cat(sprintf("  %-10s ans=%3d  fire=%4.1f%%  sens=%.3f [%.3f-%.3f]  spec=%.3f  -> %s\n",
                  d, m$n_answered, 100 * m$firing_rate,
                  m$sensitivity, m$ci$sensitivity["lo"], m$ci$sensitivity["hi"],
                  m$specificity, toupper(m$result)))
    }
  }
  show_arm("P1 strict ottawa (RR/OR)", p1_strict_ottawa)
  show_arm("P2 pure-text score (no circularity)", p2_pure_text)
  show_arm("P3 Cochrane vocabulary (no LLM, no threshold)", p3_cochrane_vocab)
  show_arm("P4 k_studies grew (560-subset)", p4_k_studies_grew)
  show_arm("P5 multi-outcome matched (all abstract effects)", p5_multi_outcome)
  show_arm("P5b multi-outcome + k_studies grew", p5b_multi_k_grew)
  cat("\nwritten:", OUT_SENS, "\n")
  invisible(TRUE)
}

if (sys.nframe() == 0L) main_sens()
