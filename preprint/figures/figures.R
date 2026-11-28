# Figures for preprint.md and the Research Synthesis Methods submission.
#
# Run from the repository root:
#   Rscript preprint/figures/figures.R
#
# Figure 1 is analytic: it needs no data. Figure 2 reads only the frozen,
# committed corpus outputs (corpus/data/confirmatory.json,
# posthoc-prevalence.json and posthoc-sensitivity.json), so it can be
# regenerated from a clean clone without the harvested records.
#
# Each figure is written as PDF (vector, for the journal) and PNG (for the
# Markdown, Word and HTML renders).

suppressPackageStartupMessages(library(jsonlite))

out_dir <- file.path("preprint", "figures")
data_dir <- file.path("corpus", "data")
stopifnot(dir.exists(out_dir), dir.exists(data_dir))

# Validated categorical palette (dataviz reference, slots 1-3), with a distinct
# marker shape per detector so identity never rests on colour alone.
col_series <- c(rcma = "#257de0", ottawa = "#f47230", barrowman = "#00b894")
pch_series <- c(rcma = 16, ottawa = 17, barrowman = 15)
ink <- "#191919"
ink2 <- "#666666"
grid_col <- "#e6e6e6"
band_col <- "#fbe3d6"

open_device <- function(stem, width, height, type) {
  path <- file.path(out_dir, paste0(stem, ".", type))
  if (type == "pdf") {
    grDevices::cairo_pdf(path, width = width, height = height, family = "Helvetica")
  } else {
    grDevices::png(path, width = width, height = height, units = "in", res = 300,
                   type = "cairo", family = "Helvetica")
  }
  path
}

# ---------------------------------------------------------------------------
# Figure 1. The Ottawa effect criterion as written (R/detector-ottawa.R):
# ratio of relative risk reductions, (1 - RR_new) / (1 - RR_prev), firing at
# <= 0.5 or >= 1.5. Held fixed: an update that moves the risk ratio by a small
# absolute amount d towards benefit, RR_new = RR_prev - d. Then
# ratio = 1 + d / (1 - RR_prev), which crosses 1.5 once 1 - RR_prev <= 2 d.
# ---------------------------------------------------------------------------
ottawa_ratio <- function(rr_prev, rr_new) (1 - rr_new) / (1 - rr_prev)

fig1 <- function(type) {
  path <- open_device("fig1-ottawa-ratio", 6.5, 4.2, type)
  on.exit(grDevices::dev.off())
  op <- par(mar = c(4.2, 4.4, 1.2, 1.2), mgp = c(2.6, 0.7, 0), las = 1,
            col.axis = ink2, col.lab = ink, fg = ink2, cex = 0.95)
  on.exit(par(op), add = TRUE)

  x <- seq(0.40, 0.995, by = 0.0025)
  # Magnitude, not identity: one sequential hue (blue ramp steps 250, 450,
  # 650), light to dark as the move grows, plus a distinct marker per curve.
  deltas <- c(0.02, 0.05, 0.10)
  col_d <- c("#84b9f3", "#257de0", "#0f4a96")
  pch_d <- c(16, 17, 15)
  y_max <- 4

  plot(NA, xlim = c(0.40, 1.0), ylim = c(0.8, y_max), xaxs = "i", yaxs = "i",
       xlab = expression("Prior pooled risk ratio, " * RR[prev]),
       ylab = "Ottawa ratio of risk reductions", axes = FALSE)
  rect(0.40, 1.5, 1.0, y_max, col = band_col, border = NA)
  abline(h = c(1, 2, 3), col = grid_col, lwd = 1)
  abline(v = seq(0.5, 0.9, by = 0.1), col = grid_col, lwd = 1)
  abline(h = 1.5, col = ink2, lwd = 1, lty = 2)
  abline(v = 1, col = ink2, lwd = 1)
  axis(1, at = seq(0.4, 1, by = 0.1), labels = sprintf("%.1f", seq(0.4, 1, by = 0.1)),
       lwd = 0, lwd.ticks = 1, tck = -0.015)
  axis(2, at = c(1, 1.5, 2, 3, 4), labels = c("1.0", "1.5", "2.0", "3.0", "4.0"),
       lwd = 0, lwd.ticks = 1, tck = -0.015)
  text(0.415, 3.75, "Fires: change of at least 50%", adj = c(0, 0.5), col = ink, cex = 0.85)
  text(0.985, 0.88, "no effect", adj = c(1, 0.5), col = ink2, cex = 0.8)

  for (i in seq_along(deltas)) {
    d <- deltas[[i]]
    y <- ottawa_ratio(x, x - d)
    keep <- y <= y_max
    lines(x[keep], y[keep], col = col_d[[i]], lwd = 2)
    # Where the curve enters the firing region: 1 - RR_prev = 2 d.
    points(1 - 2 * d, 1.5, pch = pch_d[[i]], col = col_d[[i]], cex = 1.2)
  }
  legend(0.405, 3.55, bty = "n", cex = 0.85, text.col = ink,
         title = "Update moves RR by", title.col = ink, title.adj = 0,
         legend = sprintf("%.2f (fires once prior RR \u2265 %.2f)", deltas, 1 - 2 * deltas),
         col = col_d, pch = pch_d, lwd = 2, seg.len = 1.6)
  box(col = ink2, bty = "l")
  invisible(path)
}

# ---------------------------------------------------------------------------
# Figure 2. Arm B: sensitivity of the three summary-estimate detectors in the
# pre-specified analysis and in each post-hoc analysis, with the confidence
# intervals stored in the frozen outputs, against the pre-specified 0.60 bar.
# ---------------------------------------------------------------------------
read_out <- function(name) fromJSON(file.path(data_dir, name), simplifyVector = FALSE)

arm_b_rows <- function() {
  conf <- read_out("confirmatory.json")
  prev <- read_out("posthoc-prevalence.json")
  post <- read_out("posthoc-sensitivity.json")
  analyses <- list(
    list(label = "Pre-specified primary (52%)", src = conf$primary),
    list(label = "Prevalence corrected (23%)", src = prev$result),
    list(label = "P1 strict Ottawa domain", src = post$P1_strict_ottawa_domain),
    list(label = "P2 text-only outcome", src = post$P2_pure_text_score),
    list(label = "P3 Cochrane vocabulary, no LLM", src = post$P3_cochrane_controlled_vocabulary_no_llm),
    list(label = "P4 trials added", src = post$P4_documented_study_growth),
    list(label = "P5 all abstract outcomes", src = post$P5_multi_outcome_matching),
    list(label = "P5b all outcomes, trials added", src = post$P5b_multi_outcome_with_study_growth)
  )
  rows <- list()
  for (i in seq_along(analyses)) {
    a <- analyses[[i]]
    for (det in names(col_series)) {
      d <- a$src$detectors[[det]]
      stopifnot(!is.null(d), !is.null(d$ci$sensitivity))
      rows[[length(rows) + 1L]] <- data.frame(
        analysis = a$label, order = i, detector = det,
        sens = d$sensitivity, lo = d$ci$sensitivity[[1]], hi = d$ci$sensitivity[[2]],
        n_events = d$n_events, n_answered = d$n_answered, n_pairs = a$src$n_pairs,
        stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, rows)
}

fig2 <- function(type, rows) {
  path <- open_device("fig2-arm-b-sensitivity", 6.5, 5.0, type)
  on.exit(grDevices::dev.off())
  op <- par(mar = c(4.2, 13.2, 2.4, 1.0), mgp = c(2.6, 0.7, 0), las = 1,
            col.axis = ink2, col.lab = ink, fg = ink2, cex = 0.95)
  on.exit(par(op), add = TRUE)

  n_a <- max(rows$order)
  offset <- c(rcma = 0.22, ottawa = 0, barrowman = -0.22)
  y_of <- function(order, det) (n_a - order + 1) + offset[[det]]

  plot(NA, xlim = c(-0.012, 0.7), ylim = c(0.5, n_a + 0.5), xaxs = "i", yaxs = "i",
       xlab = "Sensitivity (95% CI)", ylab = "", axes = FALSE)
  abline(v = seq(0.1, 0.5, by = 0.1), col = grid_col, lwd = 1)
  abline(h = n_a - 0.5, col = ink2, lwd = 1, lty = 3)
  abline(v = 0.60, col = ink, lwd = 1.5, lty = 2)
  text(0.595, n_a + 0.5, "Pre-specified bar 0.60", adj = c(1, -0.4), col = ink,
       cex = 0.82, xpd = NA)
  axis(1, at = seq(0, 0.7, by = 0.1), labels = sprintf("%.1f", seq(0, 0.7, by = 0.1)),
       lwd = 0, lwd.ticks = 1, tck = -0.015)
  labs <- unique(rows[order(rows$order), c("order", "analysis")])
  axis(2, at = n_a - labs$order + 1, labels = labs$analysis, lwd = 0, tick = FALSE,
       col.axis = ink, cex.axis = 0.88)

  for (i in seq_len(nrow(rows))) {
    r <- rows[i, ]
    y <- y_of(r$order, r$detector)
    segments(r$lo, y, r$hi, y, col = col_series[[r$detector]], lwd = 2)
    points(r$sens, y, pch = pch_series[[r$detector]], col = col_series[[r$detector]],
           cex = 1.05, xpd = NA)
  }
  text(0.585, n_a - 0.5, "Post hoc", adj = c(1, 1.4), col = ink2, cex = 0.8)
  legend(0.38, 2.75, bty = "n", cex = 0.85,
         legend = c("rcma", "ottawa", "barrowman"), text.col = ink,
         col = col_series, pch = pch_series, lwd = 2, seg.len = 1.4)
  box(col = ink2, bty = "l")
  invisible(path)
}

rows <- arm_b_rows()
for (type in c("pdf", "png")) {
  fig1(type)
  fig2(type, rows)
}
write.csv(rows, file.path(out_dir, "fig2-arm-b-sensitivity.csv"), row.names = FALSE)
cat("max sensitivity across all analyses:", format(max(rows$sens), digits = 3),
    "| max upper CI:", format(max(rows$hi), digits = 3), "\n")
