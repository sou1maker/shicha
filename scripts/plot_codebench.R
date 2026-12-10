# Base R figures for the CodeBench matched analysis.

codebench_plot_colours <- c(
  ink = "#172B3B", grid = "#CFD9E0", blue = "#135E89",
  orange = "#AD4D24", band = "#DCEAF2"
)

codebench_png <- function(path, draw, width = 1500, height = 940) {
  default_type <- if (.Platform$OS.type == "windows") "windows" else "Xlib"
  device_type <- if (capabilities("cairo")) "cairo" else getOption("bitmapType", default_type)
  grDevices::png(path, width = width, height = height, res = 145, bg = "white", type = device_type)
  on.exit(grDevices::dev.off())
  graphics::par(
    family = "sans", fg = codebench_plot_colours[["ink"]],
    col.axis = codebench_plot_colours[["ink"]], col.lab = codebench_plot_colours[["ink"]],
    col.main = codebench_plot_colours[["ink"]], las = 1,
    mar = c(5.0, 5.0, 3.2, 1.4), mgp = c(2.8, 0.7, 0)
  )
  draw()
  invisible(path)
}

plot_effort_balance <- function(data, pairs) {
  colours <- codebench_plot_colours
  graphics::par(mfrow = c(1, 2), cex = 1)
  graphics::par(mar = c(5.0, 5.7, 3.2, 1.3))
  by_assignment <- split(data, data$assignment_key, drop = TRUE)
  has_both_groups <- vapply(by_assignment, function(rows) {
    all(c("dispersed", "concentrated") %in% rows$timing_group)
  }, logical(1))
  both_groups <- by_assignment[has_both_groups]

  if (length(both_groups)) {
    group_range <- function(group) {
      vapply(both_groups, function(rows) {
        range(rows$active_bins[rows$timing_group == group])
      }, numeric(2))
    }
    dispersed <- group_range("dispersed")
    concentrated <- group_range("concentrated")
    assignment_label <- vapply(both_groups, function(rows) {
      paste(rows$class_id[1L], rows$assignment_id[1L], sep = "/")
    }, character(1))
    if (length(unique(data$semester)) > 1L) {
      semester <- vapply(both_groups, function(rows) rows$semester[1L], character(1))
      assignment_label <- paste(semester, assignment_label)
    }
    y <- rev(seq_along(both_groups))
    limits <- range(dispersed, concentrated)
    graphics::plot(
      NA_real_, NA_real_, xlim = limits, ylim = c(-1.0, max(y) + 0.6), log = "x",
      yaxt = "n", xlab = "Active 5-minute bins", ylab = "",
      main = "Effort ranges before matching"
    )
    graphics::axis(2, at = y, labels = assignment_label, tick = FALSE, cex.axis = 0.63)
    graphics::abline(h = y + 0.5, col = colours[["grid"]], lwd = 0.5)
    for (i in seq_along(y)) {
      graphics::segments(dispersed[1L, i], y[i] + 0.14, dispersed[2L, i], y[i] + 0.14,
                         col = colours[["blue"]], lwd = 1.8)
      graphics::points(dispersed[, i], rep(y[i] + 0.14, 2), col = colours[["blue"]],
                       pch = 16, cex = 0.42)
      graphics::segments(concentrated[1L, i], y[i] - 0.14, concentrated[2L, i], y[i] - 0.14,
                         col = colours[["orange"]], lwd = 1.8)
      graphics::points(concentrated[, i], rep(y[i] - 0.14, 2), col = colours[["orange"]],
                       pch = 16, cex = 0.42)
    }
    graphics::legend("bottom", c("Dispersed", "Concentrated"),
                     col = colours[c("blue", "orange")], lty = 1, lwd = 2,
                     horiz = TRUE, bty = "n", cex = 0.78)
    graphics::mtext(sprintf("%d assignments with both descriptive groups", length(both_groups)),
                    side = 1, line = 3.9, cex = 0.72)
  } else {
    graphics::plot.new()
    graphics::title("Effort ranges before matching")
    graphics::text(0.5, 0.5, "No assignment contains both descriptive groups.", cex = 0.8)
  }

  graphics::par(mar = c(5.0, 5.0, 3.2, 1.4))
  limits <- range(pairs$low_active_bins, pairs$high_active_bins)
  graphics::plot(
    pairs$low_active_bins, pairs$high_active_bins, xlim = limits, ylim = limits,
    log = "xy", type = "n", xlab = "Active bins, lower late share",
    ylab = "Active bins, higher late share", main = "Effort within matched pairs"
  )
  graphics::lines(limits, limits, col = colours[["ink"]], lty = 2)
  graphics::points(pairs$low_active_bins, pairs$high_active_bins, pch = 16,
                   col = grDevices::adjustcolor(colours[["blue"]], alpha.f = 0.48))
  identical_effort <- sum(pairs$low_active_bins == pairs$high_active_bins)
  graphics::mtext(sprintf("%d pairs  |  %d with equal observed effort", nrow(pairs), identical_effort),
                  side = 1, line = 3.9, cex = 0.72)
}

plot_linear_association <- function(pairs, fit) {
  colours <- codebench_plot_colours
  graphics::plot(
    10 * pairs$late_gap_10, pairs$grade_gap, pch = 16,
    col = grDevices::adjustcolor(colours[["blue"]], alpha.f = 0.38),
    xlab = "Within-pair late editing share difference (percentage points)",
    ylab = "Within-pair total score difference (points)",
    main = "Matched differences in late editing and total score"
  )
  graphics::abline(h = 0, col = colours[["grid"]], lty = 2)
  coefficients <- stats::coef(fit)
  graphics::abline(coefficients[1L], coefficients[2L] / 10, col = colours[["orange"]], lwd = 2.5)
  graphics::legend("topright", c("Matched pair (higher minus lower share)", "Fitted linear regression"),
                   col = colours[c("blue", "orange")], pch = c(16, NA), lty = c(NA, 1),
                   lwd = 2, bty = "n", cex = 0.86)
}

plot_residuals_vs_fitted <- function(fitted, residuals, xlab, ylab, main) {
  colours <- codebench_plot_colours
  graphics::plot(fitted, residuals, xlab = xlab, ylab = ylab, main = main, pch = 16,
                 col = grDevices::adjustcolor(colours[["blue"]], alpha.f = 0.52))
  graphics::abline(h = 0, col = colours[["grid"]], lty = 2)
  if (length(unique(fitted)) >= 4L) {
    graphics::lines(stats::lowess(fitted, residuals), col = colours[["orange"]], lwd = 2)
  }
}

plot_linear_diagnostics <- function(fit) {
  colours <- codebench_plot_colours
  graphics::par(mfrow = c(2, 2), cex = 1)
  graphics::par(mar = c(4.6, 4.8, 2.9, 1.3))
  fitted <- stats::fitted(fit)
  residuals <- stats::residuals(fit)
  standard_residuals <- stats::rstandard(fit)
  point_colour <- grDevices::adjustcolor(colours[["blue"]], alpha.f = 0.56)
  plot_residuals_vs_fitted(fitted, residuals, "Fitted score difference", "Residual (points)",
                           "Residuals versus fitted")
  stats::qqnorm(standard_residuals, pch = 16, col = point_colour,
                main = "Normal Q-Q", ylab = "Standardized residual")
  stats::qqline(standard_residuals, col = colours[["orange"]], lwd = 2)
  scale <- sqrt(abs(standard_residuals))
  graphics::plot(fitted, scale, pch = 16, col = point_colour,
                 xlab = "Fitted score difference", ylab = "Square root of |std. residual|",
                 main = "Scale-location")
  graphics::lines(stats::lowess(fitted, scale), col = colours[["orange"]], lwd = 2)
  cook <- stats::cooks.distance(fit)
  cutoff <- 4 / stats::nobs(fit)
  graphics::plot(seq_along(cook), cook, type = "h", ylim = c(0, max(cutoff, cook)),
                 col = colours[["blue"]], xlab = "Matched-pair row", ylab = "Cook's distance",
                 main = "Influence by matched pair")
  graphics::abline(h = cutoff, col = colours[["orange"]], lty = 2, lwd = 2)
  graphics::legend("topleft", "4 / number of pairs", col = colours[["orange"]],
                   lty = 2, lwd = 2, bty = "n", cex = 0.81)
}

plot_binomial_diagnostics <- function(fit) {
  colours <- codebench_plot_colours
  graphics::par(mfrow = c(1, 2), cex = 1)
  probability <- stats::fitted(fit)
  pearson <- stats::residuals(fit, type = "pearson")
  response <- stats::model.response(stats::model.frame(fit))
  trials <- rowSums(response)
  plot_residuals_vs_fitted(100 * probability, pearson, "Fitted correct rate (%)",
                           "Pearson residual", "Grouped binomial residuals")
  dispersion <- sum(pearson^2) / stats::df.residual(fit)
  graphics::mtext(sprintf("Pearson statistic / residual df: %.2f", dispersion),
                  side = 1, line = 3.9, cex = 0.73)

  breaks <- unique(stats::quantile(probability, probs = seq(0, 1, 0.1), names = FALSE))
  bins <- if (length(breaks) > 1L) cut(probability, breaks, include.lowest = TRUE) else
    rep.int(1L, length(probability))
  observations <- split(seq_along(probability), bins, drop = TRUE)
  predicted <- vapply(observations, function(i) {
    stats::weighted.mean(probability[i], trials[i])
  }, numeric(1))
  observed <- vapply(observations, function(i) sum(response[i, 1L]) / sum(trials[i]), numeric(1))
  graphics::plot(100 * predicted, 100 * observed, xlim = c(0, 100), ylim = c(0, 100),
                 asp = 1, pch = 19, col = colours[["blue"]], xlab = "Mean fitted correct rate (%)",
                 ylab = "Observed correct rate (%)", main = "In-sample binomial calibration")
  graphics::abline(0, 1, col = colours[["ink"]], lty = 2)
  graphics::mtext(sprintf("%d fitted-probability bins, weighted by question count", length(observations)),
                  side = 1, line = 3.9, cex = 0.73)
}

plot_binomial_probability <- function(curve) {
  colours <- codebench_plot_colours
  curve <- curve[order(curve$share_offset), ]
  x <- 100 * curve$share_offset
  lower <- 100 * curve$lower
  upper <- 100 * curve$upper
  limits <- range(100 * curve$probability, lower, upper, finite = TRUE)
  graphics::plot(x, 100 * curve$probability, ylim = limits, type = "n",
                 xlab = "Last-24h share relative to pair midpoint (percentage points)",
                 ylab = "Predicted correct rate (%)", main = "Adjusted predicted correct rate")
  if (all(is.finite(lower)) && all(is.finite(upper))) {
    graphics::polygon(c(x, rev(x)), c(lower, rev(upper)), col = colours[["band"]], border = NA)
    graphics::legend("topright", "Pointwise 95% confidence interval", fill = colours[["band"]],
                     border = NA, bty = "n", cex = 0.88)
  }
  graphics::lines(x, 100 * curve$probability, col = colours[["blue"]], lwd = 2.5)
}

plot_codebench <- function(data, matched, pairs, linear_fit, binomial_fit,
                           probability_curve, output_dir) {
  stopifnot(nrow(matched) == 2L * nrow(pairs), nrow(pairs) == stats::nobs(linear_fit))
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  codebench_png(file.path(output_dir, "effort_balance.png"),
                function() plot_effort_balance(data, pairs), width = 1760, height = 1150)
  codebench_png(file.path(output_dir, "linear_association.png"),
                function() plot_linear_association(pairs, linear_fit))
  codebench_png(file.path(output_dir, "linear_diagnostics.png"),
                function() plot_linear_diagnostics(linear_fit), width = 1600, height = 1170)
  if (!is.null(binomial_fit)) {
    codebench_png(file.path(output_dir, "binomial_diagnostics.png"),
                  function() plot_binomial_diagnostics(binomial_fit), width = 1600)
    codebench_png(file.path(output_dir, "binomial_probability.png"),
                  function() plot_binomial_probability(probability_curve))
  }
  invisible(output_dir)
}
