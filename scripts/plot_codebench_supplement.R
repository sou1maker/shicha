plot_codebench_intervals <- function(rows, axis_label, main, labels, highlight, reference = NULL) {
  colours <- codebench_plot_colours
  y <- rev(seq_len(nrow(rows)))
  limits <- range(0, rows$lower, rows$upper, reference, finite = TRUE)
  point_colour <- ifelse(highlight, colours[["orange"]], colours[["blue"]])
  plot(rows$estimate, y, type = "n", yaxt = "n", ylim = c(.5, max(y) + .5), xlim = limits,
       xlab = axis_label, ylab = "", main = main)
  axis(2, at = y, labels = labels, las = 1, tick = FALSE, cex.axis = if (nrow(rows) > 15) .58 else .83)
  abline(v = 0, lty = 2, col = colours[["ink"]])
  if (!is.null(reference)) abline(v = reference, lwd = 1.5, col = colours[["orange"]])
  segments(rows$lower, y, rows$upper, y, col = point_colour, lwd = 2)
  points(rows$estimate, y, pch = 19, col = point_colour)
}

plot_semester_effects <- function(effects, direct = FALSE) {
  par(mfrow = c(1, 2), mar = c(5.3, 8.6, 3.0, 1.3))
  grade <- effects[effects$outcome == "grade_points", ]
  accuracy <- effects[effects$outcome == "accuracy_percentage_points", ]
  grade_contrast <- if (direct) "Concentrated minus dispersed" else "Per 10 percentage points greater within-pair share gap"
  accuracy_contrast <- if (direct) "Concentrated minus dispersed" else "10-percentage-point contrast around the pair midpoint"
  colour_term <- if ("All semesters" %in% grade$semester) "All semesters" else "2017-2"
  label <- function(rows, fit = FALSE) {
    semester <- ifelse(rows$semester == "All semesters", "Pooled", rows$semester)
    if (fit) paste0(semester, "  |  ", rows$fit_pairs, " fit pairs") else
      paste0(semester, "  |  ", rows$pairs, " pairs")
  }
  plot_codebench_intervals(grade, "Score difference (points)",
                           if (direct) "Mean paired total score difference" else "Paired linear regression slope",
                           label(grade), grade$semester == colour_term)
  mtext(grade_contrast, 1, line = 3.8, cex = .78)
  plot_codebench_intervals(accuracy, "Correct-rate difference (percentage points)",
                           if (direct) "Mean paired correct-rate difference" else "Grouped binomial correct-rate difference",
                           label(accuracy, fit = !direct), accuracy$semester == colour_term)
  mtext(accuracy_contrast, 1, line = 3.8, cex = .78)
}

plot_coverage_alignment <- function(coverage, alignment, data_by_semester) {
  colours <- codebench_plot_colours
  par(mfrow = c(1, 2), mar = c(5.2, 5.0, 3.1, 1.4))
  shares <- with(coverage, rbind(`In matched sample` = matched_records / input_records,
                                 `Eligible counterpart, outside analysis` =
                                   (supported_records - matched_records) / input_records,
                                 `No eligible counterpart` = 1 - supported_records / input_records))
  midpoints <- barplot(100 * shares, col = colours[c("blue", "band", "grid")], border = NA,
                      names.arg = coverage$semester, ylim = c(0, 119),
                      ylab = "Share of input records (%)", main = "Who enters the continuous comparison?")
  text(midpoints, 100 * shares[1, ] / 2, paste0(round(100 * shares[1, ]), "%"),
       col = "white", cex = .88)
  legend("top", rownames(shares), fill = colours[c("blue", "band", "grid")], ncol = 2,
         border = NA, bty = "n", cex = .76)
  mtext("Matching requires a comparable counterpart in the same assignment", 1, line = 3, cex = .74)

  data <- do.call(rbind, unname(data_by_semester))
  sample <- data[complete.cases(data[c("grade", "correct", "total")]), ]
  question_score <- 10 * sample$correct / sample$total
  discordant <- abs(sample$grade - question_score) >= .01
  plot(question_score, sample$grade, type = "n", xlim = c(0, 10), ylim = c(0, 10),
       xlab = "Correct proportion multiplied by 10", ylab = "Recorded assignment score (0–10)",
       main = "Do score and correct rate measure the same thing?")
  abline(0, 1, lty = 2, col = colours[["ink"]])
  points(question_score[!discordant], sample$grade[!discordant], pch = 16, cex = .55,
         col = adjustcolor(colours[["blue"]], alpha.f = .18))
  points(question_score[discordant], sample$grade[discordant], pch = 16, cex = .58,
         col = adjustcolor(colours[["orange"]], alpha.f = .45))
  legend("topleft", c("Difference under 0.01 point", "Difference of 0.01 point or more"),
         pch = 16, col = colours[c("blue", "orange")], bty = "n", cex = .77)
  matched <- alignment[alignment$sample == "matched", ]
  mtext(sprintf("Inputs with both outcomes plotted. Matched agreement: %s of %s",
                sum(matched$within_0_01), sum(matched$comparable_records)), 1, line = 3.8, cex = .77)
}

plot_linear_specification <- function(pairs, curves) {
  colours <- codebench_plot_colours
  simple <- curves[curves$model == "simple", ]
  quadratic <- curves[curves$model == "quadratic", ]
  plot(10 * pairs$late_gap_10, pairs$grade_gap, type = "n",
       main = "Linear and quadratic fits in 2017-2",
       xlab = "Matched last-24h share gap (percentage points)", ylab = "Paired total score difference (points)")
  if (nrow(simple) && all(simple$interval_available)) {
    polygon(c(simple$late_gap_pp, rev(simple$late_gap_pp)), c(simple$lower, rev(simple$upper)),
            col = colours[["band"]], border = NA)
  }
  abline(h = 0, lty = 2, col = colours[["grid"]])
  points(10 * pairs$late_gap_10, pairs$grade_gap, pch = 16,
         col = adjustcolor(colours[["blue"]], alpha.f = .30))
  lines(simple$late_gap_pp, simple$predicted_grade_gap, col = colours[["blue"]], lwd = 2.7)
  lines(quadratic$late_gap_pp, quadratic$predicted_grade_gap, col = colours[["orange"]], lwd = 2.7, lty = 2)
  legend("topright", c("Linear fit with pointwise 95% band", "Quadratic fit"),
         col = colours[c("blue", "orange")], lwd = 2.7, lty = c(1, 2), bty = "n", cex = .85)
}

plot_assignment_holdout <- function(holdout, effects) {
  par(mfrow = c(1, 2), mar = c(5.4, 6.2, 3.1, 1.3))
  panels <- c(grade_points = "Paired linear slope (points)",
               accuracy_percentage_points = "Expected correct-rate difference (pp)")
  for (outcome in names(panels)) {
    rows <- holdout[holdout$outcome == outcome & is.finite(holdout$estimate), ]
    full <- effects$estimate[effects$outcome == outcome & effects$variance == "student_and_assignment"]
    label <- sub("^[^/]+/", "", rows$omitted_assignment)
    plot_codebench_intervals(rows, panels[[outcome]], "Leave one assignment out", label,
                             rep(FALSE, nrow(rows)), full)
    mtext(sprintf("Orange line: all %d assignments in the 2017-2 match", length(unique(holdout$omitted_assignment))),
          1, line = 3.8, cex = .76)
  }
}

plot_codebench_supplement <- function(coverage, replication, direct_group, alignment, data_by_semester,
                                     primary, robustness, output) {
  codebench_png(file.path(output, "semester_replication.png"),
                function() plot_semester_effects(replication), width = 1840, height = 840)
  codebench_png(file.path(output, "concentrated_dispersed.png"),
                function() plot_semester_effects(direct_group, direct = TRUE), width = 1840, height = 840)
  codebench_png(file.path(output, "coverage_and_alignment.png"),
                function() plot_coverage_alignment(coverage, alignment, data_by_semester), width = 1800)
  codebench_png(file.path(output, "linear_specification.png"),
                function() plot_linear_specification(primary$pairs, robustness$linear_curves))
  codebench_png(file.path(output, "assignment_holdout.png"),
                function() plot_assignment_holdout(robustness$leave_one_assignment_out, primary$models$effects),
                width = 1700, height = 1190)
}
