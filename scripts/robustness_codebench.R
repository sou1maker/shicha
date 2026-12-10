paired_linear_covariance <- function(fit, pairs) {
  design <- model.matrix(fit)
  if (nrow(design) != nrow(pairs) || fit$rank != ncol(design)) {
    stop("The linear design must include every pair and have full column rank.")
  }
  score <- design * residuals(fit)
  bread <- solve(crossprod(design))
  meat <- crossed_pair_meat(score, pairs)
  clusters <- c(length(unique(c(pairs$low_student, pairs$high_student))),
                length(unique(pairs$assignment_key)))
  list(covariance = bread %*% meat %*% bread, df = min(clusters) - 1L)
}

paired_linear_term <- function(fit, inference, term) {
  wald_interval(unname(coef(fit)[term]), inference$covariance[term, term], inference$df)
}

paired_linear_curve <- function(fit, inference, gap, center, label) {
  new_data <- data.frame(late_gap_10 = gap, centered_gap_10 = gap - center)
  design <- model.matrix(delete.response(terms(fit)), new_data)
  prediction <- drop(design %*% coef(fit))
  variance <- rowSums((design %*% inference$covariance) * design)
  valid <- is.finite(variance) & variance > 0
  margin <- rep(NA_real_, length(gap))
  margin[valid] <- qt(0.975, inference$df) * sqrt(variance[valid])
  data.frame(model = label, late_gap_pp = 10 * gap, predicted_grade_gap = prediction,
             lower = prediction - margin, upper = prediction + margin,
             interval_available = valid)
}

leave_one_assignment_out <- function(matched, pairs) {
  holdouts <- sort(unique(pairs$assignment_key), method = "radix")
  do.call(rbind, lapply(holdouts, function(held_out) {
    kept <- pairs[pairs$assignment_key != held_out, , drop = FALSE]
    kept_records <- matched[matched$assignment_key != held_out, , drop = FALSE]
    outcomes <- c("grade_points", "accuracy_percentage_points")
    warnings <- character()
    fit <- tryCatch(withCallingHandlers(fit_codebench(kept_records, kept), warning = function(warning) {
      warnings <<- c(warnings, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }), error = identity)
    if (inherits(fit, "error")) {
      # The OLS result can still be available if the grouped binomial refit failed.
      linear_result <- tryCatch({
        linear <- lm(grade_gap ~ late_gap_10, data = kept, na.action = na.fail)
        linear_info <- paired_linear_covariance(linear, kept)
        if (linear_info$df < 1L) stop("Too few clusters after leaving out this assignment.")
        paired_linear_term(linear, linear_info, "late_gap_10")
      }, error = identity)
      unavailable <- setNames(rep(NA_real_, 5L), c("estimate", "std_error", "lower", "upper", "p_value"))
      linear_available <- !inherits(linear_result, "error")
      intervals <- rbind(if (linear_available) linear_result else unavailable, unavailable)
      status <- c(if (linear_available) "ok" else "unavailable", "unavailable")
      reason <- c(if (linear_available) "" else conditionMessage(linear_result),
                  paste(c(unique(warnings), conditionMessage(fit)), collapse = " | "))
    } else {
      effects <- fit$effects[fit$effects$outcome %in% outcomes &
                               fit$effects$variance == "student_and_assignment", ]
      intervals <- effects[match(outcomes, effects$outcome),
                           c("estimate", "std_error", "lower", "upper", "p_value")]
      status <- if (length(warnings)) "warning" else "ok"
      reason <- paste(unique(warnings), collapse = " | ")
    }
    data.frame(omitted_assignment = held_out, omitted_pairs = nrow(pairs) - nrow(kept),
               retained_pairs = nrow(kept), outcome = outcomes, intervals,
               status = status, reason = reason, row.names = NULL)
  }))
}

codebench_robustness <- function(matched, pairs, models) {
  baseline <- models$linear
  baseline_info <- paired_linear_covariance(baseline, pairs)

  # One unit is a 1.10-fold high/low effort ratio. Positive means greater effort
  # on the high-concentration side and negative means greater effort on the low side.
  pairs$log_effort_gap_10 <- with(pairs, log(high_active_bins / low_active_bins) / log(1.10))
  adjusted <- lm(grade_gap ~ late_gap_10 + log_effort_gap_10, data = pairs, na.action = na.fail)
  adjusted_info <- paired_linear_covariance(adjusted, pairs)
  predictor_correlation <- cor(pairs$late_gap_10, pairs$log_effort_gap_10)
  adjusted_vif <- 1 / (1 - predictor_correlation^2)
  intervals <- rbind(paired_linear_term(baseline, baseline_info, "late_gap_10"),
                     paired_linear_term(adjusted, adjusted_info, "late_gap_10"),
                     paired_linear_term(adjusted, adjusted_info, "log_effort_gap_10"))
  effort_adjustment <- data.frame(
    model = c("simple", "effort_adjusted", "effort_adjusted"),
    term = c("late_gap_10", "late_gap_10", "log_effort_gap_10"),
    pairs = nrow(pairs), interval_df = baseline_info$df,
    predictor_correlation = c(NA_real_, rep(predictor_correlation, 2L)),
    vif = c(1, rep(adjusted_vif, 2L)), intervals, row.names = NULL
  )

  # Centering preserves the quadratic fit and makes the linear term local to
  # the observed mean late-share contrast rather than extrapolating to zero.
  center <- mean(pairs$late_gap_10)
  pairs$centered_gap_10 <- pairs$late_gap_10 - center
  quadratic <- lm(grade_gap ~ centered_gap_10 + I(centered_gap_10^2),
                  data = pairs, na.action = na.fail)
  quadratic_info <- paired_linear_covariance(quadratic, pairs)
  curvature <- paired_linear_term(quadratic, quadratic_info, "I(centered_gap_10^2)")
  fit_summary <- function(fit) {
    fit_stats <- summary(fit)
    c(r_squared = fit_stats$r.squared, adjusted_r_squared = fit_stats$adj.r.squared,
      residual_sd = fit_stats$sigma, aic = AIC(fit))
  }
  quadratic_comparison <- data.frame(
    model = c("simple", "quadratic"), rbind(fit_summary(baseline), fit_summary(quadratic)),
    curvature = c(NA_real_, curvature["estimate"]),
    curvature_lower = c(NA_real_, curvature["lower"]),
    curvature_upper = c(NA_real_, curvature["upper"]),
    curvature_p_value = c(NA_real_, curvature["p_value"]),
    curvature_interval_df = c(NA_real_, quadratic_info$df), row.names = NULL
  )

  gap_grid <- seq(min(pairs$late_gap_10), max(pairs$late_gap_10), length.out = 101L)
  linear_curves <- rbind(paired_linear_curve(baseline, baseline_info, gap_grid, center, "simple"),
                         paired_linear_curve(quadratic, quadratic_info, gap_grid, center, "quadratic"))

  list(effort_adjustment = effort_adjustment, quadratic_comparison = quadratic_comparison,
       linear_curves = linear_curves, leave_one_assignment_out = leave_one_assignment_out(matched, pairs))
}
