pair_codebench <- function(matched) {
  low <- matched[matched$side == "low", ]
  high <- matched[matched$side == "high", ]
  high <- high[match(low$pair_id, high$pair_id), ]
  stopifnot(nrow(high) == nrow(low), identical(low$pair_id, high$pair_id),
            identical(low$assignment_key, high$assignment_key),
            all(high$late_share > low$late_share), all(low$student_key != high$student_key))
  data.frame(
    pair_id = low$pair_id, assignment_key = low$assignment_key,
    low_student = low$student_key, high_student = high$student_key,
    low_group = low$timing_group, high_group = high$timing_group,
    low_active_bins = low$active_bins, high_active_bins = high$active_bins,
    low_late_share = low$late_share, high_late_share = high$late_share,
    late_gap_10 = (high$late_share - low$late_share) / 0.10,
    grade_gap = high$grade - low$grade,
    accuracy_gap = high$correct / high$total - low$correct / low$total
  )
}

check_codebench_pairs <- function(matched, pairs, ratio_limit, gap_limit) {
  effort_ratio <- with(pairs, pmax(low_active_bins, high_active_bins) /
                         pmin(low_active_bins, high_active_bins))
  stopifnot(nrow(matched) == 2L * nrow(pairs), !anyDuplicated(pairs$pair_id),
            !anyDuplicated(matched[c("assignment_key", "student_key")]),
            all(effort_ratio <= ratio_limit + 1e-12), all(pairs$late_gap_10 >= 10 * gap_limit - 1e-11))
  effort_ratio
}

cluster_meat <- function(score, key) {
  crossprod(rowsum(score, key, reorder = FALSE))
}

dyadic_meat <- function(score, pairs, by_assignment = FALSE) {
  left <- pairs$low_student
  right <- pairs$high_student
  dyad <- paste(pmin(left, right), pmax(left, right), sep = "|")
  if (by_assignment) {
    left <- paste(left, pairs$assignment_key, sep = "|")
    right <- paste(right, pairs$assignment_key, sep = "|")
    dyad <- paste(dyad, pairs$assignment_key, sep = "|")
  }
  # A score cross-product is counted twice when the two pairs share both students.
  cluster_meat(rbind(score, score), c(left, right)) - cluster_meat(score, dyad)
}

crossed_pair_meat <- function(score, pairs, student_meat = dyadic_meat(score, pairs)) {
  student_meat + cluster_meat(score, pairs$assignment_key) -
    dyadic_meat(score, pairs, by_assignment = TRUE)
}

wald_interval <- function(estimate, variance, df) {
  if (!is.finite(variance) || variance <= 0) {
    stop("Non-positive clustered variance for a reported contrast.")
  }
  se <- sqrt(variance)
  margin <- qt(0.975, df) * se
  c(estimate = unname(estimate), std_error = se, lower = estimate - margin,
    upper = estimate + margin, p_value = 2 * pt(-abs(estimate / se), df))
}

fit_codebench <- function(matched, pairs) {
  if (nrow(pairs) < 4L || length(unique(pairs$late_gap_10)) < 2L ||
      length(unique(pairs$assignment_key)) < 2L) {
    stop("Too few pairs, assignments, or distinct exposure contrasts to fit both models.")
  }
  pair_midpoint <- (pairs$high_late_share + pairs$low_late_share) / 2
  matched$pair_mean_10 <- pair_midpoint[match(matched$pair_id, pairs$pair_id)] / 0.10
  matched$within_late_10 <- matched$late_share / 0.10 - matched$pair_mean_10
  student_clusters <- length(unique(matched$student_key))
  assignment_clusters <- length(unique(matched$assignment_key))
  linear_df <- min(student_clusters, assignment_clusters) - 1L

  linear <- lm(grade_gap ~ late_gap_10, data = pairs, na.action = na.fail)
  linear_design <- model.matrix(linear)
  linear_scores <- linear_design * residuals(linear)
  linear_bread <- solve(crossprod(linear_design))
  student_meat <- dyadic_meat(linear_scores, pairs)
  crossed_meat <- crossed_pair_meat(linear_scores, pairs, student_meat)
  linear_gradient <- linear_bread[, "late_gap_10"]
  linear_variance <- function(meat) drop(crossprod(linear_gradient, meat %*% linear_gradient))
  linear_slope <- unname(coef(linear)["late_gap_10"])
  linear_student <- wald_interval(linear_slope, linear_variance(student_meat), student_clusters - 1L)
  linear_crossed <- wald_interval(linear_slope, linear_variance(crossed_meat), linear_df)

  strata <- aggregate(cbind(correct, total) ~ assignment_key, data = matched, sum)
  boundary <- strata[strata$correct == 0 | strata$correct == strata$total, ]
  boundary$limit_probability <- boundary$correct / boundary$total
  boundary$records <- as.integer(table(matched$assignment_key)[boundary$assignment_key])
  # A homogeneous assignment's intercept goes to infinity in the full fixed-effect likelihood.
  # Its profiled likelihood is constant in the slopes, so fit the finite part explicitly.
  informative <- matched[!matched$assignment_key %in% boundary$assignment_key, ]
  informative$assignment_key <- factor(informative$assignment_key)
  binomial_df <- min(length(unique(informative$student_key)), nlevels(informative$assignment_key)) - 1L
  if (binomial_df < 1L) stop("Too few informative assignments for grouped binomial inference.")
  binomial <- glm(cbind(correct, total - correct) ~ within_late_10 + pair_mean_10 + assignment_key,
                  family = binomial(), data = informative, na.action = na.fail,
                  control = glm.control(maxit = 100L, epsilon = 1e-10))
  if (!binomial$converged || anyNA(coef(binomial))) {
    stop("The matched grouped binomial model did not give an identified, converged fit.")
  }
  binomial_design <- model.matrix(binomial)
  binomial_scores <- binomial_design * (informative$correct - informative$total * fitted(binomial))
  # Student-by-assignment is the observation key. Assignment clusters also contain entire pairs.
  binomial_meat <- cluster_meat(binomial_scores, informative$student_key) +
    cluster_meat(binomial_scores, informative$assignment_key) - crossprod(binomial_scores)
  binomial_bread <- vcov(binomial)
  binomial_variance <- function(gradient) {
    influence <- binomial_bread %*% gradient
    drop(crossprod(influence, binomial_meat %*% influence))
  }
  binomial_slope <- unname(coef(binomial)["within_late_10"])
  log_odds <- wald_interval(binomial_slope,
                            binomial_variance(colnames(binomial_design) == "within_late_10"),
                            binomial_df)

  # Every plotted comparison lies between both students' observed shares in every retained pair.
  midpoint_design <- binomial_design[!duplicated(informative$pair_id), , drop = FALSE]
  boundary_pairs <- match(pairs$assignment_key, boundary$assignment_key)
  boundary_probability_sum <- sum(boundary$limit_probability[boundary_pairs], na.rm = TRUE)
  probability_at <- function(offset) {
    design <- midpoint_design
    design[, "within_late_10"] <- offset
    probability <- plogis(drop(design %*% coef(binomial)))
    list(estimate = (sum(probability) + boundary_probability_sum) / nrow(pairs),
         gradient = colSums(design * probability * (1 - probability)) / nrow(pairs))
  }
  lower <- probability_at(-0.5)
  upper <- probability_at(0.5)
  risk_difference <- wald_interval(100 * (upper$estimate - lower$estimate),
                                     binomial_variance(100 * (upper$gradient - lower$gradient)),
                                     binomial_df)
  curve_limit <- min(1, min(pairs$late_gap_10) / 2)
  offsets <- seq(-curve_limit, curve_limit, length.out = 41L)
  probability_curve <- do.call(rbind, lapply(offsets, function(offset) {
    pred <- probability_at(offset)
    interval <- wald_interval(pred$estimate, binomial_variance(pred$gradient), binomial_df)
    data.frame(share_offset = offset * 0.10, probability = pred$estimate,
               lower = max(0, interval["lower"]), upper = min(1, interval["upper"]), row.names = NULL)
  }))

  effects <- rbind(linear_crossed, linear_student, log_odds, risk_difference)
  effects <- data.frame(
    outcome = c("grade_points", "grade_points", "accuracy_log_odds", "accuracy_percentage_points"),
    variance = c("student_and_assignment", "student", "student_and_assignment", "student_and_assignment"),
    df = c(linear_df, student_clusters - 1L, binomial_df, binomial_df), effects,
    row.names = NULL
  )
  list(linear = linear, binomial = binomial, effects = effects, probability_curve = probability_curve,
       boundary = boundary, informative = informative,
       comparison_probabilities = c(lower$estimate, upper$estimate))
}
