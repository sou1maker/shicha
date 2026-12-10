source("scripts/match_codebench.R")
source("scripts/fit_codebench.R")
source("scripts/plot_codebench.R")

score_agreement <- function(data) {
  available <- complete.cases(data[c("grade", "correct", "total")])
  discrepancy <- abs(data$grade[available] - 10 * data$correct[available] / data$total[available])
  c(comparable_records = sum(available), within_0_01 = sum(discrepancy < 0.01),
    max_absolute_difference = max(discrepancy))
}

complete_pairs <- function(matched) {
  complete <- complete.cases(matched[c("grade", "correct", "total")])
  matched[!matched$pair_id %in% matched$pair_id[!complete], , drop = FALSE]
}

check_pairs <- function(matched, pairs, ratio_limit, gap_limit) {
  effort_ratio <- with(pairs, pmax(low_active_bins, high_active_bins) /
                         pmin(low_active_bins, high_active_bins))
  stopifnot(nrow(matched) == 2L * nrow(pairs), !anyDuplicated(pairs$pair_id),
            !anyDuplicated(matched[c("assignment_key", "student_key")]),
            all(effort_ratio <= ratio_limit + 1e-12), all(pairs$late_gap_10 >= 10 * gap_limit - 1e-11))
  effort_ratio
}

csv_md5 <- function(path) {
  normalized <- tempfile(fileext = ".csv")
  on.exit(unlink(normalized))
  connection <- file(normalized, open = "wb")
  tryCatch(writeLines(readLines(path, encoding = "UTF-8"), connection, useBytes = TRUE),
           finally = close(connection))
  unname(tools::md5sum(normalized))
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 2L) stop("Usage: Rscript scripts/analyze_codebench.R [input.csv] [output-dir]")
input <- if (length(args) >= 1L) args[1L] else "data/codebench_2017_2.csv"
output <- if (length(args) >= 2L) args[2L] else "results/codebench_2017_2"

data <- read_codebench(input)
match_result <- match_codebench(data)
matched <- complete_pairs(match_result$matched)
pairs <- pair_codebench(matched)
effort_ratio <- check_pairs(matched, pairs, 1.20, 0.20)
models <- fit_codebench(matched, pairs)
stopifnot(nobs(models$linear) == nrow(pairs),
          nobs(models$binomial) + sum(models$boundary$records) == nrow(matched))

sample_flow <- rbind(match_result$flow, data.frame(
  stage = c("complete_outcome_pairs", "binomial_finite_fit"),
  records = c(nrow(matched), nrow(models$informative)),
  assignments = c(length(unique(matched$assignment_key)), nlevels(models$informative$assignment_key)),
  students = c(length(unique(matched$student_key)), length(unique(models$informative$student_key)))
))
sample_flow$pairs <- c(NA_integer_, NA_integer_, nrow(match_result$matched) / 2L, nrow(pairs),
                       nrow(models$informative) / 2L)

support <- match_result$support
overlap <- c(
  input_concentrated = sum(data$timing_group == "concentrated"),
  input_dispersed = sum(data$timing_group == "dispersed"),
  input_other = sum(data$timing_group == "other"),
  assignments_with_both_groups = sum(support$n_concentrated > 0 & support$n_dispersed > 0),
  assignments_with_range_overlap = sum(!is.na(support$group_overlap_effort_min)),
  assignments_with_eligible_group_pair = sum(support$n_concentrated_dispersed_candidates > 0),
  eligible_group_edges = sum(support$n_concentrated_dispersed_candidates),
  eligible_edges = sum(support$n_candidate_pairs),
  direct_group_pairs = sum(pairs$low_group == "dispersed" & pairs$high_group == "concentrated")
)
balance <- c(
  low_effort_median = median(pairs$low_active_bins), high_effort_median = median(pairs$high_active_bins),
  low_effort_mean = mean(pairs$low_active_bins), high_effort_mean = mean(pairs$high_active_bins),
  effort_ratio_median = median(effort_ratio), effort_ratio_max = max(effort_ratio),
  exact_effort_pairs = sum(effort_ratio == 1),
  paired_effort_min = min(matched$active_bins), paired_effort_max = max(matched$active_bins),
  low_late_share_mean = mean(pairs$low_late_share), high_late_share_mean = mean(pairs$high_late_share),
  share_gap_min_pp = 10 * min(pairs$late_gap_10), share_gap_median_pp = 10 * median(pairs$late_gap_10),
  share_gap_max_pp = 10 * max(pairs$late_gap_10),
  mean_grade_gap = mean(pairs$grade_gap), mean_accuracy_gap_pp = 100 * mean(pairs$accuracy_gap)
)

linear <- models$linear
binomial <- models$binomial
cook <- cooks.distance(linear)
linear_slope_loo <- vapply(seq_len(nrow(pairs)), function(index) {
  unname(coef(lm(grade_gap ~ late_gap_10, data = pairs[-index, ]))["late_gap_10"])
}, numeric(1))
influence <- data.frame(pair_id = pairs$pair_id, cooks_distance = as.numeric(cook),
                        studentized_residual = as.numeric(rstudent(linear)),
                        slope_without_pair = linear_slope_loo)
influence <- influence[order(influence$cooks_distance, decreasing = TRUE), ]
linear_quadratic <- update(linear, . ~ . + I(late_gap_10^2))
binomial_pearson <- sum(residuals(binomial, type = "pearson")^2)
diagnostics <- c(
  matched_question_trials = sum(matched$total), matched_correct_trials = sum(matched$correct),
  matched_all_wrong_records = sum(matched$correct == 0),
  matched_all_correct_records = sum(matched$correct == matched$total),
  linear_r_squared = summary(linear)$r.squared, linear_residual_sd = sigma(linear),
  linear_cook_max = max(cook), linear_cook_above_4_over_n = sum(cook > 4 / nrow(pairs)),
  linear_slope_without_max_cook = influence$slope_without_pair[1L],
  linear_leave_one_pair_out_slope_min = min(linear_slope_loo),
  linear_leave_one_pair_out_slope_max = max(linear_slope_loo),
  linear_aic_quadratic_minus_linear = AIC(linear_quadratic) - AIC(linear),
  binomial_pearson_chisq = binomial_pearson, binomial_residual_df = df.residual(binomial),
  binomial_pearson_dispersion = binomial_pearson / df.residual(binomial),
  binomial_deviance_per_df = deviance(binomial) / df.residual(binomial),
  binomial_boundary_assignments = nrow(models$boundary),
  std_accuracy_midpoint_minus_5pp = models$comparison_probabilities[1L],
  std_accuracy_midpoint_plus_5pp = models$comparison_probabilities[2L]
)

effects <- models$effects
odds <- effects[effects$outcome == "accuracy_log_odds", ]
odds$outcome <- "accuracy_odds_ratio"
odds[c("estimate", "lower", "upper")] <- lapply(odds[c("estimate", "lower", "upper")], exp)
odds$std_error <- NA_real_
effects <- rbind(effects, odds)
effects$per_share_percentage_points <- 10

specifications <- data.frame(ratio = c(1.00, 1.10, 1.20, 1.30, 1.20, 1.20),
                             gap = c(.20, .20, .20, .20, .10, .30))
sensitivity <- do.call(rbind, lapply(seq_len(nrow(specifications)), function(i) {
  spec <- specifications[i, ]
  alternative <- match_codebench(data, spec$ratio, spec$gap)
  cohort <- complete_pairs(alternative$matched)
  cohort_pairs <- pair_codebench(cohort)
  check_pairs(cohort, cohort_pairs, spec$ratio, spec$gap)
  fit <- fit_codebench(cohort, cohort_pairs)
  out <- fit$effects[c(1L, 4L), c("outcome", "estimate", "lower", "upper")]
  data.frame(effort_ratio_max = spec$ratio, late_share_gap_min = spec$gap,
             pairs = nrow(cohort_pairs), assignments = length(unique(cohort$assignment_key)),
             binomial_finite_pairs = nrow(fit$informative) / 2L, out, row.names = NULL)
}))

dir.create(output, recursive = TRUE, showWarnings = FALSE)
tables <- list(sample_flow = sample_flow, assignment_support = support, matched_records = matched,
               pairs = pairs, effects = effects, match_sensitivity = sensitivity,
               binomial_boundary = models$boundary, linear_influence = influence,
               probability_curve = models$probability_curve)
input_agreement <- score_agreement(data)
matched_agreement <- score_agreement(matched)
metrics <- c(overlap, balance, diagnostics,
             setNames(input_agreement, paste0("input_grade_", names(input_agreement))),
             setNames(matched_agreement, paste0("matched_grade_", names(matched_agreement))))
tables$diagnostics <- data.frame(metric = names(metrics), value = unname(metrics))
for (name in names(tables)) {
  write.csv(tables[[name]], file.path(output, paste0(name, ".csv")), row.names = FALSE, na = "")
}
writeLines(c(paste("Input MD5 (LF)", csv_md5(input)), trimws(capture.output(sessionInfo()), "right")),
           file.path(output, "session-info.txt"))
plot_codebench(data, matched, pairs, linear, binomial, models$probability_curve, output)

print(sample_flow, row.names = FALSE)
print(effects, row.names = FALSE, digits = 4L)
cat("Verified pair rules and model row counts. Results written to", output, "\n")
