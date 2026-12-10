source("scripts/match_codebench.R")
source("scripts/fit_codebench.R")
source("scripts/plot_codebench.R")
source("scripts/robustness_codebench.R")
source("scripts/plot_codebench_supplement.R")

summarize_pair_differences <- function(pairs, semester, design, by_class = FALSE) {
  differences <- cbind(grade_points = pairs$grade_gap,
                       accuracy_percentage_points = 100 * pairs$accuracy_gap)
  means <- colMeans(differences)
  centered <- sweep(differences, 2L, means)
  students <- length(unique(c(pairs$low_student, pairs$high_student)))
  assignments <- length(unique(pairs$assignment_key))
  classrooms <- sub("/[^/]+$", "", pairs$assignment_key)
  if (by_class) {
    meat <- cluster_meat(centered, classrooms)
    df <- length(unique(classrooms)) - 1L
  } else {
    meat <- crossed_pair_meat(centered, pairs)
    df <- min(students, assignments) - 1L
  }
  variance <- diag(meat) / nrow(pairs)^2
  intervals <- t(vapply(names(means), function(outcome) {
    wald_interval(means[[outcome]], variance[[outcome]], df)
  }, numeric(5)))
  tolerance <- 1e-10
  data.frame(semester = semester, design = design, outcome = names(means),
             pairs = nrow(pairs), assignments = assignments, students = students,
             classrooms = length(unique(classrooms)),
             variance = if (by_class) "class" else "student_and_assignment",
             higher = colSums(differences > tolerance), equal = colSums(abs(differences) <= tolerance),
             lower_count = colSums(differences < -tolerance), df = df, intervals, row.names = NULL)
}

codebench_report_effects <- function(models, semester, pair_count) {
  effects <- models$effects
  selected <- effects$variance == "student_and_assignment" &
    effects$outcome %in% c("grade_points", "accuracy_percentage_points")
  effects <- effects[selected, ]
  effects$fit_pairs <- ifelse(effects$outcome == "grade_points", pair_count, nrow(models$informative) / 2L)
  data.frame(semester = semester, pairs = pair_count, effects, row.names = NULL)
}

compare_semester_slopes <- function(fits) {
  effects <- do.call(rbind, unname(lapply(fits, function(result) result$models$effects)))
  outcomes <- c("grade_points", "accuracy_log_odds")
  do.call(rbind, lapply(outcomes, function(outcome) {
    terms <- effects[effects$outcome == outcome & effects$variance == "student_and_assignment", ]
    # Semester keys are distinct. This is a Wald test of equality of the
    # semester-specific coefficients in a fully interacted specification.
    contrast <- cbind(-1, diag(nrow(terms) - 1L))
    diff <- contrast %*% terms$estimate
    covariance <- contrast %*% diag(terms$std_error^2) %*% t(contrast)
    statistic <- drop(crossprod(diff, solve(covariance, diff)))
    df <- nrow(contrast)
    data.frame(outcome = outcome, semesters = nrow(terms), statistic = statistic, df = df,
               p_value = pchisq(statistic, df, lower.tail = FALSE))
  }))
}

analyze_semester <- function(data) {
  semester <- unique(data$semester)
  stopifnot(length(semester) == 1L)

  match_result <- match_codebench(data)
  matched <- complete_codebench_pairs(match_result$matched)
  pairs <- pair_codebench(matched)
  effort_ratio <- check_codebench_pairs(matched, pairs, 1.20, .20)
  models <- fit_codebench(matched, pairs)
  stopifnot(nobs(models$linear) == nrow(pairs),
            nobs(models$binomial) + sum(models$boundary$records) == nrow(matched))
  # Start a separate match so that candidates from the same group cannot use up cross-group records.
  group_match <- match_codebench(data, contrast = "concentrated_dispersed")
  group_matched <- complete_codebench_pairs(group_match$matched)
  group_pairs <- pair_codebench(group_matched)
  check_codebench_pairs(group_matched, group_pairs, 1.20, .20)
  stopifnot(all(group_pairs$low_group == "dispersed" & group_pairs$high_group == "concentrated"))

  coverage <- data.frame(
    semester = semester, input_records = nrow(data), input_assignments = length(unique(data$assignment_key)),
    input_students = length(unique(data$student_key)),
    supported_records = match_result$flow$records[match_result$flow$stage == "supported"],
    matched_before_outcomes = nrow(match_result$matched), matched_records = nrow(matched),
    pairs = nrow(pairs), assignments = length(unique(pairs$assignment_key)),
    students = length(unique(matched$student_key)), questions = sum(matched$total),
    binomial_finite_pairs = nrow(models$informative) / 2L, binomial_boundary = nrow(models$boundary),
    pearson_dispersion = sum(residuals(models$binomial, type = "pearson")^2) / df.residual(models$binomial),
    median_effort_ratio = median(effort_ratio), median_late_gap_pp = 10 * median(pairs$late_gap_10),
    direct_group_pairs = nrow(group_pairs)
  )
  list(coverage = coverage, matched = matched, pairs = pairs, models = models,
       model_effects = codebench_report_effects(models, semester, nrow(pairs)),
       group_pairs = data.frame(semester = semester, group_pairs),
       direct_group = summarize_pair_differences(group_pairs, semester, "concentrated_dispersed"),
       observed_pairs = summarize_pair_differences(pairs, semester, "continuous"))
}

grade_alignment <- function(data, sample) {
  complete <- complete.cases(data[c("grade", "correct", "total")])
  discrepancy <- abs(data$grade[complete] - 10 * data$correct[complete] / data$total[complete])
  data.frame(semester = unique(data$semester), sample = sample, comparable_records = sum(complete),
             within_0_01 = sum(discrepancy < .01), agreement = mean(discrepancy < .01),
             max_absolute_difference = max(discrepancy))
}

args <- commandArgs(trailingOnly = TRUE)
output <- if (length(args) >= 1L) args[1L] else "results/codebench_supplement"
inputs <- if (length(args) >= 2L) args[-1L] else c("data/codebench_2017_1.csv", "data/codebench_2017_2.csv",
                                                  "data/codebench_2018_1.csv", "data/codebench_2018_2.csv")
data_by_semester <- lapply(inputs, read_codebench)
semesters <- vapply(data_by_semester, function(data) unique(data$semester), character(1))
stopifnot(!anyDuplicated(semesters), "2017-2" %in% semesters)
names(data_by_semester) <- semesters
data_by_semester <- data_by_semester[order(semesters)]
by_semester <- lapply(data_by_semester, analyze_semester)
collect <- function(field) do.call(rbind, unname(lapply(by_semester, `[[`, field)))

coverage <- collect("coverage")
replication <- collect("model_effects")
observed_pairs <- collect("observed_pairs")
group_pairs <- collect("group_pairs")
direct_group <- collect("direct_group")
class_clusters <- do.call(rbind, unname(lapply(by_semester, function(result) {
  summarize_pair_differences(result$group_pairs, result$coverage$semester, "concentrated_dispersed", by_class = TRUE)
})))
if (length(semesters) > 1L) {
  all_matched <- collect("matched")
  all_matched$pair_id <- paste(all_matched$semester, all_matched$pair_id, sep = "/")
  all_pairs <- pair_codebench(all_matched)
  check_codebench_pairs(all_matched, all_pairs, 1.20, .20)
  stopifnot(nrow(all_pairs) == sum(coverage$pairs))
  pooled_models <- fit_codebench(all_matched, all_pairs)
  replication <- rbind(replication, codebench_report_effects(pooled_models, "All semesters", nrow(all_pairs)))
  observed_pairs <- rbind(observed_pairs, summarize_pair_differences(all_pairs, "All semesters", "continuous"))
  direct_group <- rbind(direct_group, summarize_pair_differences(group_pairs, "All semesters",
                                                               "concentrated_dispersed"))
  class_clusters <- rbind(class_clusters, summarize_pair_differences(group_pairs, "All semesters",
                                                                     "concentrated_dispersed", by_class = TRUE))
}
alignment <- rbind(
  do.call(rbind, unname(lapply(data_by_semester, grade_alignment, sample = "input"))),
  do.call(rbind, unname(lapply(by_semester, function(result) grade_alignment(result$matched, "matched"))))
)
primary <- by_semester[["2017-2"]]
robustness <- codebench_robustness(primary$matched, primary$pairs, primary$models)

dir.create(output, recursive = TRUE, showWarnings = FALSE)
tables <- c(list(semester_coverage = coverage, model_replication = replication,
                 timing_group_comparison = direct_group, timing_group_class_sensitivity = class_clusters,
                 timing_group_pairs = group_pairs,
                 observed_pair_comparison = observed_pairs, grade_alignment = alignment), robustness)
if (length(semesters) > 1L) tables$semester_slope_comparison <- compare_semester_slopes(by_semester)
for (name in names(tables)) {
  write.csv(tables[[name]], file.path(output, paste0(name, ".csv")), row.names = FALSE, na = "")
}
plot_codebench_supplement(coverage, replication, direct_group, alignment, data_by_semester,
                          primary, robustness, output)
print(coverage, row.names = FALSE)
print(replication, row.names = FALSE, digits = 4L)
print(direct_group, row.names = FALSE, digits = 4L)
cat("Verified continuous and group pair definitions for", length(semesters), "semester(s).\n")
