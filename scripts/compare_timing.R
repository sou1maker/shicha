# Compare the two observed schedules on a fixed sample, then check the
# comparison against the project's original two matching designs.
source("scripts/match_codebench.R")
source("scripts/fit_codebench.R")
source("scripts/robustness_codebench.R")
source("scripts/plot_codebench.R")

group_summary <- function(data, sample) {
  do.call(rbind, lapply(split(data, data$timing_group), function(group) {
    data.frame(sample = sample, group = group$timing_group[1],
               records = nrow(group), assignments = length(unique(group$assignment_key)),
               mean_score = mean(group$grade), median_bins = median(group$active_bins),
               mean_bins = mean(group$active_bins), median_late_share = median(group$late_share),
               multi_day = sum(group$active_days >= 2), full_marks = sum(group$grade == 10))
  }))
}

# The timing coefficient is the concentrated-minus-dispersed difference.
# Partial out all other regressors to obtain its per-record influence.
timing_model <- function(data, sample, specification, formula) {
  fit <- lm(formula, data, na.action = na.fail, x = TRUE)
  j <- match("concentrated", colnames(fit$x))
  stopifnot(!is.na(j), fit$rank == ncol(fit$x))
  z <- lm.fit(fit$x[, -j, drop = FALSE], fit$x[, j])$residuals
  estimate <- unname(coef(fit)[j])
  stopifnot(isTRUE(all.equal(estimate, sum(z * data$grade) / sum(z^2), tolerance = 1e-8)))
  influence <- matrix(z * residuals(fit) / sum(z^2), ncol = 1L)
  # Each student-assignment intersection contains exactly one record.
  variance <- cluster_meat(influence, data$student_key) +
    cluster_meat(influence, data$assignment_key) - crossprod(influence)
  students <- length(unique(data$student_key))
  assignments <- length(unique(data$assignment_key))
  df <- min(students, assignments) - 1L
  interval <- wald_interval(estimate, drop(variance), df)
  data.frame(sample = sample, model = specification, records = nrow(data),
             assignments = assignments, students = students, df = df, t(interval),
             adjusted_r_squared = summary(fit)$adj.r.squared, aic = AIC(fit),
             row.names = NULL)
}

build_pairs <- function(data, contrast) {
  matched <- complete_codebench_pairs(match_codebench(data, contrast = contrast)$matched)
  pairs <- pair_codebench(matched)
  pairs$effort_ratio <- check_codebench_pairs(matched, pairs, 1.20, .20)
  low <- matched[matched$side == "low", ]
  high <- matched[matched$side == "high", ]
  stopifnot(identical(low$pair_id, high$pair_id), identical(low$pair_id, pairs$pair_id))
  pairs$same_total <- low$total == high$total
  pairs$low_days <- low$active_days
  pairs$both_full <- low$grade == 10 & high$grade == 10
  list(matched = matched, pairs = pairs)
}

# Apply a restriction to an existing set of pairs without reassigning partners.
pair_check <- function(pairs, design, restriction) {
  slope <- design == "continuous"
  fit <- if (slope) lm(grade_gap ~ late_gap_10, pairs) else lm(grade_gap ~ 1, pairs)
  term <- if (slope) "late_gap_10" else "(Intercept)"
  info <- paired_linear_covariance(fit, pairs)
  interval <- paired_linear_term(fit, info, term)
  data.frame(design = design, restriction = restriction, pairs = nrow(pairs),
             assignments = length(unique(pairs$assignment_key)),
             median_effort_ratio = median(pairs$effort_ratio),
             low_one_day = sum(pairs$low_days == 1), unequal_totals = sum(!pairs$same_total),
             higher = sum(pairs$grade_gap > 0), tied = sum(pairs$grade_gap == 0),
             lower_count = sum(pairs$grade_gap < 0), both_full = sum(pairs$both_full),
             mean_gap = mean(pairs$grade_gap),
             estimand = if (slope) "slope_per_10pp" else "mean_gap",
             df = info$df, t(interval), r_squared = if (slope) summary(fit)$r.squared else NA_real_,
             row.names = NULL)
}

plot_comparison <- function(models, checks) {
  m <- models[models$sample == "shared" &
                models$model %in% c("unadjusted", "assignment", "assignment_bins"), ]
  p <- checks[checks$design == "direct" & checks$restriction == "all", ]
  fields <- c("estimate", "lower", "upper")
  rows <- rbind(m[fields], p[fields])
  stopifnot(nrow(m) == 3L, length(unique(m$records)) == 1L, nrow(p) == 1L)
  ink <- "#182F40"
  muted <- "#496477"
  colour <- c("#618199", "#618199", "#12659C", "#017869")
  par(mar = rep(0, 4), family = if (.Platform$OS.type == "windows") "Microsoft YaHei" else "sans")
  plot.new()
  plot.window(c(0, 100), c(0, 100), xaxs = "i", yaxs = "i")
  label <- function(x, y, string, size = 1, col = ink, bold = FALSE, adj = 0) {
    text(x, y, string, adj = c(adj, .5), cex = size, col = col, font = if (bold) 2 else 1)
  }
  label(4, 91, "临近截止集中编辑，作业得分有差别吗？", 1.72, bold = TRUE)
  label(4, 82, "总分按 10 分计，分差取集中组减分散组。横线表示 95% 置信区间。", 1.03, muted)
  label(4, 70, sprintf("同一批 %s 条记录，覆盖 %d 份作业",
                       format(m$records[1], big.mark = ","), m$assignments[1]), 1.09, bold = TRUE)
  label(96, 70, "估计分差及区间（分）", .96, muted, adj = 1)
  ticks <- pretty(range(0, rows$lower, rows$upper), n = 5)
  x <- function(value) 32 + 39 * (value - min(ticks)) / diff(range(ticks))
  segments(x(ticks), 14, x(ticks), 64, col = "#E4EBEF", lwd = 1.4)
  segments(x(0), 14, x(0), 64, col = "#8092A1", lwd = 1.8, lty = 2)
  label(x(ticks), 9, format(ticks, trim = TRUE), .93, muted, adj = .5)
  segments(4, 32, 96, 32, col = "#DAE5EA", lwd = 1.5)
  label(4, 26, "另按作业和编辑量配对", 1.09, bold = TRUE)
  y <- c(59, 49, 39, 17)
  label(4, y, c("直接比较均分", "控制作业差异", "再控制活跃时段数",
                sprintf("集中组与分散组各 %d 条", p$pairs)), 1.04)
  segments(x(rows$lower), y, x(rows$upper), y, col = colour, lwd = 3.5)
  points(x(rows$estimate), y, pch = 16, cex = 1.5, col = colour)
  label(96, y, sprintf("%+.2f   [%+.2f, %+.2f]", rows$estimate, rows$lower, rows$upper),
        1.02, col = colour, bold = TRUE, adj = 1)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Usage: Rscript scripts/compare_timing.R [output-dir]")
output <- if (length(args)) args[1] else "results/codebench_timing"
inputs <- c("2017_1", "2017_2", "2018_1", "2018_2")
data <- do.call(rbind, lapply(paste0("data/codebench_", inputs, ".csv"), read_codebench))
stopifnot(!anyDuplicated(data[c("student_key", "assignment_key")]),
          !anyNA(data[c("grade", "correct", "total")]),
          all(data$correct + data$incorrect + data$blank == data$total))
classified <- subset(data, timing_group != "other")
classified$concentrated <- as.integer(classified$timing_group == "concentrated")
both <- with(classified, ave(concentrated, assignment_key, FUN = function(x) diff(range(x))))
shared <- classified[both == 1, ]
models <- rbind(
  timing_model(classified, "classified", "unadjusted", grade ~ concentrated),
  timing_model(shared, "shared", "unadjusted", grade ~ concentrated),
  timing_model(shared, "shared", "assignment", grade ~ concentrated + assignment_key),
  timing_model(shared, "shared", "assignment_bins", grade ~ concentrated + assignment_key + active_bins),
  timing_model(shared, "shared", "assignment_log", grade ~ concentrated + assignment_key + log(active_bins)),
  timing_model(shared, "shared", "assignment_log_squared",
               grade ~ concentrated + assignment_key + log(active_bins) + I(log(active_bins)^2))
)
direct <- build_pairs(data, "concentrated_dispersed")
g <- direct$pairs
p <- build_pairs(data, "continuous")$pairs
stopifnot(all(g$low_group == "dispersed" & g$high_group == "concentrated"))
groups <- rbind(group_summary(data, "input"), group_summary(shared, "shared"),
                group_summary(direct$matched, "direct"))
checks <- rbind(
  pair_check(g, "direct", "all"),
  pair_check(subset(g, same_total), "direct", "same_question_count"),
  pair_check(subset(g, effort_ratio == 1), "direct", "exact_effort"),
  pair_check(p, "continuous", "all"),
  pair_check(subset(p, same_total), "continuous", "same_question_count"),
  pair_check(subset(p, low_days >= 2), "continuous", "low_multi_day"),
  pair_check(subset(p, low_group == "dispersed"), "continuous", "low_dispersed"),
  pair_check(subset(p, low_group == "dispersed" & high_group == "concentrated"),
             "continuous", "cross_group")
)
# Vary one cutoff by 10 percentage points at a time and rematch from scratch.
cutoffs <- data.frame(concentrated_min = c(.80, .70, .90, .80, .80),
                      dispersed_max = c(.50, .50, .50, .40, .60))
thresholds <- do.call(rbind, lapply(seq_len(nrow(cutoffs)), function(i) {
  spec <- cutoffs[i, ]
  alt <- data
  alt$timing_group <- timing_groups(alt, spec$concentrated_min, spec$dispersed_max)
  changed <- !identical(alt$timing_group, data$timing_group)
  pairs <- if (changed) build_pairs(alt, "concentrated_dispersed")$pairs else g
  stopifnot(all(pairs$low_late_share <= spec$dispersed_max & pairs$low_days >= 2 &
                  pairs$high_late_share >= spec$concentrated_min))
  summary_row <- pair_check(pairs, "direct", "all")
  cbind(spec, summary_row[c("pairs", "assignments", "estimate", "std_error", "lower", "upper")])
}))
dir.create(output, showWarnings = FALSE, recursive = TRUE)
tables <- list(group_summary = groups, score_models = models, paired_checks = checks,
               timing_cutoffs = thresholds)
for (name in names(tables)) {
  write.csv(tables[[name]], file.path(output, paste0(name, ".csv")), row.names = FALSE, na = "")
}
codebench_png(file.path(output, "score_comparison.png"), function() plot_comparison(models, checks),
              width = 1800, height = 960)
print(models, digits = 4, row.names = FALSE)
print(checks, digits = 4, row.names = FALSE)
