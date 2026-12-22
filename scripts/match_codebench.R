timing_groups <- function(data, concentrated_min = .80, dispersed_max = .50) {
  with(data, ifelse(late_share >= concentrated_min, "concentrated",
                    ifelse(late_share <= dispersed_max & active_days >= 2, "dispersed", "other")))
}

read_codebench <- function(path) {
  key_fields <- c("semester", "class_id", "assignment_id", "student_id")
  count_fields <- c("active_bins", "late_bins", "active_days", "correct", "total")
  numeric_fields <- c(count_fields, "late_share", "grade")
  data <- read.csv(path, colClasses = c(
    setNames(rep("character", length(key_fields)), key_fields),
    setNames(rep("numeric", length(numeric_fields)), numeric_fields)
  ), na.strings = c("", "NA"), fileEncoding = "UTF-8")
  required <- c(key_fields, numeric_fields)
  if (!nrow(data) || !all(required %in% names(data))) {
    stop("Expected a nonempty CodeBench CSV with the documented analysis columns.", call. = FALSE)
  }
  valid_keys <- vapply(data[key_fields], function(column) {
    all(!is.na(column) & nzchar(column) & !grepl("/", column, fixed = TRUE))
  }, logical(1))
  if (!all(valid_keys) || anyDuplicated(data[key_fields])) {
    stop("Student-assignment keys must be present, unique and contain no '/'.", call. = FALSE)
  }

  count_value <- function(x) all(is.na(x) | (is.finite(x) & x == floor(x) & x >= 0))
  if (!all(vapply(data[count_fields], count_value, logical(1))) ||
      anyNA(data[c("active_bins", "late_bins", "active_days", "late_share")]) ||
      any(data$active_bins < 2 | data$late_bins > data$active_bins |
          data$active_days < 1 | data$active_days > data$active_bins) ||
      any(!is.finite(data$late_share) | data$late_share < 0 | data$late_share > 1 |
          abs(data$late_share - data$late_bins / data$active_bins) > 1e-10)) {
    stop("Invalid counts or ratios in the CodeBench CSV.", call. = FALSE)
  }
  if (any(data$grade < 0 | data$grade > 10, na.rm = TRUE) ||
      any(data$total < 1, na.rm = TRUE) || any(data$correct > data$total, na.rm = TRUE)) {
    stop("Invalid grade or question counts in the CodeBench CSV.", call. = FALSE)
  }

  data$assignment_key <- with(data, paste(semester, class_id, assignment_id, sep = "/"))
  data$student_key <- with(data, paste(semester, class_id, student_id, sep = "/"))
  data$timing_group <- timing_groups(data)
  data
}

assignment_candidates <- function(data, rows, effort_ratio, min_share_gap, contrast) {
  # Order by the exposure first so every candidate points from low to high.
  rows <- rows[order(data$late_share[rows], data$student_key[rows], method = "radix")]
  if (length(rows) < 2L) {
    return(data.frame(low = integer(), high = integer(), ratio = double(), gap = double()))
  }
  indices <- combn(rows, 2L)
  low <- indices[1L, ]
  high <- indices[2L, ]
  low_effort <- data$active_bins[low]
  high_effort <- data$active_bins[high]
  ratio <- pmax(low_effort, high_effort) / pmin(low_effort, high_effort)
  gap <- data$late_share[high] - data$late_share[low]
  tolerance <- 1e-12
  keep <- ratio <= effort_ratio + tolerance & gap >= min_share_gap - tolerance
  if (contrast == "concentrated_dispersed") {
    keep <- keep & data$timing_group[low] == "dispersed" & data$timing_group[high] == "concentrated"
  }
  data.frame(low = low[keep], high = high[keep], ratio = ratio[keep], gap = gap[keep])
}

select_assignment_pairs <- function(data, candidates) {
  # Favor the closest effort first. Prefer larger timing contrasts for ties,
  # then use student keys so the CSV row order never determines the pairing.
  priority <- with(candidates, order(ratio, -round(gap, 12L),
                                     data$student_key[low], data$student_key[high],
                                     method = "radix"))
  selected <- logical(nrow(candidates))
  used <- logical(nrow(data))
  for (i in priority) {
    low <- candidates$low[i]
    high <- candidates$high[i]
    if (!used[low] && !used[high]) {
      selected[i] <- TRUE
      used[c(low, high)] <- TRUE
    }
  }
  candidates[priority[selected[priority]], , drop = FALSE]
}

assignment_support <- function(data, rows, candidates, selected) {
  supported <- unique(c(candidates$low, candidates$high))
  concentrated <- rows[data$timing_group[rows] == "concentrated"]
  dispersed <- rows[data$timing_group[rows] == "dispersed"]
  effort_range <- function(indices) {
    if (length(indices)) range(data$active_bins[indices]) else c(NA_real_, NA_real_)
  }
  effort <- effort_range(rows)
  supported_effort <- effort_range(supported)
  concentrated_effort <- effort_range(concentrated)
  dispersed_effort <- effort_range(dispersed)
  overlap_min <- max(concentrated_effort[1], dispersed_effort[1])
  overlap_max <- min(concentrated_effort[2], dispersed_effort[2])
  if (!is.na(overlap_min) && overlap_min > overlap_max) overlap_min <- overlap_max <- NA_real_
  data.frame(
    data[rows[1L], c("semester", "class_id", "assignment_id", "assignment_key")],
    n_input = length(rows),
    effort_min = effort[1], effort_max = effort[2],
    n_concentrated = length(concentrated), n_dispersed = length(dispersed),
    concentrated_effort_min = concentrated_effort[1],
    concentrated_effort_max = concentrated_effort[2],
    dispersed_effort_min = dispersed_effort[1], dispersed_effort_max = dispersed_effort[2],
    group_overlap_effort_min = overlap_min, group_overlap_effort_max = overlap_max,
    n_concentrated_dispersed_candidates = sum(candidates$low %in% dispersed &
                                                candidates$high %in% concentrated),
    n_concentrated_dispersed_pairs = sum(selected$low %in% dispersed &
                                           selected$high %in% concentrated),
    n_candidate_pairs = nrow(candidates), n_supported = length(supported),
    supported_effort_min = supported_effort[1], supported_effort_max = supported_effort[2],
    n_matched = 2L * nrow(selected), n_pairs = nrow(selected)
  )
}

match_codebench <- function(data, effort_ratio = 1.20, min_share_gap = .20,
                            contrast = c("continuous", "concentrated_dispersed")) {
  contrast <- match.arg(contrast)
  if (length(effort_ratio) != 1L || !is.finite(effort_ratio) || effort_ratio < 1 ||
      length(min_share_gap) != 1L || !is.finite(min_share_gap) ||
      min_share_gap <= 0 || min_share_gap > 1) {
    stop("Effort ratio must be at least 1 and share gap must be in (0, 1].", call. = FALSE)
  }

  assignments <- split(seq_len(nrow(data)), data$assignment_key)
  assignments <- assignments[sort(names(assignments), method = "radix")]
  by_assignment <- lapply(assignments, function(rows) {
    candidates <- assignment_candidates(data, rows, effort_ratio, min_share_gap, contrast)
    selected <- select_assignment_pairs(data, candidates)
    list(selected = selected, supported = unique(c(candidates$low, candidates$high)),
         support = assignment_support(data, rows, candidates, selected))
  })
  support <- do.call(rbind, lapply(by_assignment, `[[`, "support"))
  rownames(support) <- NULL
  selected <- do.call(rbind, lapply(by_assignment, `[[`, "selected"))
  matched_rows <- as.vector(rbind(selected$low, selected$high))
  matched <- data[matched_rows, , drop = FALSE]
  matched$pair_id <- rep(sprintf("P%04d", seq_len(nrow(selected))), each = 2L)
  matched$side <- rep(c("low", "high"), nrow(selected))
  rownames(matched) <- NULL

  supported_rows <- unlist(lapply(by_assignment, `[[`, "supported"), use.names = FALSE)
  stage_rows <- list(input = seq_len(nrow(data)), supported = supported_rows,
                     matched = matched_rows)
  flow <- data.frame(
    stage = names(stage_rows),
    records = lengths(stage_rows),
    assignments = vapply(stage_rows, function(rows) {
      length(unique(data$assignment_key[rows]))
    }, integer(1)),
    students = vapply(stage_rows, function(rows) {
      length(unique(data$student_key[rows]))
    }, integer(1)),
    row.names = NULL
  )
  list(matched = matched, support = support, flow = flow)
}

complete_codebench_pairs <- function(matched) {
  complete <- complete.cases(matched[c("grade", "correct", "total")])
  matched[!matched$pair_id %in% matched$pair_id[!complete], , drop = FALSE]
}
