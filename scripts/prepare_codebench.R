# Build a student-by-assignment table from one public CodeBench semester archive.
# Use UTC as a fixed clock for arithmetic on timestamps with no recorded offset.

read_value <- function(lines, field) {
  pattern <- paste0("^----[[:space:]]+", field, "[[:space:]]*:[[:space:]]*(.*)$")
  hits <- grep(pattern, lines, value = TRUE, useBytes = TRUE)
  if (length(hits) == 0L) return(NA_character_)
  trimws(sub("^[^:]+:", "", hits[1L], useBytes = TRUE))
}

read_count <- function(lines, field) {
  value <- read_value(lines, field)
  if (is.na(value) || !grepl("^[0-9]+$", value)) return(NA_integer_)
  as.integer(value)
}

clock_seconds <- function(value) {
  minute_only <- !is.na(value) & grepl(" [0-9]{2}:[0-9]{2}$", value)
  value[minute_only] <- paste0(value[minute_only], ":00")
  as.numeric(strptime(value, "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
}

read_log <- function(path) {
  readLines(path, warn = FALSE, skipNul = TRUE)
}

read_edits <- function(path) {
  pattern <- "^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2} [0-9]{2}:[0-9]{2}:[0-9]{2}(\\.[0-9]+)?#change#"
  events <- grep(pattern, read_log(path), value = TRUE, useBytes = TRUE)
  clock_seconds(sub("#.*$", "", events, useBytes = TRUE))
}

remove_extraction <- function(scratch, parent) {
  resolved <- normalizePath(scratch, winslash = "/", mustWork = TRUE)
  expected_parent <- normalizePath(parent, winslash = "/", mustWork = TRUE)
  if (identical(enc2utf8(dirname(resolved)), enc2utf8(expected_parent)) &&
      startsWith(basename(resolved), "codebench-extract-")) {
    unlink(scratch, recursive = TRUE)
  }
}

extract_logs <- function(archive, scratch_parent, semester) {
  tar <- unname(Sys.which("tar"))
  if (!nzchar(tar)) stop("tar is required to read the CodeBench archive.", call. = FALSE)

  list_members <- function(select, verbose = TRUE) {
    mode <- if (verbose) "-tvf" else "-tf"
    members <- system2(tar, c(mode, shQuote(archive), select), stdout = TRUE)
    if (!is.null(attr(members, "status"))) stop("Unable to list the archive.", call. = FALSE)
    members
  }

  # Accept just regular files at the documented paths. Private profiles,
  # .py submissions, links, and paths with traversal segments stay outside.
  path_pattern <- paste0(
    "(\\./)?([A-Za-z0-9_-]+/)*", semester, "/[0-9]+/",
    "(assessments/[0-9]+\\.data|users/[0-9]+/",
    "(grades/[0-9]+\\.log|codemirror/[0-9]+_[0-9]+\\.log))"
  )
  pattern <- paste0("^-.*[[:space:]](", path_pattern, ")$")
  tar_version <- system2(tar, "--version", stdout = TRUE, stderr = TRUE)
  selection <- character()
  if (any(grepl("bsdtar", tar_version, fixed = TRUE))) {
    # Three globs avoid comparing every archive member to tens of thousands of
    # individual patterns. Check the entire selection before using it to extract.
    prefix <- paste0("--include=*", semester, "/[0-9]*/")
    selection <- shQuote(paste0(prefix, c("assessments/[0-9]*.data",
                                        "users/[0-9]*/grades/[0-9]*.log",
                                        "users/[0-9]*/codemirror/[0-9]*_[0-9]*.log")))
  }
  members <- list_members(selection)
  entries <- grep(pattern, members, value = TRUE, useBytes = TRUE)
  if (length(selection)) {
    filenames <- list_members(selection, verbose = FALSE)
    if (!length(entries) || !identical(filenames, sub(pattern, "\\1", entries, useBytes = TRUE))) {
      selection <- character()
      entries <- grep(pattern, list_members(selection), value = TRUE, useBytes = TRUE)
    }
  }
  if (length(entries) == 0L) {
    stop(sprintf("No supported logs found for %s.", semester), call. = FALSE)
  }
  paths <- sub(pattern, "\\1", entries, useBytes = TRUE)
  if (anyDuplicated(paths)) stop("Duplicate member paths in the archive.", call. = FALSE)

  scratch <- file.path(scratch_parent, basename(tempfile("codebench-extract-")))
  if (!dir.create(scratch)) stop("Cannot create scratch directory.", call. = FALSE)

  tryCatch({
    if (!length(selection)) {
      manifest <- file.path(scratch, "selected-members.txt")
      writeLines(paths, manifest)
      selection <- c("-T", shQuote(manifest))
    }
    status <- system2(tar, c(
      "-xf", shQuote(archive), "-C", shQuote(scratch), selection
    ))
    if (status != 0L || !all(file.exists(file.path(scratch, paths)))) {
      stop("Unable to extract the selected regular files.", call. = FALSE)
    }
  }, error = function(error) {
    remove_extraction(scratch, scratch_parent)
    stop(error)
  })
  list(scratch = scratch, paths = paths)
}

prepare <- function(archive, output, scratch_parent, semester) {
  if (!grepl("^[0-9]{4}-[12]$", semester)) {
    stop("Semester must be a year followed by -1 or -2.", call. = FALSE)
  }
  archive <- normalizePath(archive, winslash = "/", mustWork = TRUE)
  if (!dir.exists(scratch_parent)) stop("Scratch parent does not exist.", call. = FALSE)
  extracted <- extract_logs(archive, scratch_parent, semester)
  on.exit(remove_extraction(extracted$scratch, scratch_parent), add = TRUE)

  path <- extracted$paths
  prefix <- paste0("^(?:\\./)?(?:[A-Za-z0-9_-]+/)*?", semester, "/")
  parts <- strsplit(sub(prefix, "", path, perl = TRUE), "/", fixed = TRUE)
  class <- vapply(parts, "[", character(1), 1L)
  assessment_idx <- which(vapply(parts, "[", character(1), 2L) == "assessments")
  grade_idx <- which(vapply(parts, "[", character(1), 4L) == "grades")
  edit_idx <- which(vapply(parts, "[", character(1), 4L) == "codemirror")
  files <- file.path(extracted$scratch, path)

  assessments <- lapply(assessment_idx, function(i) {
    text <- read_log(files[i])
    c(open = clock_seconds(read_value(text, "start")),
      deadline = clock_seconds(read_value(text, "end")),
      homework = as.numeric(identical(read_value(text, "type"), "homework")))
  })
  assignment <- sub("\\.data$", "", basename(path[assessment_idx]))
  names(assessments) <- paste(class[assessment_idx], assignment, sep = "/")
  if (anyDuplicated(names(assessments))) stop("Duplicate assessment metadata.", call. = FALSE)

  edit_assignments <- sub("_[0-9]+\\.log$", "", basename(path[edit_idx]))
  edit_students <- vapply(parts[edit_idx], "[", character(1), 3L)
  edit_keys <- paste(class[edit_idx], edit_students, edit_assignments, sep = "/")
  edit_by_submission <- split(files[edit_idx], edit_keys)

  grade_assignments <- sub("\\.log$", "", basename(path[grade_idx]))
  grade_students <- vapply(parts[grade_idx], "[", character(1), 3L)
  grade_keys <- paste(class[grade_idx], grade_students, grade_assignments, sep = "/")
  if (anyDuplicated(grade_keys)) stop("Duplicate student-assignment grades.", call. = FALSE)

  rows <- lapply(seq_along(grade_idx), function(j) {
    i <- grade_idx[j]
    assignment_key <- paste(class[i], grade_assignments[j], sep = "/")
    window <- assessments[[assignment_key]]
    if (is.null(window) || anyNA(window) || window["homework"] == 0 ||
        window["deadline"] <= window["open"]) return(NULL)
    text <- read_log(files[i])
    grade <- read_value(text, "(final score|grade)[[:space:]]*\\(0-10\\)")
    grade <- suppressWarnings(as.numeric(sub(",", ".", grade, fixed = TRUE)))
    if (is.na(grade) || grade < 0 || grade > 10) return(NULL)

    edits <- unlist(lapply(edit_by_submission[[grade_keys[j]]], read_edits), use.names = FALSE)
    edits <- edits[!is.na(edits) & edits >= window["open"] & edits <= window["deadline"]]
    total_bins <- length(unique(floor(edits / 300)))
    if (total_bins < 2L) return(NULL)
    # A bin is late when at least one change in it falls in the final 24 h.
    late_bins <- length(unique(floor(edits[edits >= window["deadline"] - 86400] / 300)))
    correct <- read_count(text, "correct")
    total <- read_count(text, "number of exercises")
    if (!is.na(correct) && !is.na(total) && (total < 1L || correct > total)) {
      stop("Invalid question totals in assignment grades.", call. = FALSE)
    }

    data.frame(
      class_key = class[i],
      assignment_key = assignment_key,
      student_key = paste(class[i], grade_students[j], sep = "/"),
      active_bins = total_bins,
      late_bins = late_bins,
      late_share = late_bins / total_bins,
      active_days = length(unique(floor(edits / 86400))),
      grade = grade,
      correct = correct,
      total = total,
      incorrect = read_count(text, "incorrect"),
      blank = read_count(text, "blank")
    )
  })
  result <- do.call(rbind, rows)
  if (is.null(result)) stop("No eligible grades with two edit bins.", call. = FALSE)
  result <- result[order(result$class_key, result$assignment_key, result$student_key), ]
  result$class_id <- sprintf("C%02d", match(result$class_key, unique(result$class_key)))
  result$assignment_id <- sprintf("A%03d", match(result$assignment_key, unique(result$assignment_key)))
  result$student_id <- sprintf("S%03d", match(result$student_key, unique(result$student_key)))
  result$semester <- semester
  result <- result[c("semester", "class_id", "assignment_id", "student_id",
                     "active_bins", "late_bins", "late_share", "active_days",
                     "grade", "correct", "total", "incorrect", "blank")]
  out_parent <- dirname(output)
  if (!dir.exists(out_parent)) dir.create(out_parent, recursive = TRUE)
  write.csv(result, output, row.names = FALSE, na = "")
  cat(sprintf("%s: wrote %d rows, %d assignments, %d students.\n",
              semester, nrow(result), length(unique(result$assignment_id)),
              length(unique(result$student_id))))
}

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% 2L:4L) {
  stop("Usage: Rscript scripts/prepare_codebench.R ARCHIVE OUTPUT_CSV [SCRATCH_PARENT] [SEMESTER]",
       call. = FALSE)
}
scratch_parent <- if (length(args) >= 3L) args[3L] else tempdir()
semester <- if (length(args) == 4L) args[4L] else "2017-2"
prepare(args[1L], args[2L], scratch_parent, semester)
