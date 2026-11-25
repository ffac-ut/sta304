# Member A: run locally before public deployment.
# Rscript prepare_data.R "Study and Break Analysis (Responses) - Dataset(1).csv"
# The raw CSV must NOT be committed to a public repository.
prepare_data <- function(input_path, output_path = "survey_public.csv") {
  raw <- read.csv(input_path, na.strings = "", check.names = FALSE,
                  fileEncoding = "UTF-8-BOM",
                  colClasses = c(studentID = "character"))
  required <- c("studentID", "study_session_min", "num_breaks",
    "break_duration_min", "memory_retention", "break_activities",
    "weekly_study_hours", "prior_grade_pct", "break_helps_efficiency")
  stopifnot(all(required %in% names(raw)))

  bad_id <- is.na(raw$studentID) | !nzchar(trimws(raw$studentID))
  total <- raw$num_breaks * raw$break_duration_min
  bad_time <- !is.na(total) & !is.na(raw$study_session_min) &
    total >= raw$study_session_min
  d <- raw[!(bad_id | bad_time), , drop = FALSE]
  bad_week <- !is.na(d$weekly_study_hours) &
    (d$weekly_study_hours > 168 | d$weekly_study_hours < 0)
  d$weekly_study_hours[bad_week] <- NA_real_
  d$break_duration_min[which(d$num_breaks == 0)] <- NA_real_

  activities <- lapply(d$break_activities, function(z) {
    if (is.na(z)) character() else
      trimws(strsplit(z, ",\\s*(?![^()]*\\))", perl = TRUE)[[1]])
  })
  ex <- vapply(activities, function(z) "Exercise" %in% z, logical(1))
  ga <- vapply(activities, function(z) "Gaming" %in% z, logical(1))
  d$activity_profile <- ifelse(ex & ga, "Both",
    ifelse(ex, "Exercise only", ifelse(ga, "Gaming only", "Neither")))
  d$activity_profile[is.na(d$break_activities)] <- NA_character_

  # Explicit allowlist: no identifiers, timestamps, source record numbers,
  # attention-check answers, raw write-ins or administrative notes.
  keep <- c("study_session_min", "num_breaks", "break_duration_min",
    "memory_retention", "weekly_study_hours", "prior_grade_pct",
    "break_helps_efficiency", "activity_profile")
  public <- d[keep]
  # Shuffle to avoid reproducing original source row order.
  set.seed(304)
  public <- public[sample.int(nrow(public)), , drop = FALSE]
  rownames(public) <- NULL

  rq1 <- complete.cases(public[c("num_breaks", "break_helps_efficiency")])
  breakers <- !is.na(public$num_breaks) & public$num_breaks > 0
  rq2 <- breakers & complete.cases(public[c("break_duration_min", "memory_retention")])
  rq3 <- breakers & complete.cases(public[c("memory_retention", "activity_profile")])
  counts <- c(source = nrow(raw), screened = nrow(public), RQ1 = sum(rq1),
              break_takers = sum(breakers), RQ2 = sum(rq2), RQ3 = sum(rq3),
              weekly_hours = sum(!is.na(public$weekly_study_hours)))
  print(counts)
  # Expected for the supplied October dataset; fail if a different file is used.
  stopifnot(identical(as.integer(counts), c(57L,48L,48L,46L,45L,46L,43L)))
  write.csv(public, output_path, row.names = FALSE, na = "")
  invisible(public)
}
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  input <- if (length(args)) args[1] else
    "Study and Break Analysis (Responses) - Dataset(1).csv"
  prepare_data(input)
}
