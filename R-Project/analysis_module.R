## analysis_module.R — data processing functions

# Expects packages loaded in global.R

#' Clean column names to be safe for programming
safe_names <- function(x) {
  x <- gsub("\\s+", "_", trimws(x))
  x <- gsub("[^A-Za-z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x
}

#' Load and clean data from CSV/Excel
load_and_clean_data <- function(path) {
  stopifnot(length(path) == 1)
  df <- tryCatch({
    read_any_table(path)
  }, error = function(e) {
    stop("Failed to read file: ", conditionMessage(e))
  })

  names(df) <- safe_names(names(df))

  # Attempt to coerce detected subject columns to numeric
  subj_cols <- detect_subject_columns(df)
  for (col in subj_cols) {
    suppressWarnings({ df[[col]] <- as.numeric(df[[col]]) })
  }

  # Ensure an identifier column exists
  id_like <- grep("^(roll|id)$", names(df), ignore.case = TRUE, value = TRUE)
  if (length(id_like) == 0) {
    df$Roll <- seq_len(nrow(df))
  }

  df
}

#' Calculate pass/fail and aggregates
#' @param subjects character vector of subject column names
#' @param threshold numeric pass threshold
calculate_pass_fail <- function(df, subjects, threshold = DEFAULT_PASS_THRESHOLD) {
  if (length(subjects) == 0) return(df)

  missing <- setdiff(subjects, names(df))
  if (length(missing) > 0) stop("Missing subject columns: ", paste(missing, collapse = ", "))

  # Row-wise aggregates
  totals <- rowSums(df[subjects], na.rm = TRUE)
  counts <- rowSums(!is.na(as.data.frame(df[subjects])))
  avgs <- ifelse(counts > 0, totals / counts, NA_real_)

  # Pass if all selected subjects >= threshold (ignoring NAs)
  meets <- apply(as.data.frame(df[subjects]), 1, function(r) {
    vals <- as.numeric(r)
    vals <- vals[!is.na(vals)]
    if (length(vals) == 0) return(NA)
    all(vals >= threshold)
  })

  out <- df
  out$Total <- totals
  out$Average <- avgs
  out$Status <- ifelse(is.na(meets), NA_character_, ifelse(meets, "Pass", "Fail"))
  out
}

#' Subject-wise statistics
subject_statistics <- function(df, subjects) {
  if (length(subjects) == 0) {
    return(data.frame(Subject = character(0), Mean = numeric(0), Min = numeric(0), Max = numeric(0), SD = numeric(0)))
  }
  missing <- setdiff(subjects, names(df))
  if (length(missing) > 0) stop("Missing subject columns: ", paste(missing, collapse = ", "))

  stats <- lapply(subjects, function(s) {
    vals <- as.numeric(df[[s]])
    data.frame(
      Subject = s,
      Mean = mean(vals, na.rm = TRUE),
      Min = min(vals, na.rm = TRUE),
      Max = max(vals, na.rm = TRUE),
      SD = stats::sd(vals, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, stats)
}

#' Top performers by Average across selected subjects
top_performers <- function(df, subjects, n = DEFAULT_TOP_N) {
  if (length(subjects) == 0) return(df[0, , drop = FALSE])
  missing <- setdiff(subjects, names(df))
  if (length(missing) > 0) stop("Missing subject columns: ", paste(missing, collapse = ", "))

  dt <- data.table::as.data.table(df)
  dt[, Total := rowSums(.SD, na.rm = TRUE), .SDcols = subjects]
  dt[, Count := rowSums(!is.na(as.data.frame(.SD))), .SDcols = subjects]
  dt[, Average := fifelse(Count > 0, Total / Count, NA_real_)]
  setorder(dt, -Average)
  out <- head(dt, n)
  data.table::setDF(out)
  out
}

#' Grade distribution based on Average
grade_distribution <- function(df, subjects, breaks = GRADE_BREAKS, labels = GRADE_LABELS) {
  if (length(subjects) == 0) return(data.frame(Grade = factor(), Count = integer(), stringsAsFactors = FALSE))
  tmp <- calculate_pass_fail(df, subjects)
  grades <- cut(tmp$Average, breaks = breaks, labels = labels, right = TRUE, include.lowest = TRUE)
  tab <- as.data.frame(dplyr::count(data.frame(Grade = grades), Grade))
  names(tab) <- c("Grade","Count")
  tab
}

#' Weak students identification
weak_students_identification <- function(df, subjects, threshold = DEFAULT_PASS_THRESHOLD) {
  if (length(subjects) == 0) return(df[0, , drop = FALSE])
  tmp <- calculate_pass_fail(df, subjects, threshold)
  # Weak if Average < threshold OR any subject < threshold
  below_any <- apply(as.data.frame(tmp[subjects]), 1, function(r) any(as.numeric(r) < threshold, na.rm = TRUE))
  sel <- is.na(tmp$Average) | tmp$Average < threshold | below_any
  tmp[which(sel), , drop = FALSE]
}

#' Correlation analysis between subjects
correlation_analysis <- function(df, subjects, use = "pairwise.complete.obs", method = "pearson") {
  if (length(subjects) < 2) return(matrix(NA_real_, nrow = length(subjects), ncol = length(subjects), dimnames = list(subjects, subjects)))
  mat <- as.matrix(df[subjects])
  storage.mode(mat) <- "double"
  stats::cor(mat, use = use, method = method)
}

## Export list for clarity if desired by modules
analysis_api <- list(
  load_and_clean_data = load_and_clean_data,
  calculate_pass_fail = calculate_pass_fail,
  subject_statistics = subject_statistics,
  top_performers = top_performers,
  grade_distribution = grade_distribution,
  weak_students_identification = weak_students_identification,
  correlation_analysis = correlation_analysis
)

# Additional Python parity helpers

# Pass/Fail summary counts
pass_fail_summary <- function(df) {
  if (!"Status" %in% names(df)) return(data.frame(Status = character(0), Count = integer(0)))
  out <- as.data.frame(dplyr::count(df, Status))
  names(out) <- c("Status","Count")
  out
}

# Subject pass rates (>= 40) in percent
subject_pass_fail_rates <- function(df, subjects, threshold = DEFAULT_PASS_THRESHOLD) {
  if (length(subjects) == 0) return(data.frame(Subject = character(0), PassRate = numeric(0)))
  rates <- sapply(subjects, function(s) mean(df[[s]] >= threshold, na.rm = TRUE) * 100)
  data.frame(Subject = names(rates), PassRate = as.numeric(rates), row.names = NULL)
}

# Time-based trend (mean by date)
trend_analysis <- function(df, date_col, subjects) {
  if (!date_col %in% names(df)) return(data.frame())
  dplyr::as_tibble(df) |>
    dplyr::group_by(.data[[date_col]]) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(subjects), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
}

# Get statistics (mean, median, min, max, sd)
get_statistics <- function(df, subjects) {
  if (length(subjects) == 0) return(data.frame())
  vals <- df[subjects]
  data.frame(
    mean = vapply(vals, function(x) mean(x, na.rm = TRUE), numeric(1)),
    median = vapply(vals, function(x) stats::median(x, na.rm = TRUE), numeric(1)),
    min = vapply(vals, function(x) min(x, na.rm = TRUE), numeric(1)),
    max = vapply(vals, function(x) max(x, na.rm = TRUE), numeric(1)),
    sd = vapply(vals, function(x) stats::sd(x, na.rm = TRUE), numeric(1))
  ) |>
    tibble::rownames_to_column("Subject")
}

# Compare rows across selected subjects
compare_rows <- function(df, row_indices, subjects) {
  if (length(subjects) == 0 || length(row_indices) == 0) return(data.frame())
  df[row_indices, subjects, drop = FALSE]
}



