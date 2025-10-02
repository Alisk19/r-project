## global.R — configuration, dependencies, globals, helpers

## Package loader with friendly messages
ensure_packages <- function(pkgs) {
  missing <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
  if (length(missing) > 0) {
    message("Installing missing packages: ", paste(missing, collapse = ", "))
    install.packages(missing, repos = "https://cloud.r-project.org")
  }
  invisible(lapply(pkgs, function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))
}

core_packages <- c(
  # Core Shiny & UI
  "shiny","shinydashboard","shinyWidgets","DT",
  # Data Manipulation
  "dplyr","tidyr","readr","readxl","data.table",
  # Visualization
  "ggplot2","plotly","corrplot","heatmaply","viridisLite",
  # Reporting
  "rmarkdown","openxlsx","flextable",
  # Utilities
  "stringr","lubridate"
)

## Prefer user library for installs/loads if global is not writable
try({
  user_home <- Sys.getenv("R_USER", unset = Sys.getenv("USERPROFILE", unset = ""))
  user_lib <- file.path(user_home, "R", "win-library", paste(R.version$major, R.version$minor, sep = "."))
  if (!nzchar(user_home)) user_lib <- file.path(tempdir(), "rlib")
  if (!dir.exists(user_lib)) dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
  .libPaths(unique(c(user_lib, .libPaths())))
}, silent = TRUE)

ensure_packages(core_packages)

## Globals and constants
DEFAULT_PASS_THRESHOLD <- 40L
DEFAULT_TOP_N <- 10L
GRADE_BREAKS <- c(-Inf, 39, 49, 59, 69, 79, Inf)
GRADE_LABELS <- c("F","E","D","C","B","A")

## Theming helpers (light/dark)
get_theme_class <- function(dark = FALSE) {
  if (isTRUE(dark)) return("theme-dark")
  "theme-light"
}

## Utility: safe read of CSV or Excel
read_any_table <- function(path) {
  ext <- tools::file_ext(path)
  if (tolower(ext) %in% c("csv")) {
    return(readr::read_csv(path, show_col_types = FALSE, progress = FALSE))
  }
  if (tolower(ext) %in% c("xls","xlsx")) {
    sheets <- readxl::excel_sheets(path)
    first_sheet <- if (length(sheets) == 0) 1 else sheets[1]
    return(readxl::read_excel(path, sheet = first_sheet))
  }
  stop("Unsupported file type: ", ext)
}

## Utility: detect subject columns
## Priority: strictly numeric -> numeric-like strings -> fallback to all non-ID/name/date
detect_subject_columns <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(character(0))

  cols <- names(df)
  exclude <- grep("name|roll|id|date", cols, ignore.case = TRUE, value = TRUE)

  # 1) Strictly numeric columns
  numeric_cols <- cols[vapply(df, is.numeric, logical(1))]
  numeric_cols <- setdiff(numeric_cols, exclude)
  if (length(numeric_cols) > 0) return(numeric_cols)

  # 2) Numeric-like: majority of values coerce to numbers (>= 60%)
  is_numeric_like <- function(x) {
    if (is.numeric(x)) return(TRUE)
    sup <- suppressWarnings(as.numeric(x))
    mean(!is.na(sup)) >= 0.6
  }
  num_like <- cols[vapply(df, is_numeric_like, logical(1))]
  num_like <- setdiff(num_like, exclude)
  if (length(num_like) > 0) return(num_like)

  # 3) Fallback: any column not obviously ID/name/date
  setdiff(cols, exclude)
}

## Utility: simple memoization cache for expensive ops
.cache_env <- new.env(parent = emptyenv())
cache_get <- function(key) {
  if (exists(key, envir = .cache_env, inherits = FALSE)) get(key, envir = .cache_env) else NULL
}
cache_set <- function(key, value) {
  assign(key, value, envir = .cache_env); invisible(TRUE)
}

## Progress helper
with_progress <- function(message, expr) {
  shiny::withProgress(message = message, value = 0, expr = {
    shiny::incProgress(0.25)
    out <- force(expr)
    shiny::incProgress(0.75)
    out
  })
}


