## requirements.R — install all required packages
pkgs <- c(
  "shiny","shinydashboard","shinyWidgets","DT",
  "dplyr","tidyr","readr","readxl","data.table",
  "ggplot2","plotly","corrplot","heatmaply","viridisLite",
  "rmarkdown","openxlsx","flextable","stringr","lubridate"
)

# Determine a user-writable library and ensure it exists
user_home <- Sys.getenv("R_USER", unset = Sys.getenv("USERPROFILE", unset = ""))
user_lib <- file.path(user_home, "R", "win-library", paste(R.version$major, R.version$minor, sep = "."))
if (!nzchar(user_home)) user_lib <- file.path(tempdir(), "rlib")
if (!dir.exists(user_lib)) dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)

# Prepend to .libPaths so installs and loads prefer the user lib
.libPaths(unique(c(user_lib, .libPaths())))

missing <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org", lib = user_lib)

invisible(lapply(pkgs, function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))


