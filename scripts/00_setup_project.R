## 00_setup_project.R
## Safe project setup for the Murrumbidgee gauge workflow.


root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())


required_dirs <- c(
  "R",
  "scripts",
  "config",
  "config/gauge_lists",
  "data_raw",
  "data_raw/gauge_downloads",
  "data_intermediate",
  "data_intermediate/cleaned_daily",
  "data_intermediate/cache",
  "data_processed",
  "Output/csv",
  "Output/figures",
  "Output/diagnostics",
  "Output/logs",
  "docs/notes",
  "docs/methods",
  "docs/references",
  "archive"
)


for (dir in required_dirs) {
  dir.create(file.path(root_dir, dir), recursive = TRUE, showWarnings = FALSE)
}


required_packages <- c(
  "dplyr",
  "tidyr",
  "readr",
  "stringr",
  "lubridate",
  "purrr",
  "ggplot2"
)


missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]


if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}


writeLines(
  capture.output(sessionInfo()),
  file.path(root_dir, "Output/logs/00_setup_session_info.txt")
)


message("Murrumbidgee gauge workflow setup complete.")
