project_root_file <- "lake-tahoe-zooplankton-analysis.Rproj"

assert_project_root <- function() {
  if (!file.exists(project_root_file)) {
    stop(
      "Run this script from the repository root (the directory containing ",
      project_root_file, ").",
      call. = FALSE
    )
  }
}

check_packages <- function(packages) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]

  if (length(missing) > 0) {
    stop(
      "Install the following packages before running the analysis: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
}

prepare_output_directories <- function() {
  dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
  dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
}

