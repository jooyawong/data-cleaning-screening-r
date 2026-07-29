# Source this file from the repository root to load the SEMReadyR core.
files <- c(
  "R/utils.R",
  "R/import_config.R",
  "R/screening.R",
  "R/reliability.R",
  "R/diagnostics.R",
  "R/workflow_reporting.R"
)
missing <- files[!file.exists(files)]
if (length(missing) > 0) {
  stop("Missing source files: ", paste(missing, collapse = ", "), call. = FALSE)
}
invisible(lapply(files, source, encoding = "UTF-8"))
