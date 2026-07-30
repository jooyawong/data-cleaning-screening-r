source("semreadyr-core.R", encoding = "UTF-8")

set.seed(2026)

quick_dir <- file.path(tempdir(), "semreadyr-quick-start")
config_dir <- file.path(quick_dir, "config")
dir.create(config_dir, recursive = TRUE, showWarnings = FALSE)

example_data <- data.frame(
  respondent_id = sprintf("S%03d", seq_len(120)),
  A1 = sample(1:5, 120, replace = TRUE),
  A2 = sample(1:5, 120, replace = TRUE),
  A3 = sample(1:5, 120, replace = TRUE),
  B1 = sample(1:5, 120, replace = TRUE),
  B2 = sample(1:5, 120, replace = TRUE),
  B3 = sample(1:5, 120, replace = TRUE),
  stringsAsFactors = FALSE
)

constructs <- data.frame(
  construct = rep(c("ScaleA", "ScaleB"), each = 3),
  item = names(example_data)[-1],
  stringsAsFactors = FALSE
)
settings <- data.frame(
  setting = "id_var",
  value = "respondent_id",
  stringsAsFactors = FALSE
)
value_ranges <- data.frame(
  variable = names(example_data)[-1],
  min = 1,
  max = 5,
  stringsAsFactors = FALSE
)

data_path <- file.path(quick_dir, "example_data.csv")
utils::write.csv(example_data, data_path, row.names = FALSE)
utils::write.csv(
  constructs,
  file.path(config_dir, "constructs.csv"),
  row.names = FALSE
)
utils::write.csv(
  settings,
  file.path(config_dir, "settings.csv"),
  row.names = FALSE
)
utils::write.csv(
  value_ranges,
  file.path(config_dir, "value_ranges.csv"),
  row.names = FALSE
)

output_dir <- file.path("outputs", "quick-start")
if (dir.exists(output_dir)) {
  unlink(output_dir, recursive = TRUE, force = TRUE)
}

results <- semready_run(
  data_path = data_path,
  config_path = config_dir,
  output_dir = output_dir
)

stopifnot(is.data.frame(results$checklist))
stopifnot(file.exists(results$report_path))

print(results$checklist)
message("Report: ", results$report_path)
