r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)
invisible(lapply(r_files, source, encoding = "UTF-8"))

if (dir.exists("outputs")) unlink("outputs", recursive = TRUE, force = TRUE)

results <- semready_run(
  data_path = "inst/example/example_data.csv",
  config_path = "inst/example/config",
  output_dir = "outputs"
)

print(results$checklist)
message("Report: ", results$report_path)
