# Workflow, export, checklist, and reporting ----------------------------------

semready_checklist <- function(results) {
  count_rows <- function(x) {
    if (is.null(x) || !is.data.frame(x)) return(NA_integer_)
    nrow(x)
  }

  data.frame(
    step = c(
      "Variable matching",
      "Coding and ranges",
      "Missingness",
      "Response quality",
      "Reliability",
      "Univariate outliers",
      "Multivariate outliers",
      "Distribution diagnostics",
      "Collinearity",
      "Harman preliminary diagnostic"
    ),
    status = c(
      ifelse(all(results$variable_check$found), "complete", "review"),
      ifelse(
        count_rows(results$coding$range_violations) == 0 &&
          count_rows(results$coding$zero_variance_items) == 0,
        "complete", "review"
      ),
      "complete",
      ifelse(any(results$ier$flag_any_ier, na.rm = TRUE), "review", "complete"),
      "complete",
      ifelse(nrow(results$univariate_outliers) > 0, "review", "complete"),
      ifelse(
        "flag" %in% names(results$mahalanobis) &&
          any(results$mahalanobis$flag, na.rm = TRUE),
        "review", "complete"
      ),
      "complete",
      ifelse(
        "vif" %in% names(results$vif) &&
          any(results$vif$vif >= 5, na.rm = TRUE),
        "review", "complete"
      ),
      "complete"
    ),
    note = c(
      paste(sum(!results$variable_check$found), "configured variables not found"),
      paste(count_rows(results$coding$range_violations), "range violations"),
      sprintf("%.2f%% overall item missingness", results$missing$overall_missing_pct),
      paste(sum(results$ier$flag_any_ier, na.rm = TRUE), "cases flagged"),
      paste(nrow(results$reliability$summary), "constructs evaluated"),
      paste(nrow(results$univariate_outliers), "flagged observations"),
      if ("flag" %in% names(results$mahalanobis)) {
        paste(sum(results$mahalanobis$flag, na.rm = TRUE), "cases flagged")
      } else {
        "Not available"
      },
      paste(nrow(results$normality), "variables summarized"),
      if ("vif" %in% names(results$vif)) {
        paste(sum(results$vif$vif >= 5, na.rm = TRUE), "VIF values >= 5")
      } else {
        "Not configured"
      },
      if ("first_component_variance_pct" %in% names(results$harman)) {
        sprintf("%.1f%% first-component variance", results$harman$first_component_variance_pct[1])
      } else {
        "Not available"
      }
    ),
    stringsAsFactors = FALSE
  )
}

semready_decision_log <- function(checklist) {
  data.frame(
    step = checklist$step,
    automated_status = checklist$status,
    automated_note = checklist$note,
    researcher_decision = "",
    rationale = "",
    action_taken = "",
    date = "",
    stringsAsFactors = FALSE
  )
}

semready_export <- function(results, output_dir) {
  output_dir <- semready_safe_dir(output_dir)

  semready_write_csv(results$variable_check, file.path(output_dir, "01_variable_check.csv"))
  semready_write_csv(results$coding$duplicate_rows, file.path(output_dir, "02_duplicate_rows.csv"))
  semready_write_csv(results$coding$duplicate_ids, file.path(output_dir, "02_duplicate_ids.csv"))
  semready_write_csv(results$coding$range_violations, file.path(output_dir, "02_range_violations.csv"))
  semready_write_csv(results$coding$zero_variance_items, file.path(output_dir, "02_zero_variance_items.csv"))
  semready_write_csv(results$missing$variable_summary, file.path(output_dir, "03_missing_by_variable.csv"))
  semready_write_csv(results$missing$case_summary, file.path(output_dir, "03_missing_by_case.csv"))
  semready_write_csv(results$ier, file.path(output_dir, "04_response_quality.csv"))
  semready_write_csv(results$nonresponse, file.path(output_dir, "04_early_late_comparison.csv"))
  semready_write_csv(results$scores, file.path(output_dir, "05_scale_scores.csv"))
  semready_write_csv(results$reliability$summary, file.path(output_dir, "05_reliability_summary.csv"))
  semready_write_csv(results$reliability$item_diagnostics, file.path(output_dir, "05_item_diagnostics.csv"))
  semready_write_csv(results$univariate_outliers, file.path(output_dir, "06_univariate_outliers.csv"))
  semready_write_csv(results$mahalanobis, file.path(output_dir, "06_mahalanobis.csv"))
  semready_write_csv(results$normality, file.path(output_dir, "07_distribution_summary.csv"))
  semready_write_csv(results$correlations$correlation, file.path(output_dir, "08_scale_correlations.csv"))
  semready_write_csv(results$correlations$pairwise_n, file.path(output_dir, "08_scale_correlations_pairwise_n.csv"))
  semready_write_csv(results$vif, file.path(output_dir, "08_vif.csv"))
  semready_write_csv(results$harman, file.path(output_dir, "08_harman_preliminary.csv"))
  semready_write_csv(results$checklist, file.path(output_dir, "Data_Screening_Checklist.csv"))
  semready_write_csv(results$decision_log, file.path(output_dir, "Transparent_Decision_Log.csv"))
  semready_write_csv(results$screened_data, file.path(output_dir, "screened_data_with_reverse_scoring.csv"))

  invisible(output_dir)
}

semready_report <- function(results, output_dir,
                            report_title = "SEMReadyR Data Screening Report") {
  output_dir <- semready_safe_dir(output_dir)
  report <- file.path(output_dir, "SEMReadyR_Report.html")
  checklist <- results$checklist

  escape_html <- function(x) {
    x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x
  }

  rows <- paste0(
    "<tr><td>", escape_html(checklist$step), "</td>",
    "<td>", escape_html(checklist$status), "</td>",
    "<td>", escape_html(checklist$note), "</td></tr>",
    collapse = "\n"
  )

  files <- sort(list.files(output_dir))
  file_items <- paste0(
    "<li><code>", escape_html(files), "</code></li>",
    collapse = "\n"
  )

  html <- paste0(
    "<!doctype html><html><head><meta charset='utf-8'>",
    "<meta name='viewport' content='width=device-width, initial-scale=1'>",
    "<title>", escape_html(report_title), "</title>",
    "<style>",
    "body{font-family:Arial,sans-serif;max-width:1050px;margin:40px auto;",
    "padding:0 20px;color:#172238;line-height:1.55}",
    "table{border-collapse:collapse;width:100%;margin:18px 0}",
    "th,td{border:1px solid #dce3ee;padding:8px;text-align:left}",
    "th{background:#f4f7fb}code{background:#f4f7fb;padding:2px 4px}",
    ".note{background:#f4f7fb;border-left:4px solid #5b54d6;padding:12px}",
    "</style></head><body>",
    "<h1>", escape_html(report_title), "</h1>",
    "<p class='note'>This public edition performs data screening and scale diagnostics. ",
    "It does not estimate CFA or SEM models. Statistical flags require researcher review ",
    "and do not automatically justify deleting cases or items.</p>",
    "<h2>Dataset</h2>",
    "<p>", nrow(results$screened_data), " rows x ",
    ncol(results$screened_data), " columns; overall configured-item missingness: ",
    sprintf("%.2f", results$missing$overall_missing_pct), "%.</p>",
    "<h2>Checklist</h2><table><thead><tr><th>Step</th><th>Status</th>",
    "<th>Note</th></tr></thead><tbody>", rows, "</tbody></table>",
    "<h2>Generated files</h2><ul>", file_items, "</ul>",
    "<h2>Scope</h2><p>Use the exported screened dataset and transparent decision log ",
    "as inputs to a separately specified CFA or SEM workflow in lavaan, Mplus, AMOS, ",
    "SmartPLS, or another validated modelling environment.</p>",
    "</body></html>"
  )
  writeLines(html, report, useBytes = TRUE)
  normalizePath(report, mustWork = FALSE)
}

semready_run <- function(data_path, config_path, output_dir = "outputs") {
  data <- semready_import(data_path)
  config <- semready_read_config(config_path)
  variable_check <- semready_check_variables(data, config)

  missing_required <- variable_check$variable[
    !variable_check$found & variable_check$role == "item"
  ]
  if (length(missing_required) > 0) {
    stop(
      "Configured item variables missing from the dataset: ",
      paste(missing_required, collapse = ", "),
      call. = FALSE
    )
  }

  screened_data <- semready_reverse_score(data, config$reverse_items)
  id_var <- semready_get_setting(config$settings, "id_var", NA_character_)
  time_var <- semready_get_setting(config$settings, "time_var", NA_character_)
  timestamp_var <- semready_get_setting(config$settings, "timestamp_var", NA_character_)
  time_cutoff <- semready_get_setting(
    config$settings, "time_cutoff", 60, type = "numeric"
  )
  min_items_prop <- semready_get_setting(
    config$settings, "min_items_prop", 0.50, type = "numeric"
  )
  longstring_prop <- semready_get_setting(
    config$settings, "longstring_prop", 0.80, type = "numeric"
  )
  irv_cutoff <- semready_get_setting(
    config$settings, "irv_cutoff", 0.15, type = "numeric"
  )
  mahalanobis_p <- semready_get_setting(
    config$settings, "mahalanobis_p", 0.001, type = "numeric"
  )
  z_cutoff <- semready_get_setting(
    config$settings, "z_cutoff", 3.29, type = "numeric"
  )

  coding <- semready_check_coding(screened_data, config)
  missing <- semready_missing(screened_data, config$item_vars, id_var)
  scores <- semready_scale_scores(
    screened_data, config$construct_map, min_items_prop, id_var
  )
  ier <- semready_ier(
    screened_data,
    config$item_vars,
    id_var,
    time_var,
    time_cutoff,
    longstring_prop,
    irv_cutoff
  )

  timestamp <- if (
    !is.na(timestamp_var) &&
    nzchar(timestamp_var) &&
    timestamp_var %in% names(screened_data)
  ) screened_data[[timestamp_var]] else NULL

  nonresponse <- semready_nonresponse(scores, timestamp)
  reliability <- semready_reliability(screened_data, config$construct_map)
  univariate_outliers <- semready_univariate_outliers(scores, z_cutoff)
  mahalanobis <- semready_mahalanobis(scores, mahalanobis_p)
  normality <- semready_normality(
    cbind(screened_data, scores[setdiff(names(scores), "case_id")]),
    unique(c(config$item_vars, names(config$construct_map)))
  )
  correlations <- semready_correlations(scores)
  vif <- semready_vif(scores, config$structural_paths)
  harman <- semready_harman(screened_data, config$item_vars)

  results <- list(
    screened_data = screened_data,
    config = config,
    variable_check = variable_check,
    coding = coding,
    missing = missing,
    scores = scores,
    ier = ier,
    nonresponse = nonresponse,
    reliability = reliability,
    univariate_outliers = univariate_outliers,
    mahalanobis = mahalanobis,
    normality = normality,
    correlations = correlations,
    vif = vif,
    harman = harman
  )

  results$checklist <- semready_checklist(results)
  results$decision_log <- semready_decision_log(results$checklist)

  semready_export(results, output_dir)
  results$report_path <- semready_report(results, output_dir)
  results$output_dir <- normalizePath(output_dir, mustWork = FALSE)
  results
}
