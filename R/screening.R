# Coding, missingness, and response-quality screening -------------------------

semready_check_coding <- function(data, config) {
  id_var <- semready_get_setting(config$settings, "id_var", NA_character_)
  ids <- semready_case_id(data, id_var)

  duplicate_rows <- duplicated(data) | duplicated(data, fromLast = TRUE)
  duplicate_cases <- data.frame(
    case_id = ids[duplicate_rows],
    row_number = which(duplicate_rows),
    duplicate_full_row = rep(TRUE, sum(duplicate_rows)),
    stringsAsFactors = FALSE
  )

  duplicate_ids <- data.frame()
  if (!is.na(id_var) && id_var %in% names(data)) {
    flag <- duplicated(data[[id_var]]) | duplicated(data[[id_var]], fromLast = TRUE)
    duplicate_ids <- data.frame(
      case_id = as.character(data[[id_var]][flag]),
      row_number = which(flag),
      duplicate_id = rep(TRUE, sum(flag)),
      stringsAsFactors = FALSE
    )
  }

  range_violations <- data.frame()
  vr <- config$value_ranges
  if (!is.null(vr) && nrow(vr) > 0 &&
      all(c("variable", "min", "max") %in% names(vr))) {
    pieces <- list()
    index <- 1L
    for (i in seq_len(nrow(vr))) {
      variable <- as.character(vr$variable[i])
      if (!nzchar(variable) || !(variable %in% names(data))) next
      lo <- suppressWarnings(as.numeric(vr$min[i]))
      hi <- suppressWarnings(as.numeric(vr$max[i]))
      if (!is.finite(lo) || !is.finite(hi)) next

      original <- data[[variable]]
      numeric <- semready_as_numeric(original)
      invalid <- !is.na(original) & (is.na(numeric) | numeric < lo | numeric > hi)
      if (any(invalid)) {
        pieces[[index]] <- data.frame(
          case_id = ids[invalid],
          row_number = which(invalid),
          variable = variable,
          value = as.character(original[invalid]),
          allowed_min = lo,
          allowed_max = hi,
          stringsAsFactors = FALSE
        )
        index <- index + 1L
      }
    }
    if (length(pieces) > 0) range_violations <- do.call(rbind, pieces)
  }

  zero_variance <- lapply(config$item_vars, function(variable) {
    if (!(variable %in% names(data))) return(NULL)
    x <- semready_as_numeric(data[[variable]])
    values <- unique(x[!is.na(x)])
    if (length(values) <= 1) {
      data.frame(
        variable = variable,
        non_missing_n = sum(!is.na(x)),
        unique_n = length(values),
        value = if (length(values) == 1) values else NA_real_,
        stringsAsFactors = FALSE
      )
    } else {
      NULL
    }
  })
  zero_variance <- Filter(Negate(is.null), zero_variance)
  zero_variance <- if (length(zero_variance) > 0) {
    do.call(rbind, zero_variance)
  } else {
    data.frame()
  }

  list(
    duplicate_rows = duplicate_cases,
    duplicate_ids = duplicate_ids,
    range_violations = range_violations,
    zero_variance_items = zero_variance
  )
}

semready_missing <- function(data, item_vars, id_var = NULL) {
  vars <- intersect(item_vars, names(data))
  if (length(vars) == 0) stop("No configured item variables were found.", call. = FALSE)
  ids <- semready_case_id(data, id_var)
  missing_matrix <- is.na(data[vars])

  variable_summary <- data.frame(
    variable = vars,
    missing_n = colSums(missing_matrix),
    missing_pct = 100 * colMeans(missing_matrix),
    valid_n = nrow(data) - colSums(missing_matrix),
    stringsAsFactors = FALSE
  )
  variable_summary <- variable_summary[
    order(variable_summary$missing_pct, decreasing = TRUE),
    ,
    drop = FALSE
  ]

  case_summary <- data.frame(
    case_id = ids,
    row_number = seq_len(nrow(data)),
    missing_n = rowSums(missing_matrix),
    missing_pct = 100 * rowMeans(missing_matrix),
    stringsAsFactors = FALSE
  )
  case_summary <- case_summary[
    order(case_summary$missing_pct, decreasing = TRUE),
    ,
    drop = FALSE
  ]

  list(
    variable_summary = variable_summary,
    case_summary = case_summary,
    overall_missing_pct = 100 * mean(missing_matrix),
    complete_cases_n = sum(stats::complete.cases(data[vars])),
    item_count = length(vars)
  )
}

semready_scale_scores <- function(data, construct_map, min_items_prop = 0.50,
                                  id_var = NULL) {
  ids <- semready_case_id(data, id_var)
  result <- data.frame(case_id = ids, stringsAsFactors = FALSE)

  for (construct in names(construct_map)) {
    items <- intersect(construct_map[[construct]], names(data))
    if (length(items) == 0) {
      result[[construct]] <- NA_real_
      next
    }
    matrix <- as.data.frame(lapply(data[items], semready_as_numeric))
    valid_n <- rowSums(!is.na(matrix))
    required <- max(1L, ceiling(length(items) * min_items_prop))
    score <- rowMeans(matrix, na.rm = TRUE)
    score[valid_n < required] <- NA_real_
    result[[construct]] <- score
  }
  result
}

semready_ier <- function(data, item_vars, id_var = NULL, time_var = NULL,
                         time_cutoff = 60, longstring_prop = 0.80,
                         irv_cutoff = 0.15) {
  vars <- intersect(item_vars, names(data))
  if (length(vars) == 0) stop("No configured item variables were found.", call. = FALSE)

  numeric_items <- as.data.frame(lapply(data[vars], semready_as_numeric))
  ids <- semready_case_id(data, id_var)
  answered <- rowSums(!is.na(numeric_items))
  longstring <- apply(numeric_items, 1, semready_longstring_one)
  irv <- apply(numeric_items, 1, function(x) {
    x <- x[!is.na(x)]
    if (length(x) < 2) return(NA_real_)
    stats::sd(x)
  })

  threshold <- pmax(2, ceiling(answered * longstring_prop))
  flag_longstring <- !is.na(longstring) & longstring >= threshold
  flag_low_irv <- !is.na(irv) & irv < irv_cutoff

  response_time <- rep(NA_real_, nrow(data))
  flag_fast <- rep(FALSE, nrow(data))
  if (!is.null(time_var) && !is.na(time_var) && nzchar(time_var) &&
      time_var %in% names(data)) {
    response_time <- semready_as_numeric(data[[time_var]])
    flag_fast <- !is.na(response_time) & response_time < time_cutoff
  }

  data.frame(
    case_id = ids,
    row_number = seq_len(nrow(data)),
    answered_items = answered,
    longest_identical_run = longstring,
    longstring_threshold = threshold,
    within_person_sd = irv,
    response_time = response_time,
    flag_longstring = flag_longstring,
    flag_low_variation = flag_low_irv,
    flag_fast = flag_fast,
    flag_any_ier = flag_longstring | flag_low_irv | flag_fast,
    stringsAsFactors = FALSE
  )
}

semready_nonresponse <- function(scores, timestamp = NULL) {
  score_vars <- setdiff(names(scores), "case_id")
  if (length(score_vars) == 0) return(data.frame())

  order_index <- seq_len(nrow(scores))
  if (!is.null(timestamp)) {
    parsed <- suppressWarnings(as.POSIXct(timestamp, tz = "UTC"))
    if (sum(!is.na(parsed)) >= 4) {
      order_index <- order(parsed, na.last = TRUE)
    }
  }

  half <- floor(length(order_index) / 2)
  if (half < 2) return(data.frame())
  early <- order_index[seq_len(half)]
  late <- order_index[(length(order_index) - half + 1):length(order_index)]

  output <- lapply(score_vars, function(variable) {
    x1 <- semready_as_numeric(scores[[variable]][early])
    x2 <- semready_as_numeric(scores[[variable]][late])
    x1 <- x1[is.finite(x1)]
    x2 <- x2[is.finite(x2)]
    if (length(x1) < 2 || length(x2) < 2) {
      return(data.frame(
        construct = variable,
        early_n = length(x1),
        late_n = length(x2),
        early_mean = if (length(x1)) mean(x1) else NA_real_,
        late_mean = if (length(x2)) mean(x2) else NA_real_,
        mean_difference = NA_real_,
        p_value = NA_real_,
        stringsAsFactors = FALSE
      ))
    }
    test <- tryCatch(stats::t.test(x1, x2), error = function(e) NULL)
    data.frame(
      construct = variable,
      early_n = length(x1),
      late_n = length(x2),
      early_mean = mean(x1),
      late_mean = mean(x2),
      mean_difference = mean(x1) - mean(x2),
      p_value = if (is.null(test)) NA_real_ else unname(test$p.value),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, output)
}
