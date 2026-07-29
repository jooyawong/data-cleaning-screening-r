# Outliers, distributions, collinearity, and common-method checks --------------

semready_univariate_outliers <- function(scores, z_cutoff = 3.29) {
  vars <- setdiff(names(scores), "case_id")
  pieces <- list()
  counter <- 1L

  for (variable in vars) {
    x <- semready_as_numeric(scores[[variable]])
    z <- if (stats::sd(x, na.rm = TRUE) > 0) {
      as.numeric(scale(x))
    } else {
      rep(NA_real_, length(x))
    }
    q <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
    iqr <- q[2] - q[1]
    lower <- q[1] - 1.5 * iqr
    upper <- q[2] + 1.5 * iqr
    flag_z <- !is.na(z) & abs(z) > z_cutoff
    flag_iqr <- !is.na(x) & (x < lower | x > upper)
    flag <- flag_z | flag_iqr

    if (any(flag)) {
      pieces[[counter]] <- data.frame(
        case_id = scores$case_id[flag],
        variable = variable,
        value = x[flag],
        z_score = z[flag],
        iqr_lower = lower,
        iqr_upper = upper,
        flag_z = flag_z[flag],
        flag_iqr = flag_iqr[flag],
        stringsAsFactors = FALSE
      )
      counter <- counter + 1L
    }
  }

  if (length(pieces) == 0) data.frame() else do.call(rbind, pieces)
}

semready_mahalanobis <- function(scores, p_cutoff = 0.001) {
  vars <- setdiff(names(scores), "case_id")
  if (length(vars) < 2) {
    return(data.frame(note = "At least two scale scores are required."))
  }

  matrix <- as.data.frame(lapply(scores[vars], semready_as_numeric))
  complete <- stats::complete.cases(matrix)
  if (sum(complete) <= length(vars) + 2) {
    return(data.frame(note = "Too few complete cases for Mahalanobis distance."))
  }

  x <- as.matrix(matrix[complete, , drop = FALSE])
  covariance <- stats::cov(x)
  if (qr(covariance)$rank < ncol(covariance)) {
    return(data.frame(note = "The covariance matrix is singular."))
  }

  distance <- stats::mahalanobis(x, colMeans(x), covariance)
  df <- ncol(x)
  threshold <- stats::qchisq(1 - p_cutoff, df = df)

  data.frame(
    case_id = scores$case_id[complete],
    mahalanobis_d2 = distance,
    df = df,
    p_value = stats::pchisq(distance, df = df, lower.tail = FALSE),
    threshold = threshold,
    flag = distance > threshold,
    stringsAsFactors = FALSE
  )
}

semready_normality <- function(data, variables) {
  vars <- intersect(variables, names(data))
  output <- lapply(vars, function(variable) {
    x <- semready_as_numeric(data[[variable]])
    x <- x[is.finite(x)]
    data.frame(
      variable = variable,
      n = length(x),
      missing_n = nrow(data) - length(x),
      mean = if (length(x)) mean(x) else NA_real_,
      sd = if (length(x) > 1) stats::sd(x) else NA_real_,
      min = if (length(x)) min(x) else NA_real_,
      max = if (length(x)) max(x) else NA_real_,
      skewness = semready_skewness(x),
      excess_kurtosis = semready_excess_kurtosis(x),
      stringsAsFactors = FALSE
    )
  })
  if (length(output) == 0) data.frame() else do.call(rbind, output)
}

semready_correlations <- function(scores) {
  vars <- setdiff(names(scores), "case_id")
  if (length(vars) < 2) {
    return(list(correlation = data.frame(), pairwise_n = data.frame()))
  }
  matrix <- as.data.frame(lapply(scores[vars], semready_as_numeric))
  correlation <- stats::cor(matrix, use = "pairwise.complete.obs")
  pairwise_n <- outer(vars, vars, Vectorize(function(a, b) {
    sum(stats::complete.cases(matrix[[a]], matrix[[b]]))
  }))
  dimnames(pairwise_n) <- list(vars, vars)

  list(
    correlation = as.data.frame(correlation, check.names = FALSE),
    pairwise_n = as.data.frame(pairwise_n, check.names = FALSE)
  )
}

semready_vif <- function(scores, structural_paths) {
  if (is.null(structural_paths) || nrow(structural_paths) == 0 ||
      !all(c("outcome", "predictor") %in% names(structural_paths))) {
    return(data.frame(
      note = "No structural_paths.csv was supplied; VIF was not calculated."
    ))
  }

  results <- list()
  counter <- 1L
  outcomes <- unique(as.character(structural_paths$outcome))

  for (outcome in outcomes) {
    predictors <- unique(as.character(
      structural_paths$predictor[structural_paths$outcome == outcome]
    ))
    predictors <- intersect(predictors, names(scores))
    if (length(predictors) < 2) next

    matrix <- as.data.frame(lapply(scores[predictors], semready_as_numeric))
    for (predictor in predictors) {
      others <- setdiff(predictors, predictor)
      complete <- stats::complete.cases(matrix[c(predictor, others)])
      if (sum(complete) < length(others) + 3) next

      formula <- stats::as.formula(
        sprintf(
          "`%s` ~ %s",
          predictor,
          paste(sprintf("`%s`", others), collapse = " + ")
        )
      )
      fit <- stats::lm(formula, data = matrix[complete, , drop = FALSE])
      r2 <- summary(fit)$r.squared
      vif <- if (is.finite(r2) && r2 < 1) 1 / (1 - r2) else Inf

      results[[counter]] <- data.frame(
        outcome = outcome,
        predictor = predictor,
        predictors_in_set = length(predictors),
        complete_n = sum(complete),
        r_squared_against_other_predictors = r2,
        vif = vif,
        stringsAsFactors = FALSE
      )
      counter <- counter + 1L
    }
  }

  if (length(results) == 0) {
    data.frame(note = "No outcome had at least two usable predictors.")
  } else {
    do.call(rbind, results)
  }
}

semready_harman <- function(data, item_vars) {
  vars <- intersect(item_vars, names(data))
  if (length(vars) < 2) {
    return(data.frame(note = "At least two numeric items are required."))
  }
  matrix <- as.data.frame(lapply(data[vars], semready_as_numeric))
  complete <- matrix[stats::complete.cases(matrix), , drop = FALSE]
  nonzero <- vapply(complete, function(x) stats::sd(x) > 0, logical(1))
  complete <- complete[nonzero]

  if (nrow(complete) < 5 || ncol(complete) < 2) {
    return(data.frame(note = "Too few complete observations or variable items."))
  }

  fit <- stats::prcomp(complete, center = TRUE, scale. = TRUE)
  variance <- fit$sdev^2 / sum(fit$sdev^2)

  data.frame(
    components_n = length(variance),
    first_component_variance_pct = 100 * variance[1],
    components_above_one = sum(fit$sdev^2 > 1),
    interpretation = ifelse(
      variance[1] < 0.50,
      "The first component explains less than 50%; this is only a preliminary diagnostic.",
      "The first component explains 50% or more; review common-method risk."
    ),
    stringsAsFactors = FALSE
  )
}
