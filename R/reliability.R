# Reliability and item diagnostics --------------------------------------------

semready_cronbach_alpha <- function(data, items) {
  items <- intersect(items, names(data))
  k <- length(items)
  if (k < 2) {
    return(list(
      summary = data.frame(
        items_n = k,
        complete_n = 0,
        alpha = NA_real_,
        stringsAsFactors = FALSE
      ),
      item_diagnostics = data.frame()
    ))
  }

  matrix <- as.data.frame(lapply(data[items], semready_as_numeric))
  complete <- matrix[stats::complete.cases(matrix), , drop = FALSE]
  n <- nrow(complete)

  if (n < 3) {
    return(list(
      summary = data.frame(
        items_n = k,
        complete_n = n,
        alpha = NA_real_,
        stringsAsFactors = FALSE
      ),
      item_diagnostics = data.frame()
    ))
  }

  item_variances <- vapply(complete, stats::var, numeric(1))
  total_score <- rowSums(complete)
  total_variance <- stats::var(total_score)
  alpha <- if (is.finite(total_variance) && total_variance > 0) {
    k / (k - 1) * (1 - sum(item_variances) / total_variance)
  } else {
    NA_real_
  }

  diagnostics <- lapply(seq_along(items), function(i) {
    item <- items[i]
    other_total <- rowSums(complete[, -i, drop = FALSE])
    corrected <- suppressWarnings(stats::cor(
      complete[[i]],
      other_total,
      use = "complete.obs"
    ))

    if (k > 2) {
      reduced <- complete[, -i, drop = FALSE]
      reduced_total <- rowSums(reduced)
      reduced_variance <- stats::var(reduced_total)
      alpha_deleted <- if (is.finite(reduced_variance) && reduced_variance > 0) {
        (k - 1) / (k - 2) *
          (1 - sum(vapply(reduced, stats::var, numeric(1))) / reduced_variance)
      } else {
        NA_real_
      }
    } else {
      alpha_deleted <- NA_real_
    }

    data.frame(
      item = item,
      mean = mean(complete[[i]]),
      sd = stats::sd(complete[[i]]),
      corrected_item_total_r = corrected,
      alpha_if_deleted = alpha_deleted,
      stringsAsFactors = FALSE
    )
  })

  list(
    summary = data.frame(
      items_n = k,
      complete_n = n,
      alpha = alpha,
      stringsAsFactors = FALSE
    ),
    item_diagnostics = do.call(rbind, diagnostics)
  )
}

semready_reliability <- function(data, construct_map) {
  summaries <- list()
  diagnostics <- list()

  for (construct in names(construct_map)) {
    result <- semready_cronbach_alpha(data, construct_map[[construct]])
    summary <- result$summary
    summary$construct <- construct
    summary <- summary[, c("construct", "items_n", "complete_n", "alpha")]
    summaries[[construct]] <- summary

    if (nrow(result$item_diagnostics) > 0) {
      detail <- result$item_diagnostics
      detail$construct <- construct
      diagnostics[[construct]] <- detail[
        ,
        c(
          "construct", "item", "mean", "sd",
          "corrected_item_total_r", "alpha_if_deleted"
        )
      ]
    }
  }

  list(
    summary = do.call(rbind, summaries),
    item_diagnostics = if (length(diagnostics) > 0) {
      do.call(rbind, diagnostics)
    } else {
      data.frame()
    }
  )
}
