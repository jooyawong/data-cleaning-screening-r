# SEMReadyR core utilities -----------------------------------------------------

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

semready_as_numeric <- function(x) {
  if (inherits(x, "haven_labelled")) x <- as.vector(x)
  if (is.factor(x)) x <- as.character(x)
  suppressWarnings(as.numeric(x))
}

semready_stop_missing_packages <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    stop(
      "Required R package(s) not installed: ",
      paste(missing, collapse = ", "),
      ". Install them before using this feature.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

semready_safe_dir <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
  normalizePath(path, mustWork = FALSE)
}

semready_get_setting <- function(settings, key, default = NULL,
                                 type = c("character", "numeric", "logical")) {
  type <- match.arg(type)
  if (is.null(settings) || nrow(settings) == 0 ||
      !all(c("setting", "value") %in% names(settings)) ||
      !(key %in% settings$setting)) {
    return(default)
  }
  value <- settings$value[match(key, settings$setting)]
  if (length(value) == 0 || is.na(value) || identical(as.character(value), "")) {
    return(default)
  }
  if (type == "numeric") return(suppressWarnings(as.numeric(value)))
  if (type == "logical") {
    return(tolower(as.character(value)) %in% c("true", "t", "1", "yes", "y"))
  }
  as.character(value)
}

semready_write_csv <- function(x, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (is.null(x)) {
    x <- data.frame(note = "No output was generated.", stringsAsFactors = FALSE)
  }
  if (is.matrix(x)) {
    x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
  }
  if (is.list(x) && !is.data.frame(x)) {
    x <- data.frame(
      note = paste(capture.output(str(x)), collapse = " | "),
      stringsAsFactors = FALSE
    )
  }
  if (is.data.frame(x) && (ncol(x) == 0 || nrow(x) == 0)) {
    x <- data.frame(note = "No records were flagged.", stringsAsFactors = FALSE)
  }
  utils::write.csv(x, file, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(file)
}

semready_case_id <- function(data, id_var = NULL) {
  if (!is.null(id_var) && length(id_var) == 1 && !is.na(id_var) &&
      nzchar(id_var) && id_var %in% names(data)) {
    return(as.character(data[[id_var]]))
  }
  as.character(seq_len(nrow(data)))
}

semready_longstring_one <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_integer_)
  runs <- rle(as.character(x))
  max(runs$lengths)
}

semready_skewness <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3 || stats::sd(x) == 0) return(NA_real_)
  z <- (x - mean(x)) / stats::sd(x)
  n / ((n - 1) * (n - 2)) * sum(z^3)
}

semready_excess_kurtosis <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 4 || stats::sd(x) == 0) return(NA_real_)
  z <- (x - mean(x)) / stats::sd(x)
  term1 <- n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) * sum(z^4)
  term2 <- 3 * (n - 1)^2 / ((n - 2) * (n - 3))
  term1 - term2
}
