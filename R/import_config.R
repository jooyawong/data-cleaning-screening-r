# Data import and configuration ------------------------------------------------

semready_import <- function(path, sheet = 1) {
  if (!file.exists(path)) stop("Data file not found: ", path, call. = FALSE)
  ext <- tolower(tools::file_ext(path))

  if (ext == "csv") {
    return(utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE,
      na.strings = c("", "NA", "N/A", "null", "NULL")
    ))
  }
  if (ext %in% c("xlsx", "xls")) {
    semready_stop_missing_packages("readxl")
    return(as.data.frame(
      readxl::read_excel(path, sheet = sheet),
      stringsAsFactors = FALSE,
      check.names = FALSE
    ))
  }
  if (ext == "sav") {
    semready_stop_missing_packages("haven")
    return(as.data.frame(
      haven::read_sav(path),
      stringsAsFactors = FALSE,
      check.names = FALSE
    ))
  }
  if (ext == "rds") {
    object <- readRDS(path)
    if (!is.data.frame(object)) {
      stop("The RDS object must be a data.frame.", call. = FALSE)
    }
    return(object)
  }

  stop(
    "Unsupported data extension: ", ext,
    ". Supported formats: csv, xlsx, xls, sav, rds.",
    call. = FALSE
  )
}

semready_prepare_config_path <- function(config_path) {
  if (dir.exists(config_path)) return(normalizePath(config_path))

  if (!file.exists(config_path)) {
    stop("Configuration path not found: ", config_path, call. = FALSE)
  }

  ext <- tolower(tools::file_ext(config_path))
  if (ext == "zip") {
    target <- tempfile("semready_config_")
    dir.create(target, recursive = TRUE)
    utils::unzip(config_path, exdir = target)
    candidates <- list.files(
      target,
      pattern = "^constructs\\.csv$",
      recursive = TRUE,
      full.names = TRUE,
      ignore.case = TRUE
    )
    if (length(candidates) == 0) {
      stop("The configuration ZIP must contain constructs.csv.", call. = FALSE)
    }
    return(dirname(candidates[1]))
  }

  normalizePath(config_path)
}

semready_read_config <- function(config_path) {
  config_path <- semready_prepare_config_path(config_path)

  read_table <- function(name) {
    if (dir.exists(config_path)) {
      file <- file.path(config_path, paste0(name, ".csv"))
      if (!file.exists(file)) return(data.frame())
      return(utils::read.csv(
        file,
        stringsAsFactors = FALSE,
        check.names = FALSE,
        na.strings = c("", "NA", "N/A")
      ))
    }

    ext <- tolower(tools::file_ext(config_path))
    if (ext %in% c("xlsx", "xls")) {
      semready_stop_missing_packages("readxl")
      sheets <- readxl::excel_sheets(config_path)
      if (!(name %in% sheets)) return(data.frame())
      return(as.data.frame(
        readxl::read_excel(config_path, sheet = name),
        stringsAsFactors = FALSE,
        check.names = FALSE
      ))
    }

    stop(
      "Configuration must be a directory of CSV files, a ZIP, or an Excel workbook.",
      call. = FALSE
    )
  }

  constructs <- read_table("constructs")
  names(constructs) <- tolower(names(constructs))
  if (!all(c("construct", "item") %in% names(constructs))) {
    stop(
      "constructs.csv must contain columns named construct and item.",
      call. = FALSE
    )
  }
  constructs$construct <- trimws(as.character(constructs$construct))
  constructs$item <- trimws(as.character(constructs$item))
  constructs <- constructs[
    nzchar(constructs$construct) & nzchar(constructs$item),
    c("construct", "item"),
    drop = FALSE
  ]
  if (nrow(constructs) == 0) {
    stop("constructs.csv contains no valid construct-item rows.", call. = FALSE)
  }

  value_ranges <- read_table("value_ranges")
  if (nrow(value_ranges) > 0) names(value_ranges) <- tolower(names(value_ranges))

  settings <- read_table("settings")
  if (nrow(settings) > 0) {
    names(settings) <- tolower(names(settings))
    if (!all(c("setting", "value") %in% names(settings))) {
      stop("settings.csv must contain setting and value columns.", call. = FALSE)
    }
    settings$setting <- trimws(as.character(settings$setting))
    settings$value <- trimws(as.character(settings$value))
  }

  reverse_items <- read_table("reverse_items")
  if (nrow(reverse_items) > 0) names(reverse_items) <- tolower(names(reverse_items))

  structural_paths <- read_table("structural_paths")
  if (nrow(structural_paths) > 0) names(structural_paths) <- tolower(names(structural_paths))

  construct_map <- split(constructs$item, constructs$construct)

  list(
    constructs = constructs,
    construct_map = construct_map,
    item_vars = unique(constructs$item),
    value_ranges = value_ranges,
    settings = settings,
    reverse_items = reverse_items,
    structural_paths = structural_paths
  )
}

semready_check_variables <- function(data, config) {
  settings <- config$settings
  optional <- c(
    semready_get_setting(settings, "id_var", NA_character_),
    semready_get_setting(settings, "time_var", NA_character_),
    semready_get_setting(settings, "timestamp_var", NA_character_)
  )
  range_vars <- if (
    nrow(config$value_ranges) > 0 &&
    "variable" %in% names(config$value_ranges)
  ) {
    as.character(config$value_ranges$variable)
  } else {
    character(0)
  }

  required <- unique(c(config$item_vars, range_vars, optional))
  required <- required[!is.na(required) & nzchar(required)]

  data.frame(
    variable = required,
    found = required %in% names(data),
    role = ifelse(
      required %in% config$item_vars,
      "item",
      ifelse(required %in% range_vars, "range check", "optional setting")
    ),
    stringsAsFactors = FALSE
  )
}

semready_reverse_score <- function(data, reverse_items) {
  if (is.null(reverse_items) || nrow(reverse_items) == 0) return(data)
  required <- c("item", "min", "max")
  if (!all(required %in% names(reverse_items))) {
    stop("reverse_items.csv must contain item, min, and max columns.", call. = FALSE)
  }

  for (i in seq_len(nrow(reverse_items))) {
    item <- as.character(reverse_items$item[i])
    if (!nzchar(item) || !(item %in% names(data))) next
    lo <- suppressWarnings(as.numeric(reverse_items$min[i]))
    hi <- suppressWarnings(as.numeric(reverse_items$max[i]))
    if (!is.finite(lo) || !is.finite(hi) || lo >= hi) next
    x <- semready_as_numeric(data[[item]])
    data[[item]] <- ifelse(is.na(x), NA_real_, lo + hi - x)
  }
  data
}
