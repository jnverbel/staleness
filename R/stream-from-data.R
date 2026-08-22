new_stream_issue <- function(level, code, field, rows = integer(), message) {
  list(
    level = level,
    code = code,
    field = field,
    rows = as.integer(rows),
    count = as.integer(length(rows)),
    message = message
  )
}

new_stream_diagnostic <- function(errors, warnings, columns, transformations,
                                  summary, normalized = NULL) {
  structure(
    list(
      valid = length(errors) == 0L,
      errors = errors,
      warnings = warnings,
      columns = columns,
      transformations = transformations,
      summary = summary,
      normalized = normalized
    ),
    class = "stream_data_diagnostic"
  )
}

format_stream_issue <- function(issue) {
  row_text <- if (length(issue$rows) == 0L) {
    "no rows"
  } else {
    paste(utils::head(issue$rows, 10L), collapse = ", ")
  }
  paste0("`", issue$field, "` (", issue$count, " row",
         if (issue$count == 1L) "" else "s", ": ", row_text,
         "): ", issue$message)
}

stop_stream_diagnostic <- function(x, call = sys.call(-1L)) {
  messages <- vapply(x$errors, format_stream_issue, character(1))
  cond <- structure(
    list(message = paste(messages, collapse = "\n"), call = call,
         diagnostic = x),
    class = c("stream_data_error", "error", "condition")
  )
  stop(cond)
}

dates_to_decimal_year <- function(x) {
  year <- as.integer(format(x, "%Y"))
  start <- as.Date(sprintf("%04d-01-01", year))
  next_start <- as.Date(sprintf("%04d-01-01", year + 1L))
  year + as.numeric(x - start) / as.numeric(next_start - start)
}

decimal_year <- function(x) {
  if (is.numeric(x)) {
    return(list(
      value = as.numeric(x),
      rule = "identity (numeric years)"
    ))
  }

  list(
    value = dates_to_decimal_year(x),
    rule = "decimal year using elapsed days / days in calendar year"
  )
}

numeric_analytic_values <- function(x) {
  if (is.numeric(x)) {
    return(as.numeric(x))
  }

  rep(NA_real_, length(x))
}

is_column_selector <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

selected_stream_columns <- function(yi, vi, sei, date, study_id, ni,
                                    outcome_id) {
  list(
    yi = yi,
    vi = vi,
    sei = sei,
    date = date,
    study_id = study_id,
    ni = ni,
    outcome_id = outcome_id
  )
}

#' Validate prepared data for an evidence stream
#'
#' Checks the complete tabular contract used by [stream_from_data()] without
#' fitting a model. Invalid rows are reported and are never removed or repaired.
#'
#' @param data A data frame containing one effect estimate per row.
#' @param yi,date,study_id Single character strings naming the effect,
#'   publication-time, and study-identifier columns.
#' @param vi,sei Exactly one single character string naming a variance or
#'   standard-error column.
#' @param measure A single effect-measure label accepted by [metafor::rma()].
#' @param ni Optional single character string naming sample sizes.
#' @param outcome_id Optional single character string naming the outcome.
#' @param allow_dependence Whether repeated study identifiers are accepted.
#' @return A `stream_data_diagnostic` with `valid`, structured `errors` and
#'   `warnings`, resolved `columns`, planned `transformations`, and `summary`.
#' @examples
#' dat <- data.frame(
#'   study = c("A", "B", "C"), year = 2001:2003,
#'   effect = c(-0.20, -0.05, 0.10), variance = c(0.04, 0.05, 0.06)
#' )
#' diagnostic <- validate_stream_data(
#'   dat, yi = "effect", vi = "variance", date = "year",
#'   study_id = "study", measure = "RR"
#' )
#' diagnostic$valid
#' @export
validate_stream_data <- function(data, yi, vi = NULL, sei = NULL, date,
                                 study_id, measure, ni = NULL,
                                 outcome_id = NULL,
                                 allow_dependence = FALSE) {
  x <- validate_and_normalize_stream_data(
    data, yi, vi, sei, date, study_id, measure, ni, outcome_id,
    allow_dependence
  )
  x$normalized <- NULL
  x
}

validate_and_normalize_stream_data <- function(data, yi, vi = NULL,
                                               sei = NULL, date, study_id,
                                               measure, ni = NULL,
                                               outcome_id = NULL,
                                               allow_dependence = FALSE) {
  columns <- selected_stream_columns(yi, vi, sei, date, study_id, ni,
                                     outcome_id)
  errors <- list()
  warnings <- list()

  add_error <- function(code, field, rows = integer(), message) {
    errors[[length(errors) + 1L]] <<- new_stream_issue(
      "error", code, field, rows, message
    )
  }

  add_warning <- function(code, field, rows = integer(), message) {
    warnings[[length(warnings) + 1L]] <<- new_stream_issue(
      "warning", code, field, rows, message
    )
  }

  data_is_frame <- is.data.frame(data)
  if (!data_is_frame) {
    add_error("data_not_data_frame", "data",
              message = "`data` must be a data frame.")
  }

  validate_selector <- function(name, required = FALSE) {
    value <- columns[[name]]
    supplied <- required || !is.null(value)
    valid_selector <- !supplied || is_column_selector(value)
    if (!valid_selector) {
      add_error("column_selector_invalid", name,
                message =
                paste0("`", name, "` must be one non-empty column name."))
    }
    if (data_is_frame && supplied && valid_selector &&
        !(value %in% names(data))) {
      add_error("column_missing", name,
                message =
                paste0("Column `", value, "` named by `", name,
                       "` is not present in `data`."))
    }
  }

  validate_selector("yi", required = TRUE)
  validate_selector("vi")
  validate_selector("sei")
  if (is.null(vi) && is.null(sei)) {
    add_error("uncertainty_required", "vi",
              message =
              "Supply exactly one of `vi` or `sei`.")
  }
  if (!is.null(vi) && !is.null(sei)) {
    add_error("uncertainty_exclusive", "vi",
              message =
              "Supply exactly one of `vi` or `sei`.")
  }
  validate_selector("date", required = TRUE)
  validate_selector("study_id", required = TRUE)

  if (!is_column_selector(measure)) {
    add_error("measure_invalid", "measure",
              message =
              "`measure` must be one non-empty string.")
  }
  validate_selector("ni")
  validate_selector("outcome_id")
  if (!is.logical(allow_dependence) || length(allow_dependence) != 1L ||
      is.na(allow_dependence)) {
    add_error("allow_dependence_invalid", "allow_dependence",
              message =
              "`allow_dependence` must be one non-missing logical value.")
  }

  rows_received <- if (data_is_frame) as.integer(nrow(data)) else 0L
  normalized <- NULL
  transformations <- list()
  dependent <- FALSE

  if (length(errors) == 0L) {
    yi_values <- data[[yi]]
    yi_numeric <- numeric_analytic_values(yi_values)
    yi_bad <- which(!is.finite(yi_numeric))
    if (length(yi_bad) > 0L) {
      add_error(paste0(yi, "_non_finite"), "yi", yi_bad,
                "Effect estimates must be finite numeric values.")
    }

    uncertainty_name <- if (!is.null(vi)) "vi" else "sei"
    uncertainty_values <- data[[columns[[uncertainty_name]]]]
    uncertainty_numeric <- numeric_analytic_values(uncertainty_values)
    uncertainty_bad <- which(!is.finite(uncertainty_numeric) |
                               uncertainty_numeric <= 0)
    if (length(uncertainty_bad) > 0L) {
      uncertainty_code <- if (identical(uncertainty_name, "vi")) {
        paste0(vi, "_non_positive")
      } else {
        "sei_non_positive"
      }
      add_error(uncertainty_code, uncertainty_name,
                uncertainty_bad,
                paste0("`", uncertainty_name,
                       "` values must be finite and strictly positive."))
    }
    normalized_vi <- if (identical(uncertainty_name, "vi")) {
      uncertainty_numeric
    } else {
      uncertainty_numeric ^ 2
    }
    transformations$uncertainty <- if (identical(uncertainty_name, "vi")) {
      list(source = "vi", rule = "identity")
    } else {
      list(source = "sei", rule = "vi = sei^2")
    }

    date_values <- data[[date]]
    date_valid <- rep(FALSE, rows_received)
    normalized_date <- rep(NA_real_, rows_received)
    date_rule <- NULL
    if (is.numeric(date_values)) {
      date_valid <- is.finite(date_values)
      normalized_date <- as.numeric(date_values)
      date_rule <- "identity (numeric years)"
    } else if (inherits(date_values, "Date")) {
      date_valid <- !is.na(date_values)
      normalized_date[date_valid] <- dates_to_decimal_year(date_values[date_valid])
      date_rule <- "decimal year using elapsed days / days in calendar year"
    } else if (is.character(date_values)) {
      iso <- !is.na(date_values) &
        grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date_values)
      parsed <- suppressWarnings(as.Date(date_values[iso]))
      valid_iso <- !is.na(parsed)
      iso_rows <- which(iso)
      date_valid[iso_rows[valid_iso]] <- TRUE
      normalized_date[iso_rows[valid_iso]] <- dates_to_decimal_year(parsed[valid_iso])
      date_rule <- "decimal year using elapsed days / days in calendar year"
    }
    date_bad <- which(!date_valid)
    if (length(date_bad) > 0L) {
      add_error("date_invalid", "date", date_bad,
                "Dates must be finite numeric years, Date values, or strict ISO dates.")
    }
    if (length(date_bad) == 0L) {
      transformations$date <- list(
        original_class = class(date_values),
        source = class(date_values),
        rule = date_rule
      )
    }

    study_values <- data[[study_id]]
    study_missing <- which(is.na(study_values))
    if (length(study_missing) > 0L) {
      add_error("study_id_missing", "study_id", study_missing,
                "Study identifiers must not be missing.")
    }

    ni_values <- if (!is.null(ni)) data[[ni]] else NULL
    ni_numeric <- if (!is.null(ni)) suppressWarnings(as.numeric(ni_values)) else NULL
    if (!is.null(ni)) {
      ni_missing <- which(is.na(ni_values))
      if (length(ni_missing) > 0L) {
        add_warning("ni_incomplete", "ni", ni_missing,
                    "Missing sample sizes are retained.")
      }
      ni_bad <- which(!is.na(ni_values) &
                        (!is.finite(ni_numeric) | ni_numeric <= 0))
      if (length(ni_bad) > 0L) {
        add_error("ni_non_positive", "ni", ni_bad,
                  "Observed sample sizes must be finite and strictly positive.")
      }
    }

    outcome_values <- if (!is.null(outcome_id)) data[[outcome_id]] else NULL
    if (!is.null(outcome_id)) {
      outcome_missing <- which(is.na(outcome_values))
      if (length(outcome_missing) > 0L) {
        add_error("outcome_id_missing", "outcome_id", outcome_missing,
                  "Outcome identifiers must not be missing.")
      }
      if (length(outcome_missing) == 0L &&
          length(unique(outcome_values)) != 1L) {
        add_error("multiple_outcomes", "outcome_id", seq_len(rows_received),
                  "One call may contain only one outcome.")
      }
    }

    observed_study <- !is.na(study_values)
    duplicate_rows <- which(observed_study &
                              (duplicated(study_values) |
                                 duplicated(study_values, fromLast = TRUE)))
    if (length(duplicate_rows) > 0L) {
      dependent <- TRUE
      if (isTRUE(allow_dependence)) {
        add_warning("dependence_allowed", "study_id", duplicate_rows,
                    "Repeated study identifiers were accepted by explicit opt-in.")
      } else {
        add_error("dependent_estimates", "study_id", duplicate_rows,
                  "Repeated study identifiers require `allow_dependence = TRUE`.")
      }
    }

    if (length(errors) == 0L) {
      normalized <- list(
        yi = yi_numeric,
        vi = normalized_vi,
        date = normalized_date,
        study_id = study_values,
        ni = ni_numeric,
        outcome_id = outcome_values
      )
    }
  }

  valid <- length(errors) == 0L
  new_stream_diagnostic(
    errors = errors,
    warnings = warnings,
    columns = columns,
    transformations = transformations,
    summary = list(
      rows_received = rows_received,
      rows_used = if (valid) rows_received else 0L,
      measure = measure,
      dependent = dependent
    ),
    normalized = normalized
  )
}

#' Construct an evidence stream from tabular study data
#'
#' Validates and normalizes a table containing one effect estimate per row,
#' fits a meta-analysis with [metafor::rma()], and returns an
#' [evidence_stream()] with an auditable tabular provenance record.
#'
#' @param data A data frame containing one effect estimate per row.
#' @param yi,date,study_id Single character strings naming the effect,
#'   publication-time, and study-identifier columns.
#' @param vi,sei Exactly one single character string naming a variance or
#'   standard-error column.
#' @param measure A single effect-measure label accepted by [metafor::rma()].
#' @param ni Optional single character string naming sample sizes.
#' @param outcome_id Optional single character string naming the outcome.
#' @param method,test Single non-empty strings passed to [metafor::rma()].
#' @param allow_dependence Whether repeated study identifiers are accepted.
#' @return A `staleness_stream` produced by [evidence_stream()] with tabular
#'   provenance.
#' @examples
#' dat <- data.frame(
#'   study = c("A", "B", "C"), year = 2001:2003,
#'   effect = c(-0.20, -0.05, 0.10), variance = c(0.04, 0.05, 0.06)
#' )
#' stream <- stream_from_data(
#'   dat, yi = "effect", vi = "variance", date = "year",
#'   study_id = "study", measure = "RR"
#' )
#' @export
stream_from_data <- function(data, yi, vi = NULL, sei = NULL, date,
                             study_id, measure, ni = NULL,
                             outcome_id = NULL, method = "REML", test = "z",
                             allow_dependence = FALSE) {
  checked <- validate_and_normalize_stream_data(
    data, yi, vi, sei, date, study_id, measure, ni, outcome_id,
    allow_dependence
  )

  add_constructor_error <- function(field, message) {
    checked$errors[[length(checked$errors) + 1L]] <<- new_stream_issue(
      "error", paste0(field, "_invalid"), field, message = message
    )
  }
  if (!is_column_selector(method)) {
    add_constructor_error("method", "`method` must be one non-empty string.")
  }
  if (!is_column_selector(test)) {
    add_constructor_error("test", "`test` must be one non-empty string.")
  }
  checked$valid <- length(checked$errors) == 0L
  if (!checked$valid) stop_stream_diagnostic(checked)
  x <- checked$normalized
  fit_args <- list(yi = x$yi, vi = x$vi, measure = measure,
                   method = method, test = test)
  if (!is.null(x$ni)) fit_args$ni <- x$ni
  ma <- tryCatch(
    do.call(metafor::rma, fit_args),
    error = function(error) {
      stop("stream_from_data(): ", conditionMessage(error), call. = FALSE)
    }
  )
  if (!is.null(x$ni) && is.null(ma$ni)) ma$ni <- x$ni

  stream <- evidence_stream(ma, date = x$date, study_id = x$study_id,
                            allow_dependence = allow_dependence)
  normalized_outcome <- if (is.null(x$outcome_id)) NULL else x$outcome_id[[1L]]
  checked$provenance <- list(
    constructor = "stream_from_data",
    columns = checked$columns,
    measure = measure,
    outcome = normalized_outcome,
    date = checked$transformations$date,
    uncertainty = checked$transformations$uncertainty,
    method = method,
    test = test,
    rows_received = nrow(data),
    rows_used = nrow(data),
    ni_available = if (is.null(x$ni)) 0L else sum(is.finite(x$ni)),
    dependence_detected = anyDuplicated(x$study_id) > 0L,
    allow_dependence = allow_dependence,
    call = match.call()
  )
  stream$provenance <- list(tabular = checked$provenance)
  stream
}
