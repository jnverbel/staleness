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

is_column_selector <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

is_stream_numeric_vector <- function(x, rows) {
  is.numeric(x) && is.null(dim(x)) && length(x) == rows
}

supported_stream_measures <- c(
  "RR", "OR", "PETO", "RD", "AS", "PHI", "ZPHI", "YUQ", "YUY",
  "RTET", "ZTET", "PBIT", "OR2D", "OR2DN", "OR2DL", "MPRD", "MPRR",
  "MPOR", "MPORC", "MPPETO", "MPORM", "IRR", "IRD", "IRSD", "MD",
  "SMD", "SMDH", "SMD1", "SMD1H", "ROM", "VR", "CVR", "RPB", "ZPB",
  "RBIS", "ZBIS", "D2OR", "D2ORN", "D2ORL", "COR", "UCOR", "ZCOR",
  "PCOR", "ZPCOR", "SPCOR", "ZSPCOR", "R2", "ZR2", "R2F", "ZR2F",
  "PR", "PLN", "PLO", "PRZ", "PAS", "PFT", "IR", "IRLN", "IRS",
  "IRFT", "MN", "SMN", "MNLN", "SDLN", "CVLN", "MC", "SMCC",
  "SMCR", "SMCRH", "SMCRP", "SMCRPH", "CLESCN", "AUCCN", "ROMC",
  "VRC", "CVRC", "ARAW", "AHW", "ABT", "REH", "CLES", "CLESN",
  "AUC", "AUCN", "HR", "HD", "GEN"
)

# GENQ and GENQM are valid metafor methods only when custom weights are
# supplied. The tabular constructor deliberately exposes no weights or `...`,
# so listing them as supported would guarantee a later fitting error.
supported_stream_methods <- c(
  "FE", "EE", "CE", "HS", "HSk", "HE", "CO", "VC", "DL", "DLIT",
  "SJ", "SJIT", "PM", "MP", "PMM", "ML", "REML", "EB"
)

supported_stream_tests <- c("z", "t", "knha", "hksj", "adhoc")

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
#' @param data A data frame containing one effect estimate per row (at least
#'   two rows, since a meta-analysis and its snapshots cannot be fitted from
#'   fewer).
#' @param yi,study_id Single character strings naming the effect and
#'   study-identifier columns.
#' @param date A single character string naming a column of numeric years,
#'   `Date` values, or strict ISO `YYYY-MM-DD` text.
#' @param vi,sei Exactly one single character string naming a variance or
#'   standard-error column. The selected effect and uncertainty columns must
#'   be one-dimensional numeric vectors with exactly one value per data row.
#' @param measure A single effect-measure label accepted by [metafor::rma()].
#'   Values in `yi` must already be effect estimates on that declared
#'   metafor analysis scale; this function does not calculate or transform
#'   effect sizes from arm-level data.
#' @param ni Optional single character string naming a numeric sample-size
#'   vector. Missing values are retained; observed values must be finite and
#'   strictly positive.
#' @param outcome_id Optional single character string naming the outcome.
#' @param allow_dependence Whether repeated study identifiers are accepted.
#' @return A `stream_data_diagnostic`. Its `errors` and `warnings` are lists of
#'   issues with stable semantic `code`, the actual source column in `field`
#'   for row issues (or the argument name for structural issues), all
#'   affected one-based `rows`, total `count`, `level`, and `message`; rendered
#'   condition messages show at most the first ten rows. `columns` records the
#'   selector mapping and `transformations` records uncertainty/date rules.
#'   `summary` always contains `rows_received`, `rows_used`, `measure`,
#'   `outcome`, `ni_available` (the count of non-missing values when the
#'   selected sample-size column is a valid numeric row vector, otherwise
#'   zero), and `dependent`, including for invalid input.
#'
#' @details Numeric dates are already years and are retained. `Date` and strict
#'   ISO `YYYY-MM-DD` text are converted to decimal years using elapsed days
#'   divided by the actual number of days in that calendar year. Ambiguous or
#'   impossible text dates, date-times, and mixed representations are invalid.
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

#' @export
print.stream_data_diagnostic <- function(x, ...) {
  cat("<stream_data_diagnostic>\n")
  cat("  valid  :", x$valid, "\n")
  cat("  rows   :", x$summary$rows_used, "usable of",
      x$summary$rows_received, "received\n")
  cat("  measure:", if (is.character(x$summary$measure) &&
                         length(x$summary$measure) == 1L &&
                         !is.na(x$summary$measure)) x$summary$measure else "<invalid>",
      "\n")
  if (!is.null(x$summary$outcome)) {
    cat("  outcome:", as.character(x$summary$outcome), "\n")
  }
  cat("  issues :", length(x$errors), "error(s),",
      length(x$warnings), "warning(s)\n")
  for (issue in x$errors) {
    cat("  [error]  ", format_stream_issue(issue), "\n")
  }
  for (issue in x$warnings) {
    cat("  [warning]", format_stream_issue(issue), "\n")
  }
  invisible(x)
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
  summary_outcome <- NULL
  ni_available <- 0L

  if (length(errors) == 0L) {
    if (rows_received < 2L) {
      add_error(
        "insufficient_rows", "data", seq_len(rows_received),
        "`data` must contain at least 2 rows to fit a meta-analysis and build an evidence stream."
      )
    }
    if (rows_received == 0L) {
      if (!(measure %in% supported_stream_measures)) {
        add_error("measure_unsupported", "measure",
                  message =
                  "`measure` is not supported by the tabular metafor route.")
      }
      return(new_stream_diagnostic(
        errors = errors,
        warnings = warnings,
        columns = columns,
        transformations = transformations,
        summary = list(
          rows_received = rows_received,
          rows_used = 0L,
          measure = measure,
          outcome = summary_outcome,
          ni_available = ni_available,
          dependent = dependent
        ),
        normalized = NULL
      ))
    }
    yi_values <- data[[yi]]
    yi_numeric <- NULL
    if (!is_stream_numeric_vector(yi_values, rows_received)) {
      add_error("effect_not_numeric", yi, seq_len(rows_received),
                "Effect estimates must be a one-dimensional numeric vector with one value per row.")
    } else {
      yi_numeric <- as.numeric(yi_values)
      yi_bad <- which(!is.finite(yi_numeric))
      if (length(yi_bad) > 0L) {
        add_error("effect_non_finite", yi, yi_bad,
                  "Effect estimates must be finite numeric values.")
      }
    }

    uncertainty_name <- if (!is.null(vi)) "vi" else "sei"
    uncertainty_column <- columns[[uncertainty_name]]
    uncertainty_values <- data[[uncertainty_column]]
    uncertainty_numeric <- NULL
    uncertainty_semantic <- if (identical(uncertainty_name, "vi")) {
      "variance"
    } else {
      "standard_error"
    }
    if (!is_stream_numeric_vector(uncertainty_values, rows_received)) {
      add_error(paste0(uncertainty_semantic, "_not_numeric"),
                uncertainty_column, seq_len(rows_received),
                paste0("`", uncertainty_name,
                       "` must be a one-dimensional numeric vector with one value per row."))
    } else {
      uncertainty_numeric <- as.numeric(uncertainty_values)
      uncertainty_non_finite <- which(!is.finite(uncertainty_numeric))
      if (length(uncertainty_non_finite) > 0L) {
        add_error(paste0(uncertainty_semantic, "_non_finite"),
                  uncertainty_column, uncertainty_non_finite,
                  paste0("`", uncertainty_name, "` values must be finite."))
      }
      uncertainty_non_positive <- which(is.finite(uncertainty_numeric) &
                                          uncertainty_numeric <= 0)
      if (length(uncertainty_non_positive) > 0L) {
        add_error(paste0(uncertainty_semantic, "_non_positive"),
                  uncertainty_column, uncertainty_non_positive,
                  paste0("`", uncertainty_name,
                         "` values must be strictly positive."))
      }
    }
    normalized_vi <- if (identical(uncertainty_name, "vi")) {
      uncertainty_numeric
    } else {
      uncertainty_numeric ^ 2
    }
    if (!is.null(normalized_vi) && identical(uncertainty_name, "sei")) {
      valid_se <- is.finite(uncertainty_numeric) & uncertainty_numeric > 0
      derived_non_finite <- which(valid_se & !is.finite(normalized_vi))
      if (length(derived_non_finite) > 0L) {
        add_error("variance_non_finite", uncertainty_column,
                  derived_non_finite,
                  "Squaring the standard error must produce a finite variance.")
      }
      derived_non_positive <- which(valid_se & is.finite(normalized_vi) &
                                      normalized_vi <= 0)
      if (length(derived_non_positive) > 0L) {
        add_error("variance_non_positive", uncertainty_column,
                  derived_non_positive,
                  "Squaring the standard error must produce a strictly positive variance.")
      }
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
      add_error("date_invalid", date, date_bad,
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
      add_error("study_id_missing", study_id, study_missing,
                "Study identifiers must not be missing.")
    }

    ni_values <- if (!is.null(ni)) data[[ni]] else NULL
    ni_numeric <- NULL
    if (!is.null(ni)) {
      if (!is_stream_numeric_vector(ni_values, rows_received)) {
        add_error("ni_not_numeric", ni, seq_len(rows_received),
                  "Sample sizes must be a one-dimensional numeric vector with one value per row.")
      } else {
        ni_numeric <- as.numeric(ni_values)
        ni_missing <- which(is.na(ni_numeric))
        ni_available <- as.integer(sum(!is.na(ni_numeric)))
        if (length(ni_missing) > 0L) {
          add_warning("ni_incomplete", ni, ni_missing,
                      "Missing sample sizes are retained.")
        }
        ni_non_finite <- which(!is.na(ni_numeric) & !is.finite(ni_numeric))
        if (length(ni_non_finite) > 0L) {
          add_error("ni_non_finite", ni, ni_non_finite,
                    "Observed sample sizes must be finite.")
        }
        ni_non_positive <- which(is.finite(ni_numeric) & ni_numeric <= 0)
        if (length(ni_non_positive) > 0L) {
          add_error("ni_non_positive", ni, ni_non_positive,
                    "Observed sample sizes must be strictly positive.")
        }
      }
    }

    outcome_values <- if (!is.null(outcome_id)) data[[outcome_id]] else NULL
    if (!is.null(outcome_id)) {
      outcome_missing <- which(is.na(outcome_values))
      if (length(outcome_missing) > 0L) {
        add_error("outcome_id_missing", outcome_id, outcome_missing,
                  "Outcome identifiers must not be missing.")
      }
      if (length(outcome_missing) == 0L &&
          length(unique(outcome_values)) != 1L) {
        add_error("multiple_outcomes", outcome_id, seq_len(rows_received),
                  "One call may contain only one outcome.")
      } else if (length(outcome_missing) == 0L) {
        summary_outcome <- outcome_values[[1L]]
      }
    }

    observed_study <- !is.na(study_values)
    duplicate_rows <- which(observed_study &
                              (duplicated(study_values) |
                                 duplicated(study_values, fromLast = TRUE)))
    if (length(duplicate_rows) > 0L) {
      dependent <- TRUE
      if (isTRUE(allow_dependence)) {
        add_warning("dependence_allowed", study_id, duplicate_rows,
                    "Repeated study identifiers were accepted by explicit opt-in.")
      } else {
        add_error("dependent_estimates", study_id, duplicate_rows,
                  "Repeated study identifiers require `allow_dependence = TRUE`.")
      }
    }

    if (!(measure %in% supported_stream_measures)) {
      add_error("measure_unsupported", "measure",
                message =
                "`measure` is not supported by the tabular metafor route.")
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
      outcome = summary_outcome,
      ni_available = ni_available,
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
#' @param data A data frame containing one effect estimate per row (at least
#'   two rows, since a meta-analysis and its snapshots cannot be fitted from
#'   fewer).
#' @param yi,study_id Single character strings naming the effect and
#'   study-identifier columns.
#' @param date A single character string naming a column of numeric years,
#'   `Date` values, or strict ISO `YYYY-MM-DD` text.
#' @param vi,sei Exactly one single character string naming a variance or
#'   standard-error column. The selected effect and uncertainty columns must
#'   be one-dimensional numeric vectors with exactly one value per data row.
#' @param measure A single effect-measure label accepted by [metafor::rma()].
#'   Values in `yi` must already be effect estimates on that declared
#'   metafor analysis scale; effect-size calculation is out of scope.
#' @param ni Optional single character string naming a numeric sample-size
#'   vector. Missing values are retained; observed values must be finite and
#'   strictly positive.
#' @param outcome_id Optional single character string naming the outcome.
#' @param method,test Single supported strings passed to [metafor::rma()].
#'   Supported methods are `FE`, `EE`, `CE`, `HS`, `HSk`, `HE`, `CO`, `VC`,
#'   `DL`, `DLIT`, `SJ`, `SJIT`, `PM`, `MP`, `PMM`, `ML`, `REML`, and `EB`.
#'   `GENQ` and `GENQM` are excluded because they require custom weights, which
#'   this no-`...` constructor does not accept. Supported tests are `z`, `t`,
#'   `knha`, `hksj`, and `adhoc` (case-insensitive, as in `metafor`).
#' @param allow_dependence Whether repeated study identifiers are accepted.
#' @return A `staleness_stream` produced by [evidence_stream()] with tabular
#'   provenance.
#'
#' @details Validation uses the diagnostic contract documented by
#'   [validate_stream_data()]. Invalid input raises a `stream_data_error` that
#'   carries the complete diagnostic and no model is fitted. Numeric dates are
#'   retained as years; `Date` and strict ISO text use the same leap-aware
#'   decimal-year conversion described there. The supported measure, method,
#'   and test tables were verified against `metafor` 5.0-1, the package's
#'   declared minimum version.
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

  add_constructor_error <- function(code, field, message) {
    checked$errors[[length(checked$errors) + 1L]] <<- new_stream_issue(
      "error", code, field, message = message
    )
  }
  if (!is_column_selector(method)) {
    add_constructor_error("method_invalid", "method",
                          "`method` must be one non-empty string.")
  } else if (!(method %in% supported_stream_methods)) {
    add_constructor_error("method_unsupported", "method",
                          "`method` is not supported by this no-`...` constructor.")
  }
  if (!is_column_selector(test)) {
    add_constructor_error("test_invalid", "test",
                          "`test` must be one non-empty string.")
  } else if (!(tolower(test) %in% supported_stream_tests)) {
    add_constructor_error("test_unsupported", "test",
                          "`test` is not supported by metafor::rma().")
  }
  checked$valid <- length(checked$errors) == 0L
  if (!checked$valid) checked$summary$rows_used <- 0L
  if (!checked$valid) {
    checked$normalized <- NULL
    stop_stream_diagnostic(checked)
  }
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
