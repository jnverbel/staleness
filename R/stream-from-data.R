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

  add_error <- function(code, field, message) {
    errors[[length(errors) + 1L]] <<- new_stream_issue(
      "error", code, field, message = message
    )
  }

  data_is_frame <- is.data.frame(data)
  if (!data_is_frame) {
    add_error("data_not_data_frame", "data", "`data` must be a data frame.")
  }

  validate_selector <- function(name, required = FALSE) {
    value <- columns[[name]]
    supplied <- required || !is.null(value)
    valid_selector <- !supplied || is_column_selector(value)
    if (!valid_selector) {
      add_error("column_selector_invalid", name,
                paste0("`", name, "` must be one non-empty column name."))
    }
    if (data_is_frame && supplied && valid_selector &&
        !(value %in% names(data))) {
      add_error("column_missing", name,
                paste0("Column `", value, "` named by `", name,
                       "` is not present in `data`."))
    }
  }

  validate_selector("yi", required = TRUE)
  validate_selector("vi")
  validate_selector("sei")
  if (is.null(vi) && is.null(sei)) {
    add_error("uncertainty_required", "vi",
              "Supply exactly one of `vi` or `sei`.")
  }
  if (!is.null(vi) && !is.null(sei)) {
    add_error("uncertainty_exclusive", "vi",
              "Supply exactly one of `vi` or `sei`.")
  }
  validate_selector("date", required = TRUE)
  validate_selector("study_id", required = TRUE)

  if (!is_column_selector(measure)) {
    add_error("measure_invalid", "measure",
              "`measure` must be one non-empty string.")
  }
  validate_selector("ni")
  validate_selector("outcome_id")
  if (!is.logical(allow_dependence) || length(allow_dependence) != 1L ||
      is.na(allow_dependence)) {
    add_error("allow_dependence_invalid", "allow_dependence",
              "`allow_dependence` must be one non-missing logical value.")
  }

  rows_received <- if (data_is_frame) as.integer(nrow(data)) else 0L
  valid <- length(errors) == 0L
  new_stream_diagnostic(
    errors = errors,
    warnings = list(),
    columns = columns,
    transformations = list(),
    summary = list(
      rows_received = rows_received,
      rows_used = if (valid) rows_received else 0L,
      measure = measure
    ),
    normalized = if (valid) {
      list(
        data = data,
        yi = data[[yi]],
        vi = if (!is.null(vi)) data[[vi]] else NULL,
        sei = if (!is.null(sei)) data[[sei]] else NULL,
        date = data[[date]],
        study_id = data[[study_id]],
        ni = if (!is.null(ni)) data[[ni]] else NULL,
        outcome_id = if (!is.null(outcome_id)) data[[outcome_id]] else NULL,
        measure = measure,
        allow_dependence = allow_dependence
      )
    } else {
      NULL
    }
  )
}
