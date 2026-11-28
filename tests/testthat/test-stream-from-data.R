stream_table <- function() {
  data.frame(
    effect = c(log(0.80), log(0.74), log(0.70), log(0.67)),
    variance = c(0.04, 0.03, 0.025, 0.02),
    published = 2018:2021,
    trial = paste0("T", 1:4),
    n = c(120, 150, 180, 210),
    outcome = "mortality",
    stringsAsFactors = FALSE
  )
}

test_that("validate_stream_data returns a compact structured diagnostic", {
  d <- stream_table()
  x <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n",
    outcome_id = "outcome"
  )

  expect_s3_class(x, "stream_data_diagnostic")
  expect_true(x$valid)
  expect_length(x$errors, 0)
  expect_named(x$columns,
               c("yi", "vi", "sei", "date", "study_id", "ni", "outcome_id"))
  expect_equal(x$summary$rows_received, 4L)
  expect_equal(x$summary$rows_used, 4L)
  expect_equal(x$summary$measure, "RR")
  expect_equal(x$summary$outcome, "mortality")
  expect_equal(x$summary$ni_available, 4L)
  expect_false(x$summary$dependent)
  expect_false(any(vapply(x, identical, logical(1), d)))
})

test_that("diagnostic summaries report outcome and sample-size availability", {
  d <- stream_table()
  absent <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  d$n[2] <- NA_real_
  partial <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n",
    outcome_id = "outcome"
  )
  d$variance[3] <- 0
  invalid <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n",
    outcome_id = "outcome"
  )

  expected_names <- c("rows_received", "rows_used", "measure", "outcome",
                      "ni_available", "dependent")
  expect_named(absent$summary, expected_names)
  expect_null(absent$summary$outcome)
  expect_equal(absent$summary$ni_available, 0L)
  expect_named(partial$summary, expected_names)
  expect_equal(partial$summary$outcome, "mortality")
  expect_equal(partial$summary$ni_available, 3L)
  expect_named(invalid$summary, expected_names)
  expect_equal(invalid$summary$outcome, "mortality")
  expect_equal(invalid$summary$ni_available, 3L)
  expect_equal(invalid$summary$rows_used, 0L)
})

test_that("unsupported measures are structured validation errors", {
  x <- validate_stream_data(
    stream_table(), yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "not-a-measure", ni = "n",
    outcome_id = "outcome"
  )

  expect_false(x$valid)
  issue <- x$errors[[match(
    "measure_unsupported", vapply(x$errors, `[[`, "", "code")
  )]]
  expect_equal(issue$field, "measure")
  expect_equal(x$summary$outcome, "mortality")
  expect_equal(x$summary$ni_available, 4L)
  expect_equal(x$summary$rows_used, 0L)
})

test_that("constructor accepts a supported measure and rejects an unsupported one before fitting", {
  supported <- stream_from_data(
    stream_table(), yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", method = "FE"
  )
  unsupported <- expect_error(
    stream_from_data(
      stream_table(), yi = "effect", vi = "variance", date = "published",
      study_id = "trial", measure = "not-a-measure", method = "FE"
    ),
    class = "stream_data_error"
  )

  expect_s3_class(supported, "staleness_stream")
  expect_identical(supported$measure, "RR")
  expect_identical(unsupported$diagnostic$errors[[1L]]$code,
                   "measure_unsupported")
  expect_false(grepl("^stream_from_data\\(\\):",
                     conditionMessage(unsupported)))
})

test_that("structural mistakes are returned as coded diagnostics", {
  d <- stream_table()
  neither <- validate_stream_data(
    d, yi = "effect", date = "published", study_id = "trial", measure = "RR"
  )
  both <- validate_stream_data(
    d, yi = "effect", vi = "variance", sei = "variance",
    date = "published", study_id = "trial", measure = "RR"
  )
  absent <- validate_stream_data(
    d, yi = "not_there", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )

  expect_false(neither$valid)
  expect_true(any(vapply(neither$errors, `[[`, "", "code") ==
                    "uncertainty_required"))
  expect_true(any(vapply(both$errors, `[[`, "", "code") ==
                    "uncertainty_exclusive"))
  expect_true(any(vapply(absent$errors, `[[`, "", "code") ==
                    "column_missing"))
})

test_that("every invalid structural input leaves no rows usable", {
  cases <- list(
    list(
      name = "non-data-frame data",
      args = list(
        data = list(), yi = "effect", vi = "variance", date = "published",
        study_id = "trial", measure = "RR"
      ),
      code = "data_not_data_frame"
    ),
    list(
      name = "empty required selector",
      args = list(
        data = stream_table(), yi = "", vi = "variance", date = "published",
        study_id = "trial", measure = "RR"
      ),
      code = "column_selector_invalid"
    ),
    list(
      name = "non-scalar required selector",
      args = list(
        data = stream_table(), yi = "effect", vi = "variance",
        date = c("published", "effect"), study_id = "trial", measure = "RR"
      ),
      code = "column_selector_invalid"
    ),
    list(
      name = "non-scalar measure",
      args = list(
        data = stream_table(), yi = "effect", vi = "variance",
        date = "published", study_id = "trial", measure = c("RR", "OR")
      ),
      code = "measure_invalid"
    ),
    list(
      name = "non-logical allow_dependence",
      args = list(
        data = stream_table(), yi = "effect", vi = "variance",
        date = "published", study_id = "trial", measure = "RR",
        allow_dependence = "TRUE"
      ),
      code = "allow_dependence_invalid"
    )
  )

  for (case in cases) {
    x <- do.call(validate_stream_data, case$args)
    codes <- vapply(x$errors, `[[`, "", "code")

    expect_false(x$valid, info = case$name)
    expect_true(case$code %in% codes, info = case$name)
    expect_equal(x$summary$rows_used, 0L, info = case$name)
  }
})

test_that("required analytic values are checked by row without dropping", {
  d <- stream_table()
  d$effect[c(2, 4)] <- c(NA_real_, Inf)
  d$variance[3] <- 0
  d$trial[1] <- NA_character_

  x <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )

  codes <- vapply(x$errors, `[[`, "", "code")
  expect_true(all(c("effect_non_finite", "variance_non_positive",
                    "study_id_missing") %in% codes))
  effect_issue <- x$errors[[match("effect_non_finite", codes)]]
  expect_equal(effect_issue$rows, c(2L, 4L))
  expect_equal(effect_issue$count, 2L)
  expect_equal(effect_issue$field, "effect")
  variance_issue <- x$errors[[match("variance_non_positive", codes)]]
  expect_equal(variance_issue$field, "variance")
  expect_equal(x$summary$rows_used, 0L)
})

test_that("optional sample sizes may be missing but observed values are positive", {
  d <- stream_table()
  d$n[2] <- NA_real_
  ok <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n"
  )
  d$n[3] <- -1
  bad <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n"
  )

  expect_true(ok$valid)
  expect_true(any(vapply(ok$warnings, `[[`, "", "code") == "ni_incomplete"))
  expect_false(bad$valid)
  expect_true(any(vapply(bad$errors, `[[`, "", "code") == "ni_non_positive"))
})

test_that("Date and strict ISO input become leap-aware decimal years", {
  d <- stream_table()
  d$published <- as.Date(c("2020-01-01", "2020-07-02",
                           "2020-12-31", "2021-01-01"))
  date_diag <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  d$published <- format(d$published, "%Y-%m-%d")
  iso_diag <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )

  expect_true(date_diag$valid)
  expect_true(iso_diag$valid)
  expect_equal(date_diag$transformations$date$rule,
               "decimal year using elapsed days / days in calendar year")
  expect_equal(iso_diag$transformations$date$rule,
               date_diag$transformations$date$rule)

  date_values <- staleness:::validate_and_normalize_stream_data(
    transform(stream_table(),
              published = as.Date(c("2020-01-01", "2020-07-02",
                                    "2020-12-31", "2021-01-01"))),
    yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )$normalized$date
  iso_values <- staleness:::validate_and_normalize_stream_data(
    transform(stream_table(),
              published = c("2020-01-01", "2020-07-02",
                            "2020-12-31", "2021-01-01")),
    yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )$normalized$date
  expect_equal(date_values,
               c(2020, 2020 + 183 / 366, 2020 + 365 / 366, 2021))
  expect_equal(iso_values, date_values)
  expect_true(all(diff(date_values) > 0))
})

test_that("ambiguous and impossible character dates are rejected", {
  d <- stream_table()
  d$published <- c("2020-01-01", "03/04/2021", "2022-02-30", "2023-01-01")
  x <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  expect_false(x$valid)
  expect_true(any(vapply(x$errors, `[[`, "", "code") == "date_invalid"))
})

test_that("one call contains one outcome", {
  d <- stream_table()
  d$outcome[4] <- "hospitalisation"
  x <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", outcome_id = "outcome"
  )
  expect_false(x$valid)
  expect_true(any(vapply(x$errors, `[[`, "", "code") == "multiple_outcomes"))
})

test_that("dependence requires an explicit opt-in and remains visible", {
  d <- stream_table()
  d$trial[2] <- d$trial[1]
  refused <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  allowed <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", allow_dependence = TRUE
  )
  expect_true(any(vapply(refused$errors, `[[`, "", "code") ==
                    "dependent_estimates"))
  expect_true(allowed$valid)
  expect_true(allowed$summary$dependent)
  expect_true(any(vapply(allowed$warnings, `[[`, "", "code") ==
                    "dependence_allowed"))
})

test_that("analytic columns reject factors and non-numeric values", {
  cases <- list(
    list(column = "effect", route = "vi", value = factor(c("1", "2", "3", "4")),
         code = "effect_not_numeric"),
    list(column = "effect", route = "vi", value = c("a", "b", "c", "d"),
         code = "effect_not_numeric"),
    list(column = "variance", route = "vi", value = factor(c("1", "2", "3", "4")),
         code = "variance_not_numeric"),
    list(column = "variance", route = "vi", value = c("a", "b", "c", "d"),
         code = "variance_not_numeric"),
    list(column = "standard_error", route = "sei",
         value = factor(c("1", "2", "3", "4")),
         code = "standard_error_not_numeric"),
    list(column = "standard_error", route = "sei",
         value = c("a", "b", "c", "d"),
         code = "standard_error_not_numeric")
  )

  for (case in cases) {
    d <- stream_table()
    d[[case$column]] <- case$value
    args <- list(
      data = d, yi = "effect", date = "published", study_id = "trial",
      measure = "RR"
    )
    args[[case$route]] <- case$column
    x <- do.call(validate_stream_data, args)

    expect_false(x$valid, info = paste(case$column, class(case$value)[1L]))
    expect_true(case$code %in% vapply(x$errors, `[[`, "", "code"),
                info = paste(case$column, class(case$value)[1L]))
  }
})

test_that("analytic inputs must be one-dimensional numeric row vectors", {
  matrix_cases <- list(
    list(column = "effect", route = "vi", code = "effect_not_numeric"),
    list(column = "variance", route = "vi", code = "variance_not_numeric"),
    list(column = "standard_error", route = "sei",
         code = "standard_error_not_numeric"),
    list(column = "n", route = "ni", code = "ni_not_numeric")
  )

  for (case in matrix_cases) {
    d <- stream_table()
    d[[case$column]] <- I(matrix(rep(seq_len(nrow(d)), 2L), nrow = nrow(d)))
    args <- list(
      data = d, yi = "effect", vi = "variance", date = "published",
      study_id = "trial", measure = "RR"
    )
    if (identical(case$route, "sei")) {
      args$vi <- NULL
      args$sei <- case$column
    } else if (identical(case$route, "ni")) {
      args$ni <- case$column
    } else {
      args[[case$route]] <- case$column
    }

    err <- expect_error(do.call(stream_from_data, args),
                        class = "stream_data_error")
    expect_true(case$code %in%
                  vapply(err$diagnostic$errors, `[[`, "", "code"),
                info = case$column)
  }
})

test_that("sample sizes are never coerced from factor or character", {
  for (value in list(factor(c("120", "150", "180", "210")),
                     c("120", "150", "180", "210"))) {
    d <- stream_table()
    d$n <- value
    err <- expect_error(
      stream_from_data(
        d, yi = "effect", vi = "variance", date = "published",
        study_id = "trial", measure = "RR", ni = "n"
      ),
      class = "stream_data_error"
    )
    expect_true("ni_not_numeric" %in%
                  vapply(err$diagnostic$errors, `[[`, "", "code"))
  }
})

test_that("squaring standard errors cannot create invalid variances", {
  for (bad_se in c(1e200, 1e-200)) {
    d <- stream_table()
    d$standard_error <- rep(bad_se, nrow(d))
    err <- expect_error(
      stream_from_data(
        d, yi = "effect", sei = "standard_error", date = "published",
        study_id = "trial", measure = "RR"
      ),
      class = "stream_data_error"
    )
    expect_true(any(vapply(err$diagnostic$errors, `[[`, "", "code") %in%
                      c("variance_non_finite", "variance_non_positive")))
    expect_equal(err$diagnostic$errors[[length(err$diagnostic$errors)]]$field,
                 "standard_error")
  }
})

test_that("sei values are squared in the private normalized payload", {
  d <- stream_table()
  d$standard_error <- c(0.1, 0.2, 0.3, 0.4)

  x <- staleness:::validate_and_normalize_stream_data(
    d, yi = "effect", sei = "standard_error", date = "published",
    study_id = "trial", measure = "RR"
  )

  expect_true(x$valid)
  expect_equal(x$normalized$vi, c(0.01, 0.04, 0.09, 0.16))
  expect_equal(x$transformations$uncertainty,
               list(source = "sei", rule = "vi = sei^2"))
})

test_that("stream_from_data is equivalent to the manual metafor route", {
  d <- stream_table()
  direct <- stream_from_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n", method = "FE"
  )
  ma <- metafor::rma(yi = d$effect, vi = d$variance, ni = d$n,
                     measure = "RR", method = "FE", test = "z")
  manual <- evidence_stream(ma, date = d$published, study_id = d$trial)

  fields <- c("yi", "vi", "ni", "date", "study_id", "dependent",
              "measure", "method", "test", "weighted", "tau2_fix", "k")
  expect_equal(direct[fields], manual[fields])
  direct_snapshot <- snapshot_at(direct, 2020)
  manual_snapshot <- snapshot_at(manual, 2020)
  snapshot_fields <- c("beta", "se", "pval", "tau2", "k", "measure",
                       "method", "test")
  expect_equal(direct_snapshot[snapshot_fields],
               manual_snapshot[snapshot_fields], tolerance = 1e-12)
  expect_equal(eligibility(direct), eligibility(manual))
})

test_that("sei and vi routes create equivalent streams", {
  d <- stream_table()
  d$se <- sqrt(d$variance)
  by_vi <- stream_from_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  by_se <- stream_from_data(
    d, yi = "effect", sei = "se", date = "published",
    study_id = "trial", measure = "RR"
  )
  expect_equal(by_se$vi, by_vi$vi, tolerance = 1e-15)
})

test_that("tabular provenance pins the vi and Date route", {
  d <- stream_table()
  d$published <- as.Date(c("2018-02-01", "2019-03-01", "2020-04-01",
                           "2021-05-01"))
  s <- stream_from_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n",
    outcome_id = "outcome", method = "FE", test = "t"
  )
  p <- s$provenance$tabular

  expect_named(
    p,
    c("constructor", "columns", "measure", "outcome", "date",
      "uncertainty", "method", "test", "rows_received", "rows_used",
      "ni_available", "dependence_detected", "allow_dependence", "call")
  )
  expect_identical(p$constructor, "stream_from_data")
  expect_identical(
    p$columns,
    list(
      yi = "effect", vi = "variance", sei = NULL, date = "published",
      study_id = "trial", ni = "n", outcome_id = "outcome"
    )
  )
  expect_identical(p$measure, "RR")
  expect_identical(p$outcome, "mortality")
  expect_named(p$date, c("original_class", "source", "rule"))
  expect_identical(p$date$original_class, "Date")
  expect_identical(p$date$source, "Date")
  expect_identical(
    p$date$rule,
    "decimal year using elapsed days / days in calendar year"
  )
  expect_named(p$uncertainty, c("source", "rule"))
  expect_identical(p$uncertainty$source, "vi")
  expect_identical(p$uncertainty$rule, "identity")
  expect_identical(p$method, "FE")
  expect_identical(p$test, "t")
  expect_identical(p$rows_received, 4L)
  expect_identical(p$rows_used, 4L)
  expect_identical(p$ni_available, 4L)
  expect_false(p$dependence_detected)
  expect_false(p$allow_dependence)
  expect_identical(
    p$call,
    quote(stream_from_data(
      data = d, yi = "effect", vi = "variance", date = "published",
      study_id = "trial", measure = "RR", ni = "n",
      outcome_id = "outcome", method = "FE", test = "t"
    ))
  )
})

test_that("tabular provenance pins the sei and numeric-date route", {
  d <- stream_table()
  d$standard_error <- sqrt(d$variance)
  d$n[3] <- NA_real_
  d$trial[2] <- d$trial[1]
  expect_warning(s <- stream_from_data(
    d, yi = "effect", sei = "standard_error", date = "published",
    study_id = "trial", measure = "RR", ni = "n",
    outcome_id = "outcome", method = "FE", test = "z",
    allow_dependence = TRUE
  ), "allow_dependence = TRUE")
  p <- s$provenance$tabular
  expect_named(
    p,
    c("constructor", "columns", "measure", "outcome", "date",
      "uncertainty", "method", "test", "rows_received", "rows_used",
      "ni_available", "dependence_detected", "allow_dependence", "call")
  )
  expect_named(p$columns,
               c("yi", "vi", "sei", "date", "study_id", "ni", "outcome_id"))
  expect_identical(p$constructor, "stream_from_data")
  expect_identical(
    p$columns,
    list(
      yi = "effect", vi = NULL, sei = "standard_error", date = "published",
      study_id = "trial", ni = "n", outcome_id = "outcome"
    )
  )
  expect_identical(p$measure, "RR")
  expect_identical(p$outcome, "mortality")
  expect_named(p$date, c("original_class", "source", "rule"))
  expect_identical(p$date$original_class, "integer")
  expect_identical(p$date$source, "integer")
  expect_identical(p$date$rule, "identity (numeric years)")
  expect_named(p$uncertainty, c("source", "rule"))
  expect_identical(p$uncertainty$source, "sei")
  expect_identical(p$uncertainty$rule, "vi = sei^2")
  expect_identical(p$method, "FE")
  expect_identical(p$test, "z")
  expect_identical(p$rows_received, 4L)
  expect_identical(p$rows_used, 4L)
  expect_identical(p$ni_available, 3L)
  expect_true(p$dependence_detected)
  expect_true(p$allow_dependence)
  expect_identical(
    p$call,
    quote(stream_from_data(
      data = d, yi = "effect", sei = "standard_error", date = "published",
      study_id = "trial", measure = "RR", ni = "n",
      outcome_id = "outcome", method = "FE", test = "z",
      allow_dependence = TRUE
    ))
  )
  expect_false(any(vapply(p, identical, logical(1), d)))
})

test_that("constructor errors expose exactly the public diagnostic schema", {
  public_names <- c(
    "valid", "errors", "warnings", "columns", "transformations", "summary"
  )
  cases <- list(
    structural = list(
      args = list(
        data = stream_table(), yi = "absent", vi = "variance",
        date = "published", study_id = "trial", measure = "RR"
      ),
      code = "column_missing"
    ),
    row = list(
      args = within(
        list(
          data = stream_table(), yi = "effect", vi = "variance",
          date = "published", study_id = "trial", measure = "RR"
        ),
        data$variance[2L] <- 0
      ),
      code = "variance_non_positive"
    ),
    option = list(
      args = list(
        data = stream_table(), yi = "effect", vi = "variance",
        date = "published", study_id = "trial", measure = "RR",
        method = "not-a-method"
      ),
      code = "method_unsupported"
    )
  )

  for (case_name in names(cases)) {
    case <- cases[[case_name]]
    err <- expect_error(
      do.call(stream_from_data, case$args),
      class = "stream_data_error"
    )

    expect_s3_class(err$diagnostic, "stream_data_diagnostic")
    expect_named(err$diagnostic, public_names)
    expect_false("normalized" %in% names(err$diagnostic))
    expect_named(
      err$diagnostic$errors[[1L]],
      c("level", "code", "field", "rows", "count", "message")
    )
    expect_identical(err$diagnostic$errors[[1L]]$code, case$code)
  }
})

test_that("the constructor stops with its complete diagnostic", {
  d <- stream_table()
  d$variance[2] <- 0
  err <- expect_error(
    stream_from_data(d, yi = "effect", vi = "variance",
                     date = "published", study_id = "trial", measure = "RR"),
    class = "stream_data_error"
  )
  expect_false(err$diagnostic$valid)
  expect_equal(err$diagnostic$errors[[1]]$rows, 2L)
})

test_that("constructor diagnostics bound rows and validate fitting arguments", {
  d <- stream_table()[rep(1L, 12L), ]
  d$trial <- paste0("T", seq_len(nrow(d)))
  d$variance <- 0
  err <- expect_error(
    stream_from_data(d, yi = "effect", vi = "variance",
                     date = "published", study_id = "trial", measure = "RR"),
    class = "stream_data_error"
  )
  expect_match(conditionMessage(err), "1, 2, 3, 4, 5, 6, 7, 8, 9, 10")
  expect_false(grepl("11", conditionMessage(err), fixed = TRUE))

  argument_error <- expect_error(
    stream_from_data(stream_table(), yi = "effect", vi = "variance",
                     date = "published", study_id = "trial", measure = "RR",
                     method = ""),
    class = "stream_data_error"
  )
  expect_equal(argument_error$diagnostic$errors[[1]]$field, "method")

  test_error <- expect_error(
    stream_from_data(stream_table(), yi = "effect", vi = "variance",
                     date = "published", study_id = "trial", measure = "RR",
                     test = ""),
    class = "stream_data_error"
  )
  expect_equal(test_error$diagnostic$errors[[1]]$field, "test")
})

test_that("unsupported fitting options fail as structured diagnostics before fitting", {
  method_error <- expect_error(
    stream_from_data(
      stream_table(), yi = "effect", vi = "variance", date = "published",
      study_id = "trial", measure = "RR", method = "not-a-method"
    ),
    class = "stream_data_error"
  )
  test_error <- expect_error(
    stream_from_data(
      stream_table(), yi = "effect", vi = "variance", date = "published",
      study_id = "trial", measure = "RR", test = "not-a-test"
    ),
    class = "stream_data_error"
  )

  expect_equal(method_error$diagnostic$errors[[1]]$code,
               "method_unsupported")
  expect_equal(test_error$diagnostic$errors[[1]]$code,
               "test_unsupported")
  expect_equal(method_error$diagnostic$summary$rows_used, 0L)
  expect_equal(test_error$diagnostic$summary$rows_used, 0L)
})

test_that("fitting errors retain their metafor text with constructor context", {
  d <- stream_table()
  d$effect <- c(1e308, -1e308, 1e308, -1e308)
  direct <- expect_error(
    metafor::rma(yi = d$effect, vi = d$variance, measure = "RR",
                 method = "REML", test = "z")
  )
  wrapped <- expect_error(
    stream_from_data(d, yi = "effect", vi = "variance",
                     date = "published", study_id = "trial", measure = "RR")
  )
  expect_match(conditionMessage(wrapped), "^stream_from_data\\(\\): ")
  expect_identical(
    sub("^stream_from_data\\(\\): ", "", conditionMessage(wrapped)),
    conditionMessage(direct)
  )
})

test_that("partial sample sizes and allowed dependence survive construction", {
  d <- stream_table()
  d$effect <- c(-0.10, 0.10, -0.10, 0.10)
  d$n[3] <- NA_real_
  d$trial[2] <- d$trial[1]

  expect_warning(
    s <- stream_from_data(
      d, yi = "effect", vi = "variance", date = "published",
      study_id = "trial", measure = "RR", ni = "n",
      allow_dependence = TRUE
    ),
    "allow_dependence = TRUE"
  )
  expect_true(s$dependent)
  expect_equal(s$ni, d$n)

  complete_cut <- snapshot_at(s, 2019)
  complete <- barrowman(complete_cut, n_prev = sum(s$ni[s$date <= 2019]),
                        n_new = 1)
  expect_false(complete$verdict == "not_applicable")

  missing_cut <- snapshot_at(s, 2020)
  missing <- barrowman(missing_cut, n_prev = sum(s$ni[s$date <= 2020]),
                       n_new = 1)
  expect_equal(missing$verdict, "not_applicable")
  expect_match(missing$reason, "finite")
})

test_that("tabular and manual streams have identical downstream behavior", {
  d <- data.frame(
    yi = log(c(.95, .90, .84, .80, .75, .72)),
    vi = c(.08, .07, .06, .05, .04, .03),
    year = 2000:2005,
    id = paste0("S", 1:6)
  )
  tabular <- stream_from_data(
    d, yi = "yi", vi = "vi", date = "year", study_id = "id",
    measure = "RR", method = "FE"
  )
  manual <- evidence_stream(
    metafor::rma(d$yi, d$vi, measure = "RR", method = "FE"),
    date = d$year, study_id = d$id
  )

  methods <- c("rcma", "ottawa", "barrowman")
  tabular_check <- check_currency(snapshot_at(tabular, 2002),
                                  window_between(tabular, 2002, 2005),
                                  methods = methods)
  manual_check <- check_currency(snapshot_at(manual, 2002),
                                 window_between(manual, 2002, 2005),
                                 methods = methods)
  expect_equal(as.data.frame(tabular_check), as.data.frame(manual_check))
  check_fields <- c("beta", "se", "pval", "tau2", "k", "measure",
                    "method", "test")
  expect_equal(tabular_check$prev[check_fields], manual_check$prev[check_fields],
               tolerance = 1e-12)
  expect_equal(tabular_check$updated[check_fields],
               manual_check$updated[check_fields], tolerance = 1e-12)
  expect_equal(tabular_check[c("disagreement", "i2")],
               manual_check[c("disagreement", "i2")], tolerance = 1e-12)
  expect_equal(
    backtest(tabular, cuts = 2002:2004, methods = methods,
             horizon = 1, window = 1)$results,
    backtest(manual, cuts = 2002:2004, methods = methods,
             horizon = 1, window = 1)$results
  )
})

test_that("default backtest horizon and window are route-equivalent", {
  d <- data.frame(
    yi = seq(-0.30, 0.40, length.out = 15),
    vi = seq(0.08, 0.02, length.out = 15),
    year = 2000:2014,
    id = paste0("S", seq_len(15))
  )
  tabular <- stream_from_data(
    d, yi = "yi", vi = "vi", date = "year", study_id = "id",
    measure = "RR", method = "FE"
  )
  manual <- evidence_stream(
    metafor::rma(d$yi, d$vi, measure = "RR", method = "FE"),
    date = d$year, study_id = d$id
  )

  tabular_bt <- backtest(tabular, methods = c("rcma", "ottawa"))
  manual_bt <- backtest(manual, methods = c("rcma", "ottawa"))
  expect_equal(tabular_bt$horizon, 5)
  expect_equal(tabular_bt$window, 3)
  expect_equal(tabular_bt$results, manual_bt$results)
})

test_that("zero-row and one-row tables fail validation before fitting", {
  empty <- stream_table()[0L, ]
  v0 <- validate_stream_data(
    empty, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  expect_false(v0$valid)
  expect_equal(v0$summary$rows_received, 0L)
  expect_equal(v0$summary$rows_used, 0L)
  expect_true("insufficient_rows" %in% vapply(v0$errors, `[[`, "", "code"))

  e0 <- expect_error(
    stream_from_data(
      empty, yi = "effect", vi = "variance", date = "published",
      study_id = "trial", measure = "RR"
    ),
    class = "stream_data_error"
  )
  expect_true("insufficient_rows" %in%
                vapply(e0$diagnostic$errors, `[[`, "", "code"))

  one <- stream_table()[1L, ]
  v1 <- validate_stream_data(
    one, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  expect_false(v1$valid)
  expect_equal(v1$summary$rows_received, 1L)
  expect_equal(v1$summary$rows_used, 0L)
  expect_true("insufficient_rows" %in% vapply(v1$errors, `[[`, "", "code"))

  one_bad <- one
  one_bad$effect <- NA_real_
  v1_bad <- validate_stream_data(
    one_bad, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  expect_true(all(c("insufficient_rows", "effect_non_finite") %in%
                    vapply(v1_bad$errors, `[[`, "", "code")))

  e1 <- expect_error(
    stream_from_data(
      one, yi = "effect", vi = "variance", date = "published",
      study_id = "trial", measure = "RR"
    ),
    class = "stream_data_error"
  )
  expect_true("insufficient_rows" %in%
                vapply(e1$diagnostic$errors, `[[`, "", "code"))
})

test_that("print.stream_data_diagnostic summarises valid and invalid tables cleanly", {
  d <- stream_table()
  d$n[2] <- NA_real_
  ok <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR", ni = "n", outcome_id = "outcome"
  )
  out_ok <- capture.output(ret <- print(ok))
  expect_identical(ret, ok)
  expect_true(any(grepl("<stream_data_diagnostic>", out_ok, fixed = TRUE)))
  expect_true(any(grepl("\\[warning\\]", out_ok)))

  d$variance[1] <- 0
  bad <- validate_stream_data(
    d, yi = "effect", vi = "variance", date = "published",
    study_id = "trial", measure = "RR"
  )
  out_bad <- capture.output(print(bad))
  expect_true(any(grepl("\\[error\\]", out_bad)))
})
