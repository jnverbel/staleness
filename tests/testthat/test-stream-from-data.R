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
  expect_false(any(vapply(x, identical, logical(1), d)))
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
         code = "effect_non_finite"),
    list(column = "effect", route = "vi", value = c("a", "b", "c", "d"),
         code = "effect_non_finite"),
    list(column = "variance", route = "vi", value = factor(c("1", "2", "3", "4")),
         code = "variance_non_positive"),
    list(column = "variance", route = "vi", value = c("a", "b", "c", "d"),
         code = "variance_non_positive"),
    list(column = "standard_error", route = "sei",
         value = factor(c("1", "2", "3", "4")), code = "sei_non_positive"),
    list(column = "standard_error", route = "sei",
         value = c("a", "b", "c", "d"), code = "sei_non_positive")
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
