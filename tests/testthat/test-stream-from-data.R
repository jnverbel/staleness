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
