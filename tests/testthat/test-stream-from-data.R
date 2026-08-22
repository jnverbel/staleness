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
