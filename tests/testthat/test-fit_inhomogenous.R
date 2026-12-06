test_that("monthly inhomogeneous Markov chain produces one matrix per month", {
  set.seed(123)

  sample_rainfall <- data.frame(
    date = seq(
      as.Date("2020-06-01"),
      as.Date("2020-10-31"),
      by = "day"
    ),
    district = "Bankura",
    rainfall = pmax(
      0,
      rgamma(n = 153, shape = 0.8, scale = 12)
    ),
    aet = runif(n = 153, min = 2, max = 6)
  )

  states <- define_states(
    data = sample_rainfall,
    date = "date",
    variable = "rainfall",
    dynamic_variable = "aet",
    rule = "dynamic_threshold",
    comparison = ">=",
    labels = c("dry", "wet"),
    group = "district",
    time_unit = "day"
  )

  model <- fit_inhomogeneous(
    states,
    time_unit = "month"
  )

  expect_s3_class(model, "ms_inhomogeneous")
  expect_equal(model$time_unit, "month")
  expect_equal(
    names(model$transition_matrices),
    c("2020-06", "2020-07", "2020-08", "2020-09", "2020-10")
  )
})
