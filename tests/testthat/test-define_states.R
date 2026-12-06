test_that("dynamic rainfall-AET threshold creates two states", {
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

  expect_s3_class(states, "ms_states")
  expect_true(all(states$state %in% c("dry", "wet")))
  expect_equal(nrow(states), nrow(sample_rainfall))
})
