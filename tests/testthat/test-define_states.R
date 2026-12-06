test_that("dynamic rainfall-AET threshold creates two states", {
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
