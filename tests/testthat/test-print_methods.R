test_that("model objects have informative print methods", {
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

  homogeneous_model <- fit_homogeneous(states, order = 1)

  inhomogeneous_model <- fit_inhomogeneous(
    states,
    time_unit = "month"
  )

  spells <- identify_spells(states)

  comparison <- compare_models(
    homogeneous_model,
    inhomogeneous_model
  )

  expect_output(print(homogeneous_model), "Homogeneous Markov-chain model")
  expect_output(print(inhomogeneous_model), "Time-inhomogeneous Markov-chain model")
  expect_output(print(spells), "Hydroclimatic spells")
  expect_output(print(comparison), "Markov-model comparison")

  expect_s3_class(summary(homogeneous_model), "summary.ms_markov")
  expect_s3_class(summary(inhomogeneous_model), "summary.ms_inhomogeneous")

  expect_output(print(summary(homogeneous_model)), "Summary of homogeneous")
  expect_output(print(summary(inhomogeneous_model)), "Summary of time-inhomogeneous")
})
