test_that("compare_models compares homogeneous and inhomogeneous models", {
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

  comparison <- compare_models(
    homogeneous_model,
    inhomogeneous_model
  )

  expect_s3_class(comparison, "ms_model_comparison")

  expect_equal(nrow(comparison), 2)

  expect_equal(
    comparison$model,
    c("homogeneous", "inhomogeneous")
  )

  expect_true(
    all(is.finite(comparison$AIC))
  )

  expect_true(
    all(is.finite(comparison$BIC))
  )

  expect_true(
    sum(comparison$preferred == "yes") == 1
  )
})
