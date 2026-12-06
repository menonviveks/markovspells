test_that("first-order homogeneous Markov chain estimates transitions", {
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

  model <- fit_homogeneous(states, order = 1)

  expect_s3_class(model, "ms_markov")
  expect_equal(model$order, 1)
  expect_equal(model$type, "homogeneous")
  expect_equal(
    sort(rownames(model$transition_probabilities)),
    c("dry", "wet")
  )
  expect_equal(
    sort(colnames(model$transition_probabilities)),
    c("dry", "wet")
  )
  expect_true(
    all(abs(rowSums(model$transition_probabilities) - 1) < 1e-8)
  )
})
