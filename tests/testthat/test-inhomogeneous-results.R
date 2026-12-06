test_that("inhomogeneous transition matrices can be extracted and plotted", {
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

  june_matrix <- transition_matrix(model, period = "2020-06")

  expect_true(is.matrix(june_matrix))
  expect_equal(
    sort(rownames(june_matrix)),
    c("dry", "wet")
  )

  plot_object <- plot_inhomogeneous(model)

  expect_s3_class(plot_object, "ggplot")
})
