test_that("plot_crop_phases returns a ggplot object", {
  set.seed(123)

  sample_rainfall <- data.frame(
    date = seq(
      as.Date("2020-06-15"),
      as.Date("2020-10-12"),
      by = "day"
    ),
    district = "Bankura",
    rainfall = pmax(
      0,
      rgamma(n = 120, shape = 0.8, scale = 12)
    ),
    aet = runif(n = 120, min = 2, max = 6)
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

  rice_calendar <- define_crop_phases(
    crop = "rice",
    sowing_date = "2020-06-15",
    phases = c(
      "land_preparation",
      "transplanting",
      "vegetative",
      "reproductive",
      "maturity"
    ),
    durations = c(10, 15, 40, 35, 20)
  )

  crop_model <- fit_inhomogeneous(
    states,
    time_unit = "crop_phase",
    period = rice_calendar
  )

  plot_object <- plot_crop_phases(crop_model)

  expect_s3_class(plot_object, "ggplot")
})
