test_that("define_crop_phases creates a valid crop calendar", {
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

  expect_s3_class(rice_calendar, "ms_crop_calendar")

  expect_equal(nrow(rice_calendar), 5)

  expect_equal(
    rice_calendar$phase,
    c(
      "land_preparation",
      "transplanting",
      "vegetative",
      "reproductive",
      "maturity"
    )
  )

  expect_equal(
    rice_calendar$start[1],
    as.Date("2020-06-15")
  )

  expect_equal(
    rice_calendar$end[5],
    as.Date("2020-10-12")
  )

  expect_equal(
    sum(rice_calendar$duration),
    120
  )
})
