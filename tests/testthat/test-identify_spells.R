test_that("identify_spells detects consecutive state runs", {
  sample_states <- data.frame(
    date = as.Date(c(
      "2020-06-01",
      "2020-06-02",
      "2020-06-03",
      "2020-06-04",
      "2020-06-05"
    )),
    district = "Bankura",
    state = c(
      "dry",
      "dry",
      "wet",
      "wet",
      "dry"
    )
  )

  class(sample_states) <- c(
    "ms_states",
    class(sample_states)
  )

  spells <- identify_spells(sample_states)

  expect_s3_class(spells, "ms_spells")
  expect_equal(nrow(spells), 3)
  expect_equal(spells$state, c("dry", "wet", "dry"))
  expect_equal(spells$spell_length, c(2, 2, 1))
  expect_equal(
    spells$start_date,
    as.Date(c("2020-06-01", "2020-06-03", "2020-06-05"))
  )
  expect_equal(
    spells$end_date,
    as.Date(c("2020-06-02", "2020-06-04", "2020-06-05"))
  )
})
