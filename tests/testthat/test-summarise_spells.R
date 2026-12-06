test_that("summarise_spells calculates spell statistics", {
  sample_spells <- data.frame(
    group = rep("Bankura", 3),
    state = c("dry", "wet", "dry"),
    spell_id = 1:3,
    start_date = as.Date(c(
      "2020-06-01",
      "2020-06-03",
      "2020-06-05"
    )),
    end_date = as.Date(c(
      "2020-06-02",
      "2020-06-04",
      "2020-06-05"
    )),
    spell_length = c(2, 2, 1)
  )

  class(sample_spells) <- c(
    "ms_spells",
    class(sample_spells)
  )

  summary <- summarise_spells(sample_spells)

  expect_s3_class(summary, "ms_spell_summary")

  expect_equal(nrow(summary), 2)

  dry_summary <- summary[summary$state == "dry", ]

  expect_equal(dry_summary$n_spells, 2)
  expect_equal(dry_summary$mean_spell_length, 1.5)
  expect_equal(dry_summary$median_spell_length, 1.5)
  expect_equal(dry_summary$min_spell_length, 1)
  expect_equal(dry_summary$max_spell_length, 2)
  expect_equal(dry_summary$total_spell_length, 3)
  expect_equal(dry_summary$proportion, 0.6)

  wet_summary <- summary[summary$state == "wet", ]

  expect_equal(wet_summary$n_spells, 1)
  expect_equal(wet_summary$mean_spell_length, 2)
  expect_equal(wet_summary$total_spell_length, 2)
  expect_equal(wet_summary$proportion, 0.4)
})
