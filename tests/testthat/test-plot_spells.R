test_that("plot_spells returns a ggplot object", {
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

  plot_object <- plot_spells(sample_spells)

  expect_s3_class(plot_object, "ggplot")
})
