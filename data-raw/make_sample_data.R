library(dplyr)
library(lubridate)
library(usethis)

set.seed(123)

sample_rainfall <- tibble(
  date = seq(as.Date("2020-06-01"), as.Date("2020-10-31"), by = "day"),
  district = "Bankura",
  rainfall = pmax(0, rgamma(n = 153, shape = 0.8, scale = 12)),
  aet = runif(n = 153, min = 2, max = 6)
)

use_data(sample_rainfall, overwrite = TRUE)
