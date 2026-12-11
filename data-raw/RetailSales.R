## code to prepare `RetailSales` dataset goes here

library(tidyverse)

## https://www.census.gov/econ/currentdata/?programCode=MRTS

RetailSales <- read_csv(here::here("data-oldrda/retailsales.csv")) |>
  mutate(Month = rep(1:12, 27),
         t = 1:324) |>
  rename(Time = Period,
         Sales = Value)

usethis::use_data(RetailSales, overwrite = TRUE)
