## code to prepare `RetailGas` dataset goes here

library(tidyverse)

## https://fred.stlouisfed.org/series/GASREGM

load(here::here("data-oldrda/RetailGas.rda"))

retail_gas_new <- tribble(
  ~Month,     ~Price,
  "Sep-2024", 3.214,
  "Oct-2024", 3.137,
  "Nov-2024", 3.053,
  "Dec-2024", 3.018,
  "Jan-2025", 3.076,
  "Feb-2025", 3.121,
  "Mar-2025", 3.096,
  "Apr-2025", 3.171,
  "May-2025", 3.150,
  "Jun-2025", 3.150,
  "Jul-2025", 3.125,
  "Aug-2025", 3.133,
  "Sep-2025", 3.166,
  "Oct-2025", 3.060,
  "Nov-2025", 3.050,
  "Dec-2025", 2.894,
  "Jan-2026", 2.809,
  "Feb-2026", 2.908,
  "Mar-2026", 3.638,
  "Apr-2026", 4.103,
  "May-2026", 4.479,
  "Jun-2026", 4.050,
  "Jul-2026", 3.932,
  "Aug-2026", 4.058,
  "Sep-2026", 4.355,
  "Oct-2026", 4.310,
  "Nov-2026", 3.820
)

RetailGas <- bind_rows(RetailGas, retail_gas_new) |>
  as_tibble()

usethis::use_data(RetailGas, overwrite = TRUE)
