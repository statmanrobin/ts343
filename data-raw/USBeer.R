## code to prepare `USBeer` dataset goes here
library(tidyverse)

load(here::here("data-oldrda/USBeer.rda"))

new_beer <- tribble(~ Year, ~ Qtr, ~ Beer,
        2024, 3, 39.5,
        2024, 4, 34.5,
        2025, 1, 36.7,
        2025, 2, 42.1,
        2025, 3, 37.2,
        2025, 4, 33.0,
        2026, 1, 34.3)

USBeer <- bind_rows(USBeer, new_beer) |>
  as_tibble()
usethis::use_data(USBeer, overwrite = TRUE)
