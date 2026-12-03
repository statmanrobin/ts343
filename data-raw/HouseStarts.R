## code to prepare `HouseStarts` dataset goes here

library(tidyverse)

load(here::here("data-oldrda/HouseStarts24.rda"))

# https://www.census.gov/construction/nrc/quarterly.html
new_hs <- tribble(~ Year, ~ Qtr, ~ Starts,
                  2024, 3, 260,
                  2024, 4, 231,
                  2025, 1, 229,
                  2025, 2, 264,
                  2025, 3, 235,
                  2025, 4, 212,
                  2026, 1, 214,
                  2026, 2, 254,
                  2026, 3, 227)
HouseStarts <- bind_rows(HouseStarts24, new_hs) |>
  as_tibble()

usethis::use_data(HouseStarts, overwrite = TRUE)
