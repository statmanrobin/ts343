## code to prepare `SuperBowl` dataset goes here

library(tidyverse)

load(here::here("data-oldrda/SuperBowl.rda"))

new_sb <- tribble(~ Year, ~ Winner, ~ Loser, ~ Diff,
                    2025, 40, 22, 18,
                    2026, 29, 13, 16)
SuperBowl <- bind_rows(SuperBowl, new_sb) |>
  as_tibble()

usethis::use_data(SuperBowl, overwrite = TRUE)
