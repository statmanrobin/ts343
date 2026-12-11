## code to prepare `Wages` dataset goes here

library(tidyverse)

load(here::here("data-oldrda/Wages.rda"))

new_wages <- tribble(~ Year, ~ Durable, ~ Wholesale, ~ Retail,
                  2024, 29.27, 31.25, 20.94,
                  2025, 30.74, 32.23, 21.60)
Wages <- bind_rows(Wages, new_wages) |>
  as_tibble()

usethis::use_data(Wages, overwrite = TRUE)
