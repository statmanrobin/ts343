## code to prepare `StatKeyF2024` dataset goes here

library(tidyverse)
load(here::here("data-oldrda/StatKeyF2024.rda"))

StatKeyF2024 <- StatKeyF2024 |> as_tibble() |>
  mutate(Day = str_squish(Day))

usethis::use_data(StatKeyF2024, overwrite = TRUE)
