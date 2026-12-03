## code to prepare `USVehicles` dataset goes here

## these are total us vehicles in operation
library(tidyverse)

load(here::here("data-oldrda/USVehicles.rda"))

new_vehicle <- tribble(~ Year, ~ Vehicles,
                  2023, 284.7,
                  2024, 297.5)
USVehicles <- bind_rows(USVehicles, new_vehicle) |>
  as_tibble()

usethis::use_data(USVehicles, overwrite = TRUE)
