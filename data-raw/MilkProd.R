## code to prepare `MilkProd` dataset goes here

library(tidyverse)
load(here::here("data-oldrda/MilkProd.rda"))

new_milkprod <- tribble(~ Year, ~ Period, ~ Month, ~ Milk,
                  2024, "JAN", 1, 19.09,
                  2024, "FEB", 2, 18.19,
                  2024, "MAR", 3, 19.68,
                  2024, "APR", 4, 19.09,
                  2024, "MAY", 5, 19.63,
                  2024, "JUN", 6, 18.62,
                  2024, "JUL", 7, 18.92,
                  2024, "AUG", 8, 18.91,
                  2024, "SEP", 9, 18.27,
                  2024, "OCT", 10, 18.77,
                  2024, "NOV", 11, 17.99,
                  2024, "DEC", 12, 18.75,
                  2025, "JAN", 1, 19.19,
                  2025, "FEB", 2, 17.75,
                  2025, "MAR", 3, 19.93,
                  2025, "APR", 4, 19.43,
                  2025, "MAY", 5, 20.10,
                  2025, "JUN", 6, 19.25,
                  2025, "JUL", 7, 19.71,
                  2025, "AUG", 8, 19.56,
                  2025, "SEP", 9, 18.94,
                  2025, "OCT", 10, 19.47,
                  2025, "NOV", 11, 18.80,
                  2025, "DEC", 12, 19.53,
                  2026, "JAN", 1, 19.88,
                  2026, "FEB", 2, 18.26,
                  2026, "MAR", 3, 20.47,
                  2026, "APR", 4, 19.96,
                  2026, "MAY", 5, 20.53,
                  2026, "JUN", 6, 19.83,
                  2026, "JUL", 7, 20.05,
                  2026, "AUG", 8, 20.04,
                  2026, "SEP", 9, 19.40,
                  2026, "OCT", 10, 19.93)
MilkProd <- bind_rows(MilkProd, new_milkprod) |>
  as_tibble()


usethis::use_data(MilkProd, overwrite = TRUE)
