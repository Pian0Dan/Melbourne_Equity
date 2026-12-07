# Loading libraries

library(tidyverse)
library(here)

# Loading data sets

seifa <- readRDS(here("data/prep/seifa_metro_wide.rds"))

# Restrict sets

# Suburbs without all four index scores are already excluded in 02-prep.R,
# so this checks that and keeps the analysis columns only.
stopifnot(
  !anyNA(select(seifa, ends_with(c("_score", "_city_rank", "_city_decile", "_city_pct")))),
  !anyDuplicated(seifa$sal_code)
)

seifa <- seifa |>
  select(
    sal_code, sal_name, lga_code_2021, lga_name_2021, population,
    starts_with(c("irsd_", "irsad_", "ier_", "ieo_"))
  )
