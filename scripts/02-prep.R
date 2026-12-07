# 02-prep.R
# Cleaned SEIFA tables -> Metro Melbourne analysis tables with city-level
# rank, decile and percentage scores.

library(dplyr)
library(tidyr)
library(strayr)
library(sf)
library(here)

clean_dir <- here("data/clean")
prep_dir <- here("data/prep")
dir.create(prep_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Metropolitan Melbourne LGAs (2021 ABS names)
metro_lgas <- c(
  "Banyule",
  "Bayside (Vic.)",
  "Boroondara",
  "Brimbank",
  "Cardinia",
  "Casey",
  "Darebin",
  "Frankston",
  "Glen Eira",
  "Greater Dandenong",
  "Hobsons Bay",
  "Hume",
  "Kingston (Vic.)",
  "Knox",
  "Manningham",
  "Maribyrnong",
  "Maroondah",
  "Melbourne",
  "Melton",
  "Monash",
  "Moonee Valley",
  "Moreland",
  "Mornington Peninsula",
  "Nillumbik",
  "Port Phillip",
  "Stonnington",
  "Whitehorse",
  "Whittlesea",
  "Wyndham",
  "Yarra",
  "Yarra Ranges"
)

# 2. Suburb -> Metro LGA lookup, using an interior point to avoid border bleed
lga_2021 <- read_absmap("lga2021") |>
  filter(state_name_2021 == "Victoria", lga_name_2021 %in% metro_lgas) |>
  select(lga_code_2021, lga_name_2021)

suburbs_2021 <- read_absmap("suburb2021") |>
  filter(state_name_2021 == "Victoria", !st_is_empty(geometry))

metro_suburb_lookup <- suburbs_2021 |>
  st_point_on_surface() |>
  st_join(lga_2021, join = st_within, left = FALSE) |>
  st_drop_geometry() |>
  select(sal_code = suburb_code_2021, lga_code_2021, lga_name_2021) |>
  mutate(sal_code = as.character(sal_code)) |>
  distinct(sal_code, .keep_all = TRUE)

# 3. Combine indexes, restrict to Metro suburbs
indexes <- c("irsad", "irsd", "ier", "ieo")

seifa_metro_long <- indexes |>
  lapply(\(index) {
    readRDS(file.path(clean_dir, paste0("seifa_", index, ".rds"))) |>
      mutate(index = index, .before = 1)
  }) |>
  bind_rows() |>
  inner_join(metro_suburb_lookup, by = "sal_code") |>
  # Keep only suburbs scored on all four indexes so ranks share one population
  group_by(sal_code) |>
  filter(n_distinct(index[!is.na(score)]) == length(indexes)) |>
  ungroup()

# 4. City-level scores, computed only among Metro Melbourne suburbs.
# Same orientation as ABS: rank 1 / decile 1 = lowest score (most disadvantaged).
# Ties share a rank (min) and a decile; suburbs with no score are left NA.
seifa_metro_long <- seifa_metro_long |>
  group_by(index) |>
  mutate(
    city_rank = rank(score, ties.method = "min", na.last = "keep"),
    city_pct = 100 * (city_rank - 1) / (sum(!is.na(score)) - 1),
    city_decile = pmin(floor(city_pct / 10) + 1, 10)
  ) |>
  ungroup()

# 5. Wide version: one row per suburb
seifa_metro_wide <- seifa_metro_long |>
  select(
    sal_code,
    sal_name,
    lga_code_2021,
    lga_name_2021,
    population,
    index,
    score,
    city_rank,
    city_decile,
    city_pct
  ) |>
  pivot_wider(
    id_cols = c(sal_code, sal_name, lga_code_2021, lga_name_2021, population),
    names_from = index,
    values_from = c(score, city_rank, city_decile, city_pct),
    names_glue = "{index}_{.value}"
  )

saveRDS(seifa_metro_long, file.path(prep_dir, "seifa_metro_long.rds"))
saveRDS(seifa_metro_wide, file.path(prep_dir, "seifa_metro_wide.rds"))
