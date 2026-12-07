# 01-clean.R
# Raw ABS SEIFA 2021 suburb tables -> tidy, typed tables (all of Australia).
# No geographic filtering here; that happens in 02-prep.R.

library(readxl)
library(dplyr)
library(here)

excel_path <- here("data-raw/Suburbs and Localities, Indexes, SEIFA 2021.xlsx")
clean_dir <- here("data/clean")
dir.create(clean_dir, recursive = TRUE, showWarnings = FALSE)

# Sheet name -> index name
sheets <- c(
  irsad = "Table 2",
  irsd = "Table 3",
  ier = "Table 4",
  ieo = "Table 5"
)

# Column positions are fixed in the ABS layout; the header spans two rows
# so names are unreliable. Columns 5 and 9 are blank spacers.
clean_names <- c(
  "sal_code",
  "sal_name",
  "population",
  "score",
  NA,
  "rank_aus",
  "decile_aus",
  "percentile_aus",
  NA,
  "state",
  "rank_state",
  "decile_state",
  "percentile_state",
  "min_sa1_score",
  "max_sa1_score",
  "pct_pop_no_sa1_score",
  "use_with_caution"
)

clean_seifa <- function(sheet) {
  raw <- read_excel(
    excel_path,
    sheet = sheet,
    skip = 5,
    na = c("", "-", "np", "NA")
  )

  raw <- raw[, seq_along(clean_names)]
  names(raw) <- ifelse(
    is.na(clean_names),
    paste0("drop_", seq_along(clean_names)),
    clean_names
  )

  raw |>
    select(-starts_with("drop_")) |>
    # Drop footnote/blank rows below the table (suburb codes are all digits)
    filter(grepl("^[0-9]+$", as.character(sal_code))) |>
    mutate(
      sal_code = as.character(sal_code),
      use_with_caution = !is.na(use_with_caution)
    )
}

seifa_clean <- lapply(sheets, clean_seifa)

# Sanity checks
stopifnot(
  all(vapply(seifa_clean, \(d) !anyDuplicated(d$sal_code), logical(1))),
  all(vapply(seifa_clean, \(d) is.numeric(d$score), logical(1)))
)

for (index in names(seifa_clean)) {
  saveRDS(
    seifa_clean[[index]],
    file.path(clean_dir, paste0("seifa_", index, ".rds"))
  )
}
