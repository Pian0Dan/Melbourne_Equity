# Runs the full pipeline from raw data. Run from the project root.
library(here)

source(here("scripts/01-clean.R"), local = new.env())
source(here("scripts/02-prep.R"), local = new.env())
source(here("scripts/data-cleaning.R"), local = new.env())
