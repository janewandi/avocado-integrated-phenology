# ============================================================
# 01_prepare_satellite_and_field_data.R
# avocado_integrated_phenology
# Load raw satellite and phenology data
# ============================================================

library(tidyverse)
library(lubridate)

# ------------------------------------------------------------
# 1. Load Embu dataset
# ------------------------------------------------------------

embu <- read_csv("data_raw/HLS_MultiIndex_Embu_2024_2025.csv") %>%
  select(-County) %>%                     # remove duplicate county column
  rename(farm_id = `Farm ID`) %>%         # standardize farm ID
  mutate(
    date  = as_date(date),
    month = month(date)
  )

# ------------------------------------------------------------
# 2. Load Elgeyo Marakwet dataset
# ------------------------------------------------------------

elgeyo <- read_csv("data_raw/HLS_MultiIndex_Elgeyo_2024_2025.csv") %>%
  select(-County) %>%                     # remove duplicate county column
  rename(farm_id = `Farmer ID`) %>%       # standardize farm ID
  mutate(
    date  = as_date(date),
    month = month(date)
  )

# ------------------------------------------------------------
# 3. Load phenology reference dataset
# ------------------------------------------------------------

pheno_ref <- read_csv("data_raw/phenology_reference_2024_2025.csv") %>%
  mutate(
    start_date = as_date(start_date),
    end_date   = as_date(end_date)
  )

# ------------------------------------------------------------
# 4. Combine satellite datasets
# ------------------------------------------------------------

gee_all <- bind_rows(embu, elgeyo)

# ------------------------------------------------------------
# 5. Create output directory
# ------------------------------------------------------------

if (!dir.exists("data_clean")) {
  dir.create("data_clean", recursive = TRUE)
}

# ------------------------------------------------------------
# 6. Save outputs
# ------------------------------------------------------------

saveRDS(
  gee_all,
  "data_clean/gee_all_raw.rds"
)

saveRDS(
  pheno_ref,
  "data_clean/pheno_ref_raw.rds"
)

# ------------------------------------------------------------
# 7. Summary
# ------------------------------------------------------------

cat("\n")
cat("Satellite observations loaded :", nrow(gee_all), "\n")
cat("Phenology reference records   :", nrow(pheno_ref), "\n")
cat("01_load_data completed successfully\n")
cat("\n")