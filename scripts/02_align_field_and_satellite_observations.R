# ============================================================
# 02_align_field_and_satellite_observations.R
# avocado_integrated_phenology
# Expand phenology windows and align with satellite observations
# ============================================================

library(tidyverse)
library(lubridate)

# ------------------------------------------------------------
# 1. Load intermediate datasets
# ------------------------------------------------------------

gee_all   <- readRDS("data_clean/gee_all_raw.rds")
pheno_ref <- readRDS("data_clean/pheno_ref_raw.rds")

# ------------------------------------------------------------
# 2. Expand phenology windows to daily dates
# ------------------------------------------------------------

pheno_daily <- pheno_ref %>%
  mutate(
    date = map2(start_date, end_date, ~{
      if (is.na(.x) | is.na(.y)) return(as.Date(NA))
      seq(.x, .y, by = "day")
    })
  ) %>%
  unnest(date) %>%
  mutate(
    month = month(date)
  )

# ------------------------------------------------------------
# 3. Align satellite observations with phenology information
# ------------------------------------------------------------

sat_pheno_aligned <- gee_all %>%
  left_join(
    pheno_daily,
    by = c("farm_id", "county", "month")
  )

# ------------------------------------------------------------
# 4. Save aligned dataset
# ------------------------------------------------------------

if (!dir.exists("data_clean")) {
  dir.create("data_clean", recursive = TRUE)
}

saveRDS(
  sat_pheno_aligned,
  "data_clean/sat_pheno_aligned.rds"
)

# ------------------------------------------------------------
# 5. Summary
# ------------------------------------------------------------

cat("\n")
cat("Aligned observations :", nrow(sat_pheno_aligned), "\n")
cat("02_align_phenology completed successfully\n")
cat("\n")