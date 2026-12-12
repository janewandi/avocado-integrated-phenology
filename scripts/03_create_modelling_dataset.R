# ============================================================
# 03_create_modelling_dataset.R
# avocado_integrated_phenology
# Create modelling dataset from aligned phenology and satellite data
# ============================================================

library(tidyverse)
library(lubridate)

# ------------------------------------------------------------
# 1. Load aligned dataset
# ------------------------------------------------------------

sat_pheno <- readRDS("data_clean/sat_pheno_aligned.rds")

# ------------------------------------------------------------
# 2. Remove records without phenology labels
# ------------------------------------------------------------

sat_pheno_clean <- sat_pheno %>%
  filter(!is.na(stage))

# ------------------------------------------------------------
# 3. Feature engineering
# ------------------------------------------------------------

modelling_dataset <- sat_pheno_clean %>%
  mutate(
    month_num = month(start_date),
    stage = factor(stage)
  ) %>%
  select(
    farm_id,
    county,
    stage,
    start_date,
    end_date,
    month_num,
    NDVI,
    EVI,
    NDRE,
    NDWI
  )

# ------------------------------------------------------------
# 4. Create output directory
# ------------------------------------------------------------

if (!dir.exists("data_clean")) {
  dir.create("data_clean", recursive = TRUE)
}

# ------------------------------------------------------------
# 5. Save output
# ------------------------------------------------------------

saveRDS(
  modelling_dataset,
  "data_clean/modelling_dataset.rds"
)

# ------------------------------------------------------------
# 6. Summary
# ------------------------------------------------------------

cat("\n")
cat("Model records :", nrow(modelling_dataset), "\n")
cat("Unique orchards :", length(unique(modelling_dataset$farm_id)), "\n")
cat("03_feature_engineering completed successfully\n")
cat("\n")