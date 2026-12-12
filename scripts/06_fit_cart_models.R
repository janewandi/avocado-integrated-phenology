# ============================================================
# 06_fit_cart_models.R
# avocado_integrated_phenology
# Train CART models for combined, Embu and Elgeyo datasets
# ============================================================

library(tidyverse)
library(rpart)

# ------------------------------------------------------------
# 1. Load modelling dataset
# ------------------------------------------------------------

dat <- readRDS(
  "data_clean/modelling_dataset.rds"
)

# ------------------------------------------------------------
# 2. Split datasets
# ------------------------------------------------------------

dat_combined <- dat

dat_embu <- dat %>%
  filter(county == "Embu")

dat_elgeyo <- dat %>%
  filter(county == "Elgeyo Marakwet")

# ------------------------------------------------------------
# 3. Train CART models
# ------------------------------------------------------------

cart_formula <- stage ~ NDVI + EVI + NDRE + NDWI + month_num

cart_combined <- rpart(
  cart_formula,
  data = dat_combined,
  method = "class"
)

cart_embu <- rpart(
  cart_formula,
  data = dat_embu,
  method = "class"
)

cart_elgeyo <- rpart(
  cart_formula,
  data = dat_elgeyo,
  method = "class"
)

# ------------------------------------------------------------
# 4. Create models directory
# ------------------------------------------------------------

if (!dir.exists("models")) {
  dir.create("models", recursive = TRUE)
}

# ------------------------------------------------------------
# 5. Save models
# ------------------------------------------------------------

saveRDS(
  cart_combined,
  "models/cart_model_combined.rds"
)

saveRDS(
  cart_embu,
  "models/cart_model_embu.rds"
)

saveRDS(
  cart_elgeyo,
  "models/cart_model_elgeyo.rds"
)

# ------------------------------------------------------------
# 6. Summary
# ------------------------------------------------------------

cat("\n")
cat("Combined observations :", nrow(dat_combined), "\n")
cat("Embu observations     :", nrow(dat_embu), "\n")
cat("Elgeyo observations   :", nrow(dat_elgeyo), "\n")
cat("06_fit_cart_models completed successfully\n")
cat("\n")