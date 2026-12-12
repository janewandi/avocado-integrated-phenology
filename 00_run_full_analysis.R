# ============================================================
# 00_run_full_analysis.R
# avocado_integrated_phenology
#
# Master workflow script
#
# Executes the complete analytical workflow from raw data
# preparation through manuscript generation.
#
# Workflow:
#
# 01 Prepare satellite and field data
# 02 Align field and satellite observations
# 03 Create modelling dataset
# 04 Generate vegetation-index boxplots
# 05 Effect size and separability analysis
#    - ANOVA
#    - Tukey HSD
#    - Effect sizes
#    - Figure 3.2
# 06 Fit CART models
# 07 Generate Embu and Elgeyo CART figures
# 08 Generate pruned and full pooled CART trees
# 09 CART LOOO spatial validation
# 10 CART AEZ validation
# 11 RF LOOO spatial validation
# 12 RF AEZ validation
# 13 Generate stage separability heatmap
# 14 Generate model performance comparison
# 15 Render manuscript
#
# ============================================================

cat("\n")
cat("=========================================\n")
cat("AVOCADO INTEGRATED PHENOLOGY WORKFLOW\n")
cat("=========================================\n")
cat("\n")

# ------------------------------------------------------------
# 01 Data preparation
# ------------------------------------------------------------

cat("Running Script 01...\n")
source("scripts/01_prepare_satellite_and_field_data.R")

# ------------------------------------------------------------
# 02 Observation alignment
# ------------------------------------------------------------

cat("Running Script 02...\n")
source("scripts/02_align_field_and_satellite_observations.R")

# ------------------------------------------------------------
# 03 Create modelling dataset
# ------------------------------------------------------------

cat("Running Script 03...\n")
source("scripts/03_create_modelling_dataset.R")

# ------------------------------------------------------------
# 04 Generate VI boxplots
# ------------------------------------------------------------

cat("Running Script 04...\n")
source("scripts/04_generate_vi_boxplots.R")

# ------------------------------------------------------------
# 05 ANOVA, Tukey HSD and effect sizes
# ------------------------------------------------------------

cat("Running Script 05...\n")
source("scripts/05_effect_size_and_separability_analysis.R")

# ------------------------------------------------------------
# 06 Fit CART models
# ------------------------------------------------------------

cat("Running Script 06...\n")
source("scripts/06_fit_cart_models.R")

# ------------------------------------------------------------
# 07 Generate Embu and Elgeyo CART trees
# ------------------------------------------------------------

cat("Running Script 07...\n")
source("scripts/07_generate_cart_tree_figures.R")

# ------------------------------------------------------------
# 08 Generate pooled CART figures
# ------------------------------------------------------------

cat("Running Script 08...\n")
source("scripts/08_prune_and_export_combined_cart_tree.R")

# ------------------------------------------------------------
# 09 CART pooled LOOO validation
# ------------------------------------------------------------

cat("Running Script 09...\n")
source("scripts/09_cart_looo_spatial_validation.R")

# ------------------------------------------------------------
# 10 CART AEZ validation
# ------------------------------------------------------------

cat("Running Script 10...\n")
source("scripts/10_cart_aez_validation.R")

# ------------------------------------------------------------
# 11 RF pooled LOOO validation
# ------------------------------------------------------------

cat("Running Script 11...\n")
source("scripts/11_rf_looo_validation.R")

# ------------------------------------------------------------
# 12 RF AEZ validation
# ------------------------------------------------------------

cat("Running Script 12...\n")
source("scripts/12_rf_aez_validation.R")

# ------------------------------------------------------------
# 13 Stage separability heatmap
# ------------------------------------------------------------

cat("Running Script 13...\n")
source("scripts/13_generate_stage_separability_heatmap.R")

# ------------------------------------------------------------
# 14 Model performance comparison
# ------------------------------------------------------------

cat("Running Script 14...\n")
source("scripts/14_generate_model_performance_comparison.R")


# ------------------------------------------------------------
# Completion
# ------------------------------------------------------------

cat("\n")
cat("=========================================\n")
cat("WORKFLOW COMPLETED SUCCESSFULLY\n")
cat("=========================================\n")
cat("\n")

cat("Generated outputs include:\n")
cat(" - Cleaned and aligned datasets\n")
cat(" - Modelling dataset\n")
cat(" - ANOVA, Tukey HSD and effect-size results\n")
cat(" - CART models\n")
cat(" - Random Forest validation results\n")
cat(" - Figure 3.1 to Figure 3.5\n")
cat(" - Supplementary Figure S1\n")
cat(" - Tables 3.2, 3.3, 3.4 and 3.7\n")