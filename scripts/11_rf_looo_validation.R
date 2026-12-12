# ============================================================
# 11_rf_looo_validation.R
# avocado_integrated_phenology
# Leave-One-Orchard-Out (LOOO) spatial validation for
# Random Forest models
# ============================================================

library(tidyverse)
library(randomForest)
library(caret)

# ------------------------------------------------------------
# 1. Load modelling dataset
# ------------------------------------------------------------

mod <- readRDS("data_clean/modelling_dataset.rds")

mod$stage <- as.factor(mod$stage)

orchards <- unique(mod$farm_id)

# ------------------------------------------------------------
# 2. Create output folders
# ------------------------------------------------------------

pred_dir <- "spatial_cv/rf_looo/fold_predictions/"
cm_dir   <- "spatial_cv/rf_looo/fold_confusion_matrices/"
met_dir  <- "spatial_cv/rf_looo/fold_metrics/"
agg_dir  <- "spatial_cv/aggregated_metrics/"

dir.create(pred_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(cm_dir,   showWarnings = FALSE, recursive = TRUE)
dir.create(met_dir,  showWarnings = FALSE, recursive = TRUE)
dir.create(agg_dir,  showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------
# 3. Function to run LOOO validation
# ------------------------------------------------------------

run_looo_rf <- function(formula, model_name) {
  
  all_metrics <- list()
  
  for (orch in orchards) {
    
    train_data <- mod %>%
      filter(farm_id != orch)
    
    test_data <- mod %>%
      filter(farm_id == orch)
    
    # --------------------------------------------------------
    # Train Random Forest
    # --------------------------------------------------------
    
    rf_model <- randomForest(
      formula,
      data = train_data,
      ntree = 500,
      importance = TRUE
    )
    
    # --------------------------------------------------------
    # Prediction
    # --------------------------------------------------------
    
    pred <- predict(
      rf_model,
      test_data
    )
    
    # --------------------------------------------------------
    # Confusion matrix
    # --------------------------------------------------------
    
    cm <- confusionMatrix(
      pred,
      test_data$stage
    )
    
    # --------------------------------------------------------
    # Save predictions
    # --------------------------------------------------------
    
    write.csv(
      data.frame(
        farm_id   = orch,
        observed  = test_data$stage,
        predicted = pred
      ),
      paste0(
        pred_dir,
        model_name,
        "_orchard_",
        orch,
        "_predictions.csv"
      ),
      row.names = FALSE
    )
    
    # --------------------------------------------------------
    # Save confusion matrix
    # --------------------------------------------------------
    
    capture.output(
      cm,
      file = paste0(
        cm_dir,
        model_name,
        "_orchard_",
        orch,
        "_cm.txt"
      )
    )
    
    # --------------------------------------------------------
    # Fold metrics
    # --------------------------------------------------------
    
    metrics <- data.frame(
      orchard = orch,
      Accuracy = cm$overall["Accuracy"],
      Kappa = cm$overall["Kappa"],
      Balanced_Accuracy =
        mean(
          cm$byClass[, "Balanced Accuracy"],
          na.rm = TRUE
        )
    )
    
    write.csv(
      metrics,
      paste0(
        met_dir,
        model_name,
        "_orchard_",
        orch,
        "_metrics.csv"
      ),
      row.names = FALSE
    )
    
    all_metrics[[orch]] <- metrics
  }
  
  # ----------------------------------------------------------
  # Aggregate metrics
  # ----------------------------------------------------------
  
  agg <- bind_rows(all_metrics)
  
  write.csv(
    agg,
    paste0(
      agg_dir,
      model_name,
      "_RF_LOOO_aggregated_metrics.csv"
    ),
    row.names = FALSE
  )
  
  saveRDS(
    agg,
    paste0(
      agg_dir,
      model_name,
      "_RF_LOOO_aggregated_metrics.rds"
    )
  )
  
  # ----------------------------------------------------------
  # Summary statistics
  # ----------------------------------------------------------
  
  summary_stats <- data.frame(
    model = model_name,
    mean_accuracy =
      mean(
        agg$Accuracy,
        na.rm = TRUE
      ),
    sd_accuracy =
      sd(
        agg$Accuracy,
        na.rm = TRUE
      ),
    mean_kappa =
      mean(
        agg$Kappa,
        na.rm = TRUE
      )
  )
  
  write.csv(
    summary_stats,
    paste0(
      agg_dir,
      model_name,
      "_summary_metrics.csv"
    ),
    row.names = FALSE
  )
  
  # ----------------------------------------------------------
  # Progress report
  # ----------------------------------------------------------
  
  cat(
    model_name,
    ":",
    nrow(agg),
    "orchards evaluated\n"
  )
  
  return(agg)
}

# ------------------------------------------------------------
# 4. Run LOOO validation
# ------------------------------------------------------------

rf_spectral <- run_looo_rf(
  stage ~ NDVI + EVI + NDRE + NDWI,
  "rf_spectral"
)

rf_temporal <- run_looo_rf(
  stage ~ month_num,
  "rf_temporal"
)

rf_combined <- run_looo_rf(
  stage ~ NDVI + EVI + NDRE + NDWI + month_num,
  "rf_combined"
)

# ------------------------------------------------------------
# 5. Completion message
# ------------------------------------------------------------

cat("\n")
cat("RF LOOO spatial validation completed successfully\n")
cat("Results written to spatial_cv/\n")
cat("11_rf_looo_spatial_validation completed successfully\n")
cat("\n")