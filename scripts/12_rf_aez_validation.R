# ============================================================
# 12_rf_aez_validation.R
# avocado_integrated_phenology
# AEZ-specific Leave-One-Orchard-Out validation for RF
# ============================================================

library(tidyverse)
library(randomForest)
library(caret)

# ------------------------------------------------------------
# 1. Load modelling dataset
# ------------------------------------------------------------

mod <- readRDS("data_clean/modelling_dataset.rds")

mod$stage <- as.factor(mod$stage)

# ------------------------------------------------------------
# 2. Output folders
# ------------------------------------------------------------

base_dir <- "spatial_cv/aez_validation/rf/"

pred_dir <- paste0(base_dir, "fold_predictions/")
cm_dir   <- paste0(base_dir, "fold_confusion_matrices/")
met_dir  <- paste0(base_dir, "fold_metrics/")
agg_dir  <- paste0(base_dir, "aggregated_metrics/")

dir.create(pred_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(cm_dir,   showWarnings = FALSE, recursive = TRUE)
dir.create(met_dir,  showWarnings = FALSE, recursive = TRUE)
dir.create(agg_dir,  showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------
# 3. Function for AEZ-specific LOOO validation
# ------------------------------------------------------------

run_looo_aez_rf <- function(data_subset,
                            aez_name,
                            formula,
                            model_name) {
  
  orchards <- unique(data_subset$farm_id)
  
  all_metrics <- list()
  
  for (orch in orchards) {
    
    train_data <- data_subset %>%
      filter(farm_id != orch)
    
    test_data <- data_subset %>%
      filter(farm_id == orch)
    
    # --------------------------------------------------------
    # Train RF model
    # --------------------------------------------------------
    
    rf_model <- randomForest(
      formula,
      data = train_data,
      ntree = 500
    )
    
    # --------------------------------------------------------
    # Prediction
    # --------------------------------------------------------
    
    pred <- predict(
      rf_model,
      test_data
    )
    
    # --------------------------------------------------------
    # Confusion Matrix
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
        AEZ       = aez_name,
        farm_id   = orch,
        observed  = test_data$stage,
        predicted = pred
      ),
      paste0(
        pred_dir,
        aez_name,
        "_",
        model_name,
        "_",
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
        aez_name,
        "_",
        model_name,
        "_",
        orch,
        "_cm.txt"
      )
    )
    
    # --------------------------------------------------------
    # Save fold metrics
    # --------------------------------------------------------
    
    metrics <- data.frame(
      AEZ = aez_name,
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
        aez_name,
        "_",
        model_name,
        "_",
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
      aez_name,
      "_",
      model_name,
      "_aggregated_metrics.csv"
    ),
    row.names = FALSE
  )
  
  saveRDS(
    agg,
    paste0(
      agg_dir,
      aez_name,
      "_",
      model_name,
      "_aggregated_metrics.rds"
    )
  )
  
  # ----------------------------------------------------------
  # Summary statistics
  # ----------------------------------------------------------
  
  summary_stats <- data.frame(
    AEZ = aez_name,
    Model = model_name,
    Mean_Accuracy =
      mean(agg$Accuracy, na.rm = TRUE),
    SD_Accuracy =
      sd(agg$Accuracy, na.rm = TRUE),
    Mean_Kappa =
      mean(agg$Kappa, na.rm = TRUE),
    Mean_Balanced_Accuracy =
      mean(
        agg$Balanced_Accuracy,
        na.rm = TRUE
      )
  )
  
  write.csv(
    summary_stats,
    paste0(
      agg_dir,
      aez_name,
      "_",
      model_name,
      "_summary_metrics.csv"
    ),
    row.names = FALSE
  )
  
  cat(
    aez_name,
    "-",
    model_name,
    ":",
    nrow(agg),
    "orchards evaluated\n"
  )
  
  return(summary_stats)
}

# ------------------------------------------------------------
# 4. Split by AEZ
# ------------------------------------------------------------

embu_data <- mod %>%
  filter(county == "Embu")

elgeyo_data <- mod %>%
  filter(county == "Elgeyo Marakwet")

# ------------------------------------------------------------
# 5. Embu validation
# ------------------------------------------------------------

embu_spectral <- run_looo_aez_rf(
  embu_data,
  "Embu",
  stage ~ NDVI + EVI + NDRE + NDWI,
  "spectral"
)

embu_temporal <- run_looo_aez_rf(
  embu_data,
  "Embu",
  stage ~ month_num,
  "temporal"
)

embu_combined <- run_looo_aez_rf(
  embu_data,
  "Embu",
  stage ~ NDVI + EVI + NDRE + NDWI + month_num,
  "combined"
)

# ------------------------------------------------------------
# 6. Elgeyo validation
# ------------------------------------------------------------

elgeyo_spectral <- run_looo_aez_rf(
  elgeyo_data,
  "Elgeyo",
  stage ~ NDVI + EVI + NDRE + NDWI,
  "spectral"
)

elgeyo_temporal <- run_looo_aez_rf(
  elgeyo_data,
  "Elgeyo",
  stage ~ month_num,
  "temporal"
)

elgeyo_combined <- run_looo_aez_rf(
  elgeyo_data,
  "Elgeyo",
  stage ~ NDVI + EVI + NDRE + NDWI + month_num,
  "combined"
)

# ------------------------------------------------------------
# 7. Combined summary table
# ------------------------------------------------------------

aez_rf_summary <- bind_rows(
  embu_spectral,
  embu_temporal,
  embu_combined,
  elgeyo_spectral,
  elgeyo_temporal,
  elgeyo_combined
)

write.csv(
  aez_rf_summary,
  paste0(
    agg_dir,
    "AEZ_RF_Performance_Summary.csv"
  ),
  row.names = FALSE
)

saveRDS(
  aez_rf_summary,
  paste0(
    agg_dir,
    "AEZ_RF_Performance_Summary.rds"
  )
)

# ------------------------------------------------------------
# 8. Completion message
# ------------------------------------------------------------

cat("\n")
cat("AEZ-specific RF validation completed successfully\n")
cat("Results written to:\n")
cat(base_dir, "\n")
cat("\n")