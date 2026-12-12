# ============================================================
# 10_cart_aez_validation.R
# avocado_integrated_phenology
#
# AEZ-specific Leave-One-Orchard-Out validation
# for CART models
#
# Embu LOOO
# Elgeyo Marakwet LOOO
# ============================================================

library(tidyverse)
library(rpart)
library(caret)

# ------------------------------------------------------------
# 1. Load modelling dataset
# ------------------------------------------------------------

mod <- readRDS(
  "data_clean/modelling_dataset.rds"
)

mod$stage <- as.factor(mod$stage)

# ------------------------------------------------------------
# 2. Output folders
# ------------------------------------------------------------

base_dir <- "spatial_cv/aez_validation/cart/"

pred_dir <- paste0(
  base_dir,
  "fold_predictions/"
)

cm_dir <- paste0(
  base_dir,
  "fold_confusion_matrices/"
)

met_dir <- paste0(
  base_dir,
  "fold_metrics/"
)

agg_dir <- paste0(
  base_dir,
  "aggregated_metrics/"
)

dir.create(pred_dir,
           recursive = TRUE,
           showWarnings = FALSE)

dir.create(cm_dir,
           recursive = TRUE,
           showWarnings = FALSE)

dir.create(met_dir,
           recursive = TRUE,
           showWarnings = FALSE)

dir.create(agg_dir,
           recursive = TRUE,
           showWarnings = FALSE)

# ------------------------------------------------------------
# 3. LOOO function
# ------------------------------------------------------------

run_looo_aez <- function(
    data_subset,
    formula,
    model_name,
    aez_name
){
  
  orchards <- unique(
    data_subset$farm_id
  )
  
  all_metrics <- list()
  
  for (orch in orchards) {
    
    train_data <- data_subset %>%
      filter(
        farm_id != orch
      )
    
    test_data <- data_subset %>%
      filter(
        farm_id == orch
      )
    
    # --------------------------------------------------------
    # Train CART
    # --------------------------------------------------------
    
    cart_model <- rpart(
      formula,
      data = train_data,
      method = "class",
      control = rpart.control(
        cp = 0.001
      )
    )
    
    # --------------------------------------------------------
    # Predict
    # --------------------------------------------------------
    
    pred <- predict(
      cart_model,
      test_data,
      type = "class"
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
        AEZ = aez_name,
        orchard = orch,
        observed = test_data$stage,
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
    # Fold metrics
    # --------------------------------------------------------
    
    metrics <- data.frame(
      AEZ = aez_name,
      orchard = orch,
      Accuracy =
        cm$overall["Accuracy"],
      Kappa =
        cm$overall["Kappa"],
      Balanced_Accuracy =
        mean(
          cm$byClass[
            ,
            "Balanced Accuracy"
          ],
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
  
  agg <- bind_rows(
    all_metrics
  )
  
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
  # Summary metrics
  # ----------------------------------------------------------
  
  summary_stats <- data.frame(
    AEZ = aez_name,
    Model = model_name,
    Mean_Accuracy =
      mean(
        agg$Accuracy,
        na.rm = TRUE
      ),
    SD_Accuracy =
      sd(
        agg$Accuracy,
        na.rm = TRUE
      ),
    Mean_Kappa =
      mean(
        agg$Kappa,
        na.rm = TRUE
      ),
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
# 4. Create AEZ subsets
# ------------------------------------------------------------

embu_data <- mod %>%
  filter(
    county == "Embu"
  )

elgeyo_data <- mod %>%
  filter(
    county == "Elgeyo Marakwet"
  )

# ------------------------------------------------------------
# 5. Embu models
# ------------------------------------------------------------

embu_spectral <- run_looo_aez(
  embu_data,
  stage ~ NDVI + EVI + NDRE + NDWI,
  "spectral",
  "Embu"
)

embu_temporal <- run_looo_aez(
  embu_data,
  stage ~ month_num,
  "temporal",
  "Embu"
)

embu_combined <- run_looo_aez(
  embu_data,
  stage ~ NDVI + EVI + NDRE + NDWI + month_num,
  "combined",
  "Embu"
)

# ------------------------------------------------------------
# 6. Elgeyo models
# ------------------------------------------------------------

elgeyo_spectral <- run_looo_aez(
  elgeyo_data,
  stage ~ NDVI + EVI + NDRE + NDWI,
  "spectral",
  "Elgeyo"
)

elgeyo_temporal <- run_looo_aez(
  elgeyo_data,
  stage ~ month_num,
  "temporal",
  "Elgeyo"
)

elgeyo_combined <- run_looo_aez(
  elgeyo_data,
  stage ~ NDVI + EVI + NDRE + NDWI + month_num,
  "combined",
  "Elgeyo"
)

# ------------------------------------------------------------
# 7. Combined summary table
# ------------------------------------------------------------

all_summaries <- bind_rows(
  embu_spectral,
  embu_temporal,
  embu_combined,
  elgeyo_spectral,
  elgeyo_temporal,
  elgeyo_combined
)

write.csv(
  all_summaries,
  paste0(
    agg_dir,
    "AEZ_CART_Performance_Summary.csv"
  ),
  row.names = FALSE
)

saveRDS(
  all_summaries,
  paste0(
    agg_dir,
    "AEZ_CART_Performance_Summary.rds"
  )
)

# ------------------------------------------------------------
# 8. Completion
# ------------------------------------------------------------

cat("\n")
cat("AEZ-specific CART validation completed successfully\n")
cat("Results written to:\n")
cat("spatial_cv/aez_validation/cart/\n")
cat("\n")