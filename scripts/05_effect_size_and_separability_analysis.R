# ============================================================
# 05_effect_size_and_separability_analysis.R
# avocado_integrated_phenology
#
# Generates:
#   Table 3.2 - Effect sizes (η²)
#   Figure 3.2 - Effect Size Comparison
#
# Purpose:
# Perform one-way ANOVA, Tukey HSD pairwise comparisons,
# and effect-size analysis for vegetation indices across
# avocado phenological stages.
#
# Outputs:
#   results/anova_results.rds
#   results/tukey_results.rds
#   results/effect_sizes.rds
#   results/ANOVA_*.txt
#   figures/Figure_3_2_Effect_Size_Comparison.png
#   figures/Figure_3_2_Effect_Size_Comparison.pdf
# ============================================================

library(dplyr)
library(ggplot2)
library(effectsize)

# ------------------------------------------------------------
# Load modelling dataset
# ------------------------------------------------------------

df <- readRDS(
  "data_clean/modelling_dataset.rds"
)

df$stage <- as.factor(df$stage)

# ------------------------------------------------------------
# Define vegetation indices
# ------------------------------------------------------------

index_vars <- c(
  "NDVI",
  "EVI",
  "NDRE",
  "NDWI"
)

# ------------------------------------------------------------
# Create output directories
# ------------------------------------------------------------

if (!dir.exists("results")) {
  
  dir.create(
    "results",
    recursive = TRUE
  )
  
}

if (!dir.exists("figures")) {
  
  dir.create(
    "figures",
    recursive = TRUE
  )
  
}

# ------------------------------------------------------------
# Run ANOVA, Tukey HSD and effect sizes
# ------------------------------------------------------------

anova_results <- list()
tukey_results <- list()
effect_sizes <- list()

for (idx in index_vars) {
  
  formula <- as.formula(
    paste(idx, "~ stage")
  )
  
  model <- aov(
    formula,
    data = df
  )
  
  # ----------------------------------------------------------
  # ANOVA
  # ----------------------------------------------------------
  
  anova_results[[idx]] <- summary(model)
  
  # ----------------------------------------------------------
  # Tukey HSD
  # ----------------------------------------------------------
  
  tukey <- TukeyHSD(model)
  
  tukey_results[[idx]] <- tukey
  
  # ----------------------------------------------------------
  # Eta squared
  # ----------------------------------------------------------
  
  eta <- eta_squared(
    model,
    partial = FALSE
  )
  
  effect_sizes[[idx]] <- eta
  
  # ----------------------------------------------------------
  # Save text outputs
  # ----------------------------------------------------------
  
  sink(
    paste0(
      "results/ANOVA_",
      idx,
      ".txt"
    )
  )
  
  print(summary(model))
  print(tukey)
  print(eta)
  
  sink()
  
}

# ------------------------------------------------------------
# Save R objects for downstream scripts
# ------------------------------------------------------------

saveRDS(
  anova_results,
  "results/anova_results.rds"
)

saveRDS(
  tukey_results,
  "results/tukey_results.rds"
)

saveRDS(
  effect_sizes,
  "results/effect_sizes.rds"
)

# ------------------------------------------------------------
# Create Figure 3.2
# Effect Size Comparison
# ------------------------------------------------------------

effect_df <- bind_rows(
  
  lapply(
    names(effect_sizes),
    function(idx) {
      
      data.frame(
        Vegetation_Index = idx,
        Eta_Squared = effect_sizes[[idx]]$Eta2
      )
      
    }
    
  )
  
)

effect_df <- effect_df %>%
  arrange(desc(Eta_Squared))

p <- ggplot(
  effect_df,
  aes(
    x = reorder(
      Vegetation_Index,
      Eta_Squared
    ),
    y = Eta_Squared
  )
) +
  geom_col(
    fill = "grey50",
    colour = "black",
    width = 0.7
  ) +
  geom_text(
    aes(
      label = round(
        Eta_Squared,
        2
      )
    ),
    hjust = -0.2,
    size = 5
  ) +
  coord_flip() +
  theme_bw(base_size = 14) +
  labs(
    x = "Vegetation Index",
    y = expression(eta^2),
    title = "Effect Sizes from One-Way ANOVA"
  ) +
  ylim(
    0,
    max(effect_df$Eta_Squared) * 1.15
  )

ggsave(
  "figures/Figure_3_2_Effect_Size_Comparison.png",
  p,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  "figures/Figure_3_2_Effect_Size_Comparison.pdf",
  p,
  width = 8,
  height = 5
)

# ------------------------------------------------------------
# Summary
# ------------------------------------------------------------

cat("\n")

cat("Indices analysed :", length(index_vars), "\n")

cat("ANOVA results saved\n")

cat("Tukey HSD results saved\n")

cat("Effect sizes saved\n")

cat("Figure 3.2 exported successfully\n")

cat("05_effect_size_and_separability_analysis completed successfully\n")

cat("\n")