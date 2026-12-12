# ============================================================
# 13_generate_stage_separability_heatmap.R
# avocado_integrated_phenology
#
# Creates:
#   Figure 3.3 - Stage-pair separability heatmap
#
# Inputs:
#   results/tukey_results.rds
#
# Derived from:
#   05_effect_size_and_separability_analysis.R
#
# Purpose:
# Visualize pairwise phenological-stage separability
# based on Tukey HSD significance tests for NDVI,
# EVI, NDRE and NDWI.
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)

# ------------------------------------------------------------
# Load saved Tukey results
# ------------------------------------------------------------

tukey_results <- readRDS(
  "results/tukey_results.rds"
)

# ------------------------------------------------------------
# Convert Tukey results to plotting format
# ------------------------------------------------------------

tukey_all <- list()

for (idx in names(tukey_results)) {
  
  tk <- tukey_results[[idx]]$stage
  
  df <- data.frame(
    Comparison = rownames(tk),
    p_adj = tk[, "p adj"],
    Index = idx,
    stringsAsFactors = FALSE
  )
  
  tukey_all[[idx]] <- df
}

tukey_all <- bind_rows(tukey_all)

# ------------------------------------------------------------
# Split stage pairs
# ------------------------------------------------------------

tukey_all <- tukey_all %>%
  separate(
    Comparison,
    into = c("Stage1", "Stage2"),
    sep = "-"
  ) %>%
  mutate(
    Significant = ifelse(
      p_adj < 0.05,
      "Yes",
      "No"
    )
  )

# ------------------------------------------------------------
# Consistent stage ordering
# ------------------------------------------------------------

stage_order <- c(
  "Flowering",
  "Fruit_Development",
  "Maturity",
  "Vegetative_Growth"
)

tukey_all$Stage1 <- factor(
  tukey_all$Stage1,
  levels = stage_order
)

tukey_all$Stage2 <- factor(
  tukey_all$Stage2,
  levels = stage_order
)

# ------------------------------------------------------------
# Create heatmap
# ------------------------------------------------------------

p <- ggplot(
  tukey_all,
  aes(
    x = Stage1,
    y = Stage2,
    fill = Significant
  )
) +
  geom_tile(
    colour = "white"
  ) +
  facet_wrap(
    ~ Index
  ) +
  scale_fill_manual(
    values = c(
      "Yes" = "grey35",
      "No" = "grey85"
    )
  ) +
  labs(
    title = "Stage-Pair Separability (Tukey HSD)",
    x = "Stage 1",
    y = "Stage 2",
    fill = "Significant"
  ) +
  theme_bw(base_size = 14) +
  theme(
    strip.text = element_text(
      face = "bold"
    )
  )

# ------------------------------------------------------------
# Create output directory
# ------------------------------------------------------------

if (!dir.exists("figures")) {
  
  dir.create(
    "figures",
    recursive = TRUE
  )
}

# ------------------------------------------------------------
# Save Figure 3.3
# ------------------------------------------------------------

ggsave(
  "figures/Figure_3_3_StagePair_Heatmap.png",
  p,
  width = 10,
  height = 8,
  dpi = 300
)

ggsave(
  "figures/Figure_3_3_StagePair_Heatmap.pdf",
  p,
  width = 10,
  height = 8
)

# ------------------------------------------------------------
# Completion message
# ------------------------------------------------------------

cat("\n")
cat("Figure 3.3 exported successfully\n")
cat("13_generate_stage_separability_heatmap completed successfully\n")
cat("\n")