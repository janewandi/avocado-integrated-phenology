# ============================================================
# 04_generate_vi_boxplots.R
# Figure 3.1 Vegetation Index Distributions
# Thesis-quality grayscale version
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# 1. Load modelling dataset
# ------------------------------------------------------------

df <- readRDS(
  "data_clean/modelling_dataset.rds"
)

# ------------------------------------------------------------
# 2. Order phenological stages
# ------------------------------------------------------------

df$stage <- factor(
  df$stage,
  levels = c(
    "Flowering",
    "Fruit_Development",
    "Maturity",
    "Vegetative_Growth"
  )
)

# ------------------------------------------------------------
# 3. Reshape to long format
# ------------------------------------------------------------

df_long <- df %>%
  pivot_longer(
    cols = c(
      NDVI,
      EVI,
      NDRE,
      NDWI
    ),
    names_to = "Index",
    values_to = "Value"
  )

# ------------------------------------------------------------
# 4. Grayscale palette
# ------------------------------------------------------------

stage_grey <- c(
  "Flowering" = "grey80",
  "Fruit_Development" = "grey60",
  "Maturity" = "grey40",
  "Vegetative_Growth" = "grey20"
)

# ------------------------------------------------------------
# 5. Generate boxplots
# ------------------------------------------------------------

p <- ggplot(
  df_long,
  aes(
    x = stage,
    y = Value,
    fill = stage
  )
) +
  geom_boxplot(
    outlier.alpha = 0.3,
    colour = "black"
  ) +
  
  facet_wrap(
    ~ Index,
    scales = "free_y",
    ncol = 2
  ) +
  
  scale_fill_manual(
    values = stage_grey
  ) +
  
  scale_x_discrete(
    labels = c(
      "Flowering",
      "Fruit Development",
      "Maturity",
      "Vegetative Growth"
    )
  ) +
  
  labs(
    x = "Phenological Stage",
    y = "Index Value"
  ) +
  
  theme_bw(base_size = 14) +
  
  theme(
    legend.position = "none",
    
    strip.background =
      element_rect(
        fill = "grey90",
        colour = "black"
      ),
    
    strip.text =
      element_text(
        face = "bold"
      ),
    
    panel.grid.minor =
      element_blank(),
    
    axis.text.x =
      element_text(
        angle = 45,
        hjust = 1
      )
  )

# ------------------------------------------------------------
# 6. Create figures folder if needed
# ------------------------------------------------------------

if (!dir.exists("figures")) {
  dir.create(
    "figures",
    recursive = TRUE
  )
}

# ------------------------------------------------------------
# 7. Save Figure 3.1
# ------------------------------------------------------------

ggsave(
  filename =
    "figures/Figure_3_1_Boxplots_Grayscale.png",
  plot = p,
  width = 10,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

cat(
  "\nFigure 3.1 saved successfully\n"
)