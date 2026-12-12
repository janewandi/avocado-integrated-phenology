# ============================================================
# 08_prune_and_export_combined_cart_tree.R
# avocado_integrated_phenology
#
# Creates:
#   Figure 3.4c - Pruned pooled CART tree
#   Figure S1   - Full pooled CART tree
#
# Purpose:
# The pooled CART model contains multiple lower-level branches.
# For manuscript presentation, a pruned display tree (cp = 0.08)
# is generated to emphasize the dominant classification rules.
# The unpruned model is exported separately as Supplementary
# Figure S1 for transparency and reproducibility.
# ============================================================

library(rpart)
library(rpart.plot)

# ------------------------------------------------------------
# Load pooled CART model
# ------------------------------------------------------------

cart_combined <- readRDS(
  "models/cart_model_combined.rds"
)

# ------------------------------------------------------------
# Create display tree for manuscript
# ------------------------------------------------------------

cart_combined_cp08 <- prune(
  cart_combined,
  cp = 0.08
)

# ------------------------------------------------------------
# Inspect tree complexity
# ------------------------------------------------------------

cat("\n")
cat("Pruned display tree (cp = 0.08)\n")
printcp(cart_combined_cp08)

# ------------------------------------------------------------
# Figure 3.4c
# Pruned pooled CART tree
# ------------------------------------------------------------

png(
  "figures/Figure_3_4c_CART_Combined.png",
  width = 3200,
  height = 2000,
  res = 300,
  bg = "white"
)

par(mar = c(2, 2, 2, 2))

rpart.plot(
  cart_combined_cp08,
  type = 4,
  extra = 104,
  fallen.leaves = TRUE,
  compress = FALSE,
  nn = FALSE,
  shadow.col = 0,
  branch.lwd = 2,
  tweak = 1.0,
  under = TRUE,
  box.palette = "BuGn"
)

dev.off()

# ------------------------------------------------------------
# Supplementary Figure S1
# Full pooled CART tree
# ------------------------------------------------------------

png(
  "figures/Figure_S1_Full_CART_Combined.png",
  width = 5000,
  height = 2800,
  res = 300,
  bg = "white"
)

par(mar = c(2, 2, 2, 2))

rpart.plot(
  cart_combined,
  type = 4,
  extra = 104,
  fallen.leaves = TRUE,
  compress = FALSE,
  nn = FALSE,
  shadow.col = 0,
  branch.lwd = 2,
  tweak = 0.8,
  under = TRUE,
  box.palette = "BuGn"
)

dev.off()

# ------------------------------------------------------------
# Completion
# ------------------------------------------------------------

cat("\n")
cat("Generated:\n")
cat("  Figure_3_4c_CART_Combined.png\n")
cat("  Figure_S1_Full_CART_Combined.png\n")
cat("\n")