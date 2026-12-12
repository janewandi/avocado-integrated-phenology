# ============================================================
# 07_generate_cart_tree_figures.R
# avocado_integrated_phenology
#
# Creates:
#   Figure 3.4a - Embu CART tree
#   Figure 3.4b - Elgeyo Marakwet CART tree
#
# The pooled CART tree is generated separately in:
#   08_prune_and_export_combined_cart_tree.R
# ============================================================

library(rpart)
library(rpart.plot)

# ------------------------------------------------------------
# Load models
# ------------------------------------------------------------

cart_embu <- readRDS(
  "models/cart_model_embu.rds"
)

cart_elgeyo <- readRDS(
  "models/cart_model_elgeyo.rds"
)

# ------------------------------------------------------------
# Common plotting function
# ------------------------------------------------------------

plot_cart_clean <- function(model) {
  
  rpart.plot(
    model,
    type = 4,
    extra = 104,
    fallen.leaves = TRUE,
    under = TRUE,
    nn = FALSE,
    shadow.col = 0,
    branch.lwd = 2,
    branch.lty = 1,
    tweak = 0.80,
    box.palette = "BuGn",
    clip.right.labs = FALSE
  )
}

# ------------------------------------------------------------
# Figure 3.4a
# Embu
# ------------------------------------------------------------

png(
  filename = "figures/Figure_3_4a_CART_Embu.png",
  width = 2000,
  height = 1400,
  res = 300,
  bg = "white"
)

par(mar = c(2, 2, 2, 2))

plot_cart_clean(cart_embu)

dev.off()

# ------------------------------------------------------------
# Figure 3.4b
# Elgeyo Marakwet
# ------------------------------------------------------------

png(
  filename = "figures/Figure_3_4b_CART_Elgeyo.png",
  width = 2000,
  height = 1400,
  res = 300,
  bg = "white"
)

par(mar = c(2, 2, 2, 2))

plot_cart_clean(cart_elgeyo)

dev.off()

# ------------------------------------------------------------
# Completion
# ------------------------------------------------------------

cat("\n")
cat("Generated:\n")
cat("  Figure_3_4a_CART_Embu.png\n")
cat("  Figure_3_4b_CART_Elgeyo.png\n")
cat("\n")