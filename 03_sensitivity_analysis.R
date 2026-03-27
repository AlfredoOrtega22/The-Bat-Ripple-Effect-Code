# =============================================================================
# 03 — Sensitivity Analysis: Tree Recruitment Model
# =============================================================================
#
# Description:
#   Sensitivity analysis varying pollination success and seed load (±50%)
#   to assess robustness of the tree recruitment estimates produced by
#   script 02_tree_recruitment_model.R.
#
# Dependency:
#   Must be run after 02_tree_recruitment_model.R (requires objects:
#   trees_pollination, trees_seed_dispersal, total_trees_recruited_mean,
#   total_trees_recruited_max, area_max, area_mean).
#
# Citation:
#   Ortega González, A., Possingham, H., Biggs, D. et al. The Bat Ripple case
#   study shows ecological and economic contributions of grey headed flying
#   foxes in Australia. Sci Rep 16, 8976 (2026).
#   https://doi.org/10.1038/s41598-026-39042-0
#
# =============================================================================

# ---- 1. Helper function ------------------------------------------------------

summarise_recruitment <- function(x, scenario, area_label) {
  qs <- quantile(x, c(0.05, 0.50, 0.95))
  data.frame(
    area     = area_label,
    scenario = scenario,
    median   = qs[2],
    lower_5  = qs[1],
    upper_95 = qs[3]
  )
}

# ---- 2. Baseline -------------------------------------------------------------

sens_table <- rbind(
  summarise_recruitment(total_trees_recruited_mean, "Baseline", "Mean range"),
  summarise_recruitment(total_trees_recruited_max,  "Baseline", "Max range")
)

# ---- 3. Sensitivity to pollination success (±50%) ----------------------------

# Mean range
total_mean_low_poll  <- (trees_pollination * 0.5 + trees_seed_dispersal) /
  area_max * area_mean
total_mean_high_poll <- (trees_pollination * 1.5 + trees_seed_dispersal) /
  area_max * area_mean

# Max range
total_max_low_poll  <- trees_pollination * 0.5 + trees_seed_dispersal
total_max_high_poll <- trees_pollination * 1.5 + trees_seed_dispersal

sens_table <- rbind(
  sens_table,
  summarise_recruitment(total_mean_low_poll,  "Pollination success 50% lower",  "Mean range"),
  summarise_recruitment(total_mean_high_poll, "Pollination success 50% higher", "Mean range"),
  summarise_recruitment(total_max_low_poll,   "Pollination success 50% lower",  "Max range"),
  summarise_recruitment(total_max_high_poll,  "Pollination success 50% higher", "Max range")
)

# ---- 4. Sensitivity to seed load (±50%) -------------------------------------

# Mean range
total_mean_low_seedload  <- (trees_pollination + trees_seed_dispersal * 0.5) /
  area_max * area_mean
total_mean_high_seedload <- (trees_pollination + trees_seed_dispersal * 1.5) /
  area_max * area_mean

# Max range
total_max_low_seedload  <- trees_pollination + trees_seed_dispersal * 0.5
total_max_high_seedload <- trees_pollination + trees_seed_dispersal * 1.5

sens_table <- rbind(
  sens_table,
  summarise_recruitment(total_mean_low_seedload,  "Seed load 50% lower",  "Mean range"),
  summarise_recruitment(total_mean_high_seedload, "Seed load 50% higher", "Mean range"),
  summarise_recruitment(total_max_low_seedload,   "Seed load 50% lower",  "Max range"),
  summarise_recruitment(total_max_high_seedload,  "Seed load 50% higher", "Max range")
)

# ---- 5. Display results -----------------------------------------------------

rownames(sens_table) <- NULL

cat("=== Sensitivity Analysis: Tree Recruitment ===\n\n")
print(sens_table, row.names = FALSE)

# ---- 6. Export table ---------------------------------------------------------

write.csv(
  sens_table,
  file      = "output/sensitivity_analysis.csv",
  row.names = FALSE
)

cat("\nTable saved to output/sensitivity_analysis.csv\n")
