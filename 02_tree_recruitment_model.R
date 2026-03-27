# =============================================================================
# 02 — Tree Recruitment Model: Pollination & Seed Dispersal
# =============================================================================
#
# Description:
#   Monte Carlo simulation estimating the annual number of trees recruited
#   through pollination and seed dispersal services provided by Pteropus
#   poliocephalus (grey-headed flying-fox) across their Australian range.
#
# Citation:
#   Ortega González, A., Possingham, H., Biggs, D. et al. The Bat Ripple case
#   study shows ecological and economic contributions of grey headed flying
#   foxes in Australia. Sci Rep 16, 8976 (2026).
#   https://doi.org/10.1038/s41598-026-39042-0
#
# =============================================================================

library(ggplot2)

# ---- 1. Simulation settings -------------------------------------------------

set.seed(123)
n_sim <- 10000

# ---- 2. Population and spatial parameters ------------------------------------

# Flying-fox population (Vanderduys et al., 2024)
population <- rnorm(n_sim, mean = 578350, sd = 24445)

# Spatial extent (hectares, from GIS analysis)
area_max  <- 24657317.7  # Maximum range: 246,573 km²
area_mean <- 3730200      # Mean nightly range: 37,302 km²

# ---- 3. Foraging time allocation ---------------------------------------------

# Proportion of nights focused on nectar (pollination) vs fruit (seed dispersal)
prop_nectar_nights <- rbeta(n_sim, shape1 = 7, shape2 = 4)
prop_fruit_nights  <- 1 - prop_nectar_nights
nights_active      <- 300  # Estimated active nights per year

# ---- 4. Pollination sub-model ------------------------------------------------

# Floral visits per bat per night (log-normal: right-skewed variability)
inflorescence_per_bat <- rlnorm(n_sim, meanlog = log(120), sdlog = 0.5)

# Probability of successful pollination (Aziz et al., 2017)
pollinated_flowers <- rnorm(n_sim, mean = 0.53, sd = 0.12)

# Probability that a pollinated flower establishes as a seedling (Monasterolo et al.)
seedling_establishment <- runif(n_sim, min = 0.01, max = 0.03)

# Probability of tree recruitment from a viable seedling
pollination_recruitment <- runif(n_sim, min = 0.01, max = 0.05)

# Composite pollination success per bat per night
pollination_success <- inflorescence_per_bat * pollinated_flowers *
  seedling_establishment * pollination_recruitment

# Total trees recruited via pollination
pollination_nights <- prop_nectar_nights * nights_active
trees_pollination  <- population * pollination_success * pollination_nights

# ---- 5. Seed dispersal sub-model ---------------------------------------------

# Daily fruit intake (grams)
grams_per_night <- rnorm(n_sim, mean = 250, sd = 25)

# Single fruit mass (grams)
fruit_mass <- runif(n_sim, min = 8, max = 15)

# Seeds per fruit
seeds_per_fruit <- runif(n_sim, min = 50, max = 300)

# Proportion of seeds swallowed and dispersed
swallowed_fraction <- runif(n_sim, min = 0.8, max = 0.95)

# Germination rate
germinated_seeds <- rbeta(n_sim, shape1 = 3, shape2 = 7)

# Establishment and recruitment probabilities
seed_establishment <- runif(n_sim, min = 0.05, max = 0.08)
seed_recruitment   <- runif(n_sim, min = 0.01, max = 0.05)

# Composite seed dispersal success
seed_success <- germinated_seeds * seed_establishment * seed_recruitment

# Seeds processed per bat per night
fruits_per_night <- grams_per_night / fruit_mass
seeds_per_bat    <- fruits_per_night * seeds_per_fruit * swallowed_fraction

# Total trees recruited via seed dispersal
seed_nights         <- prop_fruit_nights * nights_active
total_seeds         <- seeds_per_bat * population * seed_nights
trees_seed_dispersal <- total_seeds * seed_success

# ---- 6. Total tree recruitment -----------------------------------------------

# Across maximum range
total_trees_recruited_max <- trees_pollination + trees_seed_dispersal

# Rescaled to mean nightly foraging range
recruited_per_ha            <- total_trees_recruited_max / area_max
total_trees_recruited_mean  <- recruited_per_ha * area_mean

# ---- 7. Summary statistics ---------------------------------------------------

cat("=== Tree Recruitment — Mean Foraging Range ===\n\n")
print(summary(total_trees_recruited_mean))
cat("\nPercentiles (5th, 50th, 95th):\n")
print(quantile(total_trees_recruited_mean, c(0.05, 0.50, 0.95)))

cat("\n=== Tree Recruitment — Maximum Range ===\n\n")
print(summary(total_trees_recruited_max))
cat("\nPercentiles (5th, 50th, 95th):\n")
print(quantile(total_trees_recruited_max, c(0.05, 0.50, 0.95)))

# ---- 8. Density plot ---------------------------------------------------------

df_trees <- data.frame(
  trees = c(total_trees_recruited_mean, total_trees_recruited_max),
  area  = rep(
    c("Mean Range (37,302 km\u00B2)", "Max Range (246,573 km\u00B2)"),
    each = n_sim
  )
)

p_trees <- ggplot(df_trees, aes(x = trees, fill = area)) +
  geom_density(alpha = 0.6) +
  scale_x_continuous(
    labels = scales::comma_format(),
    name   = "Trees Recruited per Year"
  ) +
  scale_y_continuous(name = "Relative Probability Density") +
  labs(
    title = paste0(
      "Estimated Annual Tree Recruitment via Grey-Headed Flying-Fox\n",
      "Pollination & Seed Dispersal"
    ),
    subtitle = "Monte Carlo Simulation under Conservative Assumptions",
    fill     = "Service Area"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold", size = 14, hjust = 0),
    plot.subtitle = element_text(size = 11, hjust = 0),
    axis.title    = element_text(face = "bold", size = 13),
    axis.text     = element_text(size = 12),
    legend.title  = element_text(face = "bold", size = 12),
    legend.text   = element_text(size = 11),
    panel.grid.minor = element_blank()
  )

print(p_trees)

ggsave(
  filename = "output/figures/fig_tree_recruitment.png",
  plot     = p_trees,
  width    = 10, height = 6, dpi = 300
)

cat("\nFigure saved to output/figures/fig_tree_recruitment.png\n")
