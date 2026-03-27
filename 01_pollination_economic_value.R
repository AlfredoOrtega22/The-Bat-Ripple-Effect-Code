# =============================================================================
# 01 — Economic Value of Pollination Services to the Timber Sector
# =============================================================================
#
# Description:
#   Monte Carlo simulation estimating the annual economic contribution of
#   Pteropus poliocephalus (grey-headed flying-fox) pollination to the
#   Australian timber industry.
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

# ---- 2. Input parameters ----------------------------------------------------

timber_value_total <- 1605560000  # Total value of timber industry (AUD)
total_timber_area  <- 5000000     # Total area of timber production (ha)
area_of_influence  <- 3603800     # Area influenced by flying foxes (ha)
value_per_ha       <- timber_value_total / total_timber_area  # ~321 AUD/ha/yr

# ---- 3. Pollination dependence ratio (PDR) ----------------------------------
# Drawn from a normal distribution based on published estimates
# (Aziz et al., 2017; Fleming et al., 2001)

pdr <- rnorm(n_sim, mean = 0.53, sd = 0.12)

# ---- 4. Estimated annual pollination value -----------------------------------

pollination_value <- value_per_ha * area_of_influence * pdr

# ---- 5. Summary statistics ---------------------------------------------------

cat("=== Economic Value of Pollination to Timber Sector (AUD) ===\n\n")
print(summary(pollination_value))
cat("\nPercentiles (5th, 50th, 95th):\n")
print(quantile(pollination_value, c(0.05, 0.50, 0.95)))

# ---- 6. Density plot ---------------------------------------------------------

p_econ <- ggplot(data.frame(pollination_value), aes(x = pollination_value)) +
  geom_density(
    fill = "#f4a261", color = "#e76f51",
    alpha = 0.7, linewidth = 1
  ) +
  geom_vline(
    xintercept = quantile(pollination_value, 0.5),
    color = "darkred", linetype = "dashed", linewidth = 1
  ) +
  scale_x_continuous(
    labels = scales::label_number(scale = 1e-6, suffix = "M"),
    name   = "Estimated Annual Pollination Value (AUD)"
  ) +
  scale_y_continuous(name = "Relative Probability Density") +
  labs(
    title    = "Estimated Economic Value of P. poliocephalus Pollination to Timber Sector",
    subtitle = "Monte Carlo Simulation (n = 10,000)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold", size = 14, hjust = 0),
    plot.subtitle = element_text(size = 11, hjust = 0),
    axis.title    = element_text(face = "bold", size = 13),
    axis.text     = element_text(size = 12),
    panel.grid.minor = element_blank()
  )

print(p_econ)

ggsave(
  filename = "output/figures/fig_pollination_economic_value.png",
  plot     = p_econ,
  width    = 10, height = 6, dpi = 300
)

cat("\nFigure saved to output/figures/fig_pollination_economic_value.png\n")
