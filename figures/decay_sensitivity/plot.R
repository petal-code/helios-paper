source(here::here("packages.R"))

theme_set(theme_minimal())

# Shows how the setting-specific riskiness ratio R_s depends on the pathogen
# decay rate k_D and the infection probability per inhaled unit r. Both are
# pathogen-specific, but a single value of each is used for both archetypes.
# Because only the ratio of infection probabilities enters the model, r very
# nearly cancels, while k_D does not.

setting_labels <- stringr::str_to_title(riskiness_settings$setting)

ratio_over <- function(k_values, r_values) {
  expand_grid(
    setting = riskiness_settings$setting,
    k = k_values,
    r = r_values
  ) |>
    rowwise() |>
    mutate(ratio = riskiness_ratio(setting, k, r)) |>
    ungroup() |>
    mutate(
      setting = factor(
        stringr::str_to_title(setting),
        levels = setting_labels
      )
    )
}

# Measured airborne decay rates for the two pathogens. Influenza A is humidity
# dependent and its lower bound falls below the plotted range, so only its
# upper bound is marked with a point. The two ranges overlap between 0.24 and
# 1.39, which is shaded.
decay_ranges <- tibble(
  pathogen = c("Influenza A", "SARS-CoV-2"),
  lower = c(0.1, 0.24),
  upper = c(2, 1.39),
  lower_measured = c(FALSE, TRUE),
  y = c(0.35, 0.95)
)
overlap <- c(0.24, 1.39)

decay_curves <- ratio_over(seq(0.1, 3, by = 0.01), infection_prob_per_unit)

plot_decay <- decay_curves |>
  ggplot(aes(x = k, y = ratio)) +
  annotate(
    "rect",
    xmin = overlap[1],
    xmax = overlap[2],
    ymin = 0,
    ymax = Inf,
    fill = "grey80",
    alpha = 0.35
  ) +
  geom_vline(
    xintercept = decay_rate_manuscript,
    linetype = "dashed",
    col = "grey40",
    linewidth = 0.4
  ) +
  geom_line(aes(col = setting), linewidth = 0.9) +
  geom_segment(
    data = decay_ranges,
    aes(x = lower, xend = upper, y = y, yend = y),
    inherit.aes = FALSE,
    col = "grey25",
    linewidth = 1.1
  ) +
  geom_point(
    data = decay_ranges,
    aes(x = upper, y = y),
    inherit.aes = FALSE,
    col = "grey25",
    size = 1.6
  ) +
  geom_point(
    data = filter(decay_ranges, lower_measured),
    aes(x = lower, y = y),
    inherit.aes = FALSE,
    col = "grey25",
    size = 1.6
  ) +
  geom_text(
    data = decay_ranges,
    aes(x = upper + 0.08, y = y, label = pathogen),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3,
    col = "grey25"
  ) +
  scale_x_continuous(breaks = seq(0, 3, 0.5), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 12, 2), expand = c(0, 0)) +
  coord_cartesian(xlim = c(0.1, 3), ylim = c(0, 12)) +
  scale_colour_viridis_d(end = 0.9, direction = -1) +
  labs(
    x = expression("Pathogen decay rate" ~ k[D] ~ (h^-1)),
    y = expression("Riskiness ratio" ~ R[s]),
    col = "Setting"
  ) +
  theme(
    legend.position = c(0.98, 0.98),
    legend.justification = c(1, 1),
    legend.background = element_rect(fill = "white", colour = "grey80"),
    panel.grid.minor = element_blank()
  )

ggsave(
  here::here("figures", "decay_sensitivity", "plot.png"),
  plot = plot_decay,
  h = 4,
  w = 6,
  dpi = 600
)

# Riskiness ratio at the decay rate used in the manuscript and at the bounds of
# the influenza range, alongside the published values
published <- setNames(riskiness_settings$ratio, setting_labels)
ratio_over(c(0.1, decay_rate_manuscript, 1, 2), infection_prob_per_unit) |>
  select(setting, k, ratio) |>
  pivot_wider(names_from = k, values_from = ratio, names_prefix = "k=") |>
  mutate(published = published[as.character(setting)]) |>
  as.data.frame() |>
  print(digits = 3)

# The ratio is almost independent of r: only the saturation of the exponential
# depends on it, and the infection probabilities here are small
ratio_over(
  decay_rate_manuscript,
  infection_prob_per_unit * c(0.01, 0.1, 1, 10)
) |>
  select(setting, r, ratio) |>
  pivot_wider(names_from = r, values_from = ratio) |>
  as.data.frame() |>
  print(digits = 4)
