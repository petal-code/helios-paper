source(here::here("packages.R"))

theme_set(theme_minimal())

# Shows how the setting-specific riskiness ratio R_s depends on the pathogen
# decay rate k_D and the infection probability per inhaled unit r. Both are
# pathogen-specific, but a single value of each is used for both archetypes.
# Because only the ratio of infection probabilities enters the model, r very
# nearly cancels, while k_D does not.

# Wells-Riley parameters, as used to parameterise between-location riskiness
emission_rate <- 27 # infectious units emitted per infectious person per hour
infection_prob_per_unit <- 1.37e-2 # probability of infection per inhaled unit
breathing_rate <- 0.45 # m^3 per hour
room_height <- 2.5 # m
occupancy <- 100 # room occupants; cancels from the ratio

# Decay rate used throughout the manuscript, from a SARS-CoV-2 source
decay_rate_manuscript <- 0.64 # per hour

# Floor area per person, dwell time and the ACH range of each setting type
settings <- tibble(
  setting = c("School", "Workplace", "Household", "Leisure"),
  area_per_person = c(3.33, 10, 20, 2),
  dwell_time = c(8, 8, 12, 2.5),
  ach_min = c(0.10, 0.22, 0.21, 0.22),
  ach_max = c(2.90, 4.84, 1.48, 4.84)
)

# Wells-Riley probability of infection for a single exposure, using the
# transient airborne concentration evaluated at the dwell time. The transient
# term matters only where the dwell time is short relative to 1 / (ACH + k_D),
# which among these settings is leisure alone.
infection_probability <- function(ach, area_per_person, dwell_time, k, r) {
  volume <- occupancy * area_per_person * room_height
  alpha <- ach + k
  concentration <- emission_rate /
    (volume * alpha) *
    (1 - exp(-alpha * dwell_time))
  1 - exp(-r * breathing_rate * concentration * dwell_time)
}

# Riskiness ratio: infection probability at the least ventilated location
# divided by that at the most ventilated location of the same setting type
riskiness_ratio <- function(setting_row, k, r) {
  p <- function(ach) {
    infection_probability(
      ach,
      setting_row$area_per_person,
      setting_row$dwell_time,
      k,
      r
    )
  }
  p(setting_row$ach_min) / p(setting_row$ach_max)
}

ratio_over <- function(k_values, r_values) {
  expand_grid(setting = settings$setting, k = k_values, r = r_values) |>
    rowwise() |>
    mutate(
      ratio = riskiness_ratio(settings[settings$setting == setting, ], k, r)
    ) |>
    ungroup() |>
    mutate(setting = factor(setting, levels = settings$setting))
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
published <- c(School = 4.75, Workplace = 6.35, Household = 2.5, Leisure = 5.5)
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
