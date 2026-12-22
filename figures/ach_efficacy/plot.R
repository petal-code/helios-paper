source(here::here("packages.R"))

theme_set(theme_minimal())

# Illustrative steady-state Wells–Riley calculation for the long-range
# airborne component of the force of infection. Overall efficacy is f * e.
decay_rate <- 0.64 # per hour
baseline_ach_values <- c(0.5, 1, 2, 4)
assumed_efficacies <- c(0.2, 0.4, 0.6, 0.8, 1)

efficacy_from_delta <- function(baseline_ach, delta) {
  delta / (baseline_ach + decay_rate + delta)
}

# A target of 100% requires infinite additional eACH.
delta_from_efficacy <- function(baseline_ach, target) {
  (baseline_ach + decay_rate) * target / (1 - target)
}

efficacy_curves <- expand_grid(
  baseline_ach = baseline_ach_values,
  delta = seq(0, 30, by = 0.1)
) |>
  mutate(
    efficacy = efficacy_from_delta(baseline_ach, delta),
    baseline_label = format(baseline_ach, nsmall = 1)
  )

plot_ach_efficacy <- efficacy_curves |>
  ggplot(aes(x = delta, y = efficacy, col = baseline_label)) +
  geom_hline(
    yintercept = assumed_efficacies,
    linetype = "dashed",
    col = "grey75",
    linewidth = 0.3
  ) +
  geom_line(linewidth = 0.9) +
  scale_x_continuous(breaks = seq(0, 30, 5), expand = c(0, 0)) +
  scale_y_continuous(
    breaks = seq(0, 1, 0.2),
    labels = scales::label_percent(),
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  scale_colour_viridis_d(end = 0.9, direction = -1) +
  labs(
    x = "Additional equivalent air changes per hour",
    y = "Reduction in long-range airborne FOI",
    col = "Baseline ACH"
  ) +
  theme(
    legend.position = c(0.98, 0.02),
    legend.justification = c(1, 0),
    legend.background = element_rect(fill = "white", colour = "grey80"),
    panel.grid.minor = element_blank()
  )

ggsave(
  here::here("figures", "ach_efficacy", "plot.png"),
  plot = plot_ach_efficacy,
  h = 4,
  w = 6,
  dpi = 600
)

# Additional eACH required to reach each assumed efficacy when f = 1
expand_grid(
  baseline_ach = baseline_ach_values,
  efficacy = assumed_efficacies
) |>
  mutate(delta = delta_from_efficacy(baseline_ach, efficacy)) |>
  pivot_wider(names_from = efficacy, values_from = delta) |>
  as.data.frame() |>
  print(digits = 4)
