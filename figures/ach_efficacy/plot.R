source(here::here("packages.R"))

theme_set(theme_minimal())

# Maps the assumed AQI efficacies explored in the manuscript onto the change in
# equivalent air changes per hour (eACH) that would produce them, using the
# Wells-Riley parameterisation described in the Methods. AQIs are represented in
# the simulation model as fixed proportional reductions in the force of
# infection, so this mapping is illustrative only.

# Wells-Riley parameters, as used to parameterise between-location riskiness
emission_rate <- 27 # infectious units emitted per infectious person per hour
decay_rate <- 0.64 # pathogen decay rate, per hour
infection_prob_per_unit <- 1.37e-2 # probability of infection per inhaled unit
breathing_rate <- 0.45 # m^3 per hour
room_height <- 2.5 # m

# Floor area per person and dwell time alter the efficacy associated with a
# given change in eACH by less than one percentage point, so school values are
# used throughout and curves are distinguished by baseline ventilation instead.
area_per_person <- 3.33 # m^2
dwell_time <- 8 # hours

baseline_ach_values <- c(0.5, 1, 2, 4)
assumed_efficacies <- c(0.2, 0.4, 0.6, 0.8, 1)

# Wells-Riley probability of infection for a single exposure
infection_probability <- function(ach) {
  volume <- area_per_person * room_height
  concentration <- emission_rate / (volume * (ach + decay_rate))
  1 -
    exp(-infection_prob_per_unit * breathing_rate * concentration * dwell_time)
}

# Proportional reduction in infection probability from adding eACH to a
# location with the given baseline ventilation rate
efficacy_from_delta <- function(baseline_ach, delta) {
  1 -
    infection_probability(baseline_ach + delta) /
      infection_probability(baseline_ach)
}

# Additional eACH needed to reach a target efficacy. Efficacy approaches one
# only asymptotically, so an efficacy of one is unattainable.
delta_from_efficacy <- function(baseline_ach, target) {
  if (target >= 1) {
    return(NA_real_)
  }
  uniroot(
    function(delta) efficacy_from_delta(baseline_ach, delta) - target,
    interval = c(0, 1e4)
  )$root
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
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  scale_colour_viridis_d(end = 0.9, direction = -1) +
  labs(
    x = "Additional equivalent air changes per hour",
    y = "Reduction in airborne transmission",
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

# Additional eACH required to reach each assumed efficacy
expand_grid(
  baseline_ach = baseline_ach_values,
  efficacy = assumed_efficacies
) |>
  rowwise() |>
  mutate(delta = delta_from_efficacy(baseline_ach, efficacy)) |>
  ungroup() |>
  pivot_wider(names_from = efficacy, values_from = delta) |>
  as.data.frame() |>
  print(digits = 3)
