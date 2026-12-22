source(here::here("packages.R"))

theme_set(theme_minimal(base_size = 11))

# The decay rate simulations viewed as a sensitivity analysis on the ventilation
# range: see ventilation_scenarios in R/decay_sensitivity.R. Run after
# analyse_results.R
setting_labels <- c(
  school = "School",
  workplace = "Workplace",
  household = "Household",
  leisure = "Leisure"
)
range_levels <- c("Narrower", "Assumed", "Wider")

# A: riskiness ratio against the upper end of the ACH range
ratio_at <- function(setting, ach_max) {
  row <- riskiness_settings[riskiness_settings$setting == setting, ]
  p <- function(ach) {
    infection_probability(
      ach,
      row$area_per_person,
      row$dwell_time,
      decay_rate_manuscript,
      infection_prob_per_unit
    )
  }
  p(row$ach_min) / p(ach_max)
}

curves <- riskiness_settings |>
  select(setting, ach_min) |>
  # Up to the widest range simulated, which is that at the lowest decay rate
  mutate(
    ach_max = map2(setting, ach_min, \(setting, x) {
      seq(x, equivalent_ach_max(setting, 0.24), length.out = 300)
    })
  ) |>
  unnest(ach_max) |>
  mutate(ratio = map2_dbl(setting, ach_max, ratio_at))

simulated <- ventilation_scenarios |>
  filter(archetype == "flu") |>
  crossing(setting = names(setting_labels)) |>
  mutate(
    ach_max = map2_dbl(setting, decay_rate, equivalent_ach_max),
    ratio = map2_dbl(setting, ach_max, ratio_at)
  )

label_settings <- function(df) {
  mutate(df, setting = factor(setting_labels[setting], levels = setting_labels))
}

plot_ratio <- ggplot(
  label_settings(curves),
  aes(x = ach_max, y = ratio, col = setting)
) +
  geom_line(linewidth = 0.8) +
  geom_point(
    data = label_settings(simulated),
    aes(fill = range == "Assumed"),
    shape = 21,
    size = 2.4,
    stroke = 0.9,
    show.legend = c(colour = FALSE, fill = TRUE)
  ) +
  scale_fill_manual(
    values = c("FALSE" = "white", "TRUE" = "grey15"),
    labels = c("FALSE" = "Narrower or wider", "TRUE" = "Assumed"),
    breaks = c("TRUE", "FALSE")
  ) +
  scale_colour_viridis_d(end = 0.9, direction = -1) +
  scale_x_continuous(breaks = seq(0, 8, 2), limits = c(0, 9)) +
  scale_y_continuous(breaks = seq(0, 12, 2), limits = c(0, 12)) +
  labs(
    x = expression("Upper end of ACH range" ~ (h^-1)),
    y = expression("Riskiness ratio" ~ R[s]),
    col = NULL,
    fill = NULL
  ) +
  guides(
    colour = guide_legend(order = 1, nrow = 2),
    fill = guide_legend(
      order = 2,
      nrow = 2,
      override.aes = list(col = "grey15")
    )
  )

# B: reduction in final epidemic size for each ventilation range
reductions <- decay_sensitivity_summary() |>
  filter(metric == "epidemic_final_size", coverage_type != "difference") |>
  inner_join(ventilation_scenarios, by = c("archetype", "decay_rate")) |>
  mutate(
    range = factor(range, levels = range_levels),
    archetype = recode_factor(
      archetype,
      sars_cov_2 = "SARS-CoV-2",
      flu = "Influenza A/B"
    ),
    coverage_type = recode(
      coverage_type,
      random = "Random",
      targeted_riskiness = "Targeted"
    )
  )
stopifnot(nrow(reductions) == 12)

plot_reduction <- ggplot(
  reductions,
  aes(
    x = range,
    y = mean_pct_reduction,
    col = coverage_type,
    shape = coverage_type,
    group = coverage_type
  )
) +
  geom_line(linewidth = 0.7, position = position_dodge(width = 0.15)) +
  geom_pointrange(
    aes(ymin = min_pct_reduction, ymax = max_pct_reduction),
    linewidth = 0.6,
    size = 0.5,
    position = position_dodge(width = 0.15)
  ) +
  facet_wrap(~archetype) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, NA)
  ) +
  scale_colour_manual(
    values = c("Random" = "#8a8a8a", "Targeted" = "#3b5fba")
  ) +
  labs(
    x = "Ventilation range",
    y = "Reduction in final epidemic size",
    col = "Allocation",
    shape = "Allocation"
  )

plot_ventilation <- plot_ratio +
  plot_reduction +
  plot_layout(widths = c(1, 1.45)) +
  plot_annotation(tag_levels = "A") &
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.tag = element_text(face = "bold")
  )

ggsave(
  here::here("figures", "decay_sensitivity", "ventilation.png"),
  plot = plot_ventilation,
  h = 4.3,
  w = 9,
  dpi = 600
)
