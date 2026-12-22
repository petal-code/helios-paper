source(here::here("packages.R"))

theme_set(theme_minimal())

simulations <- readr::read_csv(
  here::here("figures", "decay_sensitivity", "simulations.csv"),
  show_col_types = FALSE
) |>
  pivot_longer(
    c(epidemic_final_size, peak_daily_incidence),
    names_to = "metric",
    values_to = "value"
  )

# Every combination of scenario and seed should have been run once
stopifnot(
  !anyDuplicated(simulations[c(
    "archetype",
    "decay_rate",
    "coverage_type",
    "metric",
    "seed"
  )]),
  n_distinct(
    count(
      simulations,
      archetype,
      decay_rate,
      coverage_type,
      metric
    )$n
  ) ==
    1
)

# Percentage reductions relative to the simulation without AQIs for the same
# seed, and the additional reduction from targeting rather than random allocation
reductions <- simulations |>
  select(archetype, decay_rate, coverage_type, metric, iteration, value) |>
  pivot_wider(names_from = coverage_type, values_from = value) |>
  mutate(
    baseline = none,
    random = (none - random) / none,
    targeted_riskiness = (none - targeted_riskiness) / none,
    difference = targeted_riskiness - random
  ) |>
  select(-none) |>
  pivot_longer(
    c(random, targeted_riskiness, difference),
    names_to = "coverage_type",
    values_to = "pct_reduction"
  )

results_sensitivity <- reductions |>
  group_by(archetype, decay_rate, metric, coverage_type) |>
  summarise(
    n = n(),
    mean_baseline = mean(baseline),
    mean_pct_reduction = mean(pct_reduction),
    q05_pct_reduction = quantile(pct_reduction, 0.05),
    q95_pct_reduction = quantile(pct_reduction, 0.95),
    # For the difference, how often targeting did worse than random allocation
    n_below_zero = sum(pct_reduction < 0),
    .groups = "drop"
  )

# At the decay rate used in the manuscript, take the results of the main analysis,
# which used the same seeds, population and AQI coverage and efficacy
results_manuscript <- readr::read_csv(
  here::here("figures", "epidemic_scenario", "results_summary.csv"),
  show_col_types = FALSE
) |>
  filter(
    metric %in% unique(simulations$metric),
    near(efficacy, 0.6),
    near(coverage, 0) | near(coverage, 0.4)
  ) |>
  mutate(
    decay_rate = decay_rate_manuscript,
    coverage_type = recode(
      coverage_type,
      "Random" = "random",
      "Targeted" = "targeted_riskiness"
    )
  ) |>
  group_by(archetype, metric) |>
  mutate(mean_baseline = mean(mean_value[near(coverage, 0)])) |>
  ungroup() |>
  filter(near(coverage, 0.4)) |>
  select(
    archetype,
    decay_rate,
    metric,
    coverage_type,
    mean_baseline,
    mean_pct_reduction,
    q05_pct_reduction,
    q95_pct_reduction
  )

# The mean difference is the difference in means, but its percentiles are not
# available
results_manuscript <- results_manuscript |>
  bind_rows(
    results_manuscript |>
      group_by(archetype, decay_rate, metric, mean_baseline) |>
      summarise(
        mean_pct_reduction = mean_pct_reduction[
          coverage_type == "targeted_riskiness"
        ] -
          mean_pct_reduction[coverage_type == "random"],
        coverage_type = "difference",
        .groups = "drop"
      )
  ) |>
  mutate(n = 50)

results_summary <- bind_rows(results_sensitivity, results_manuscript) |>
  arrange(archetype, metric, coverage_type, decay_rate)

readr::write_csv(
  results_summary,
  here::here("figures", "decay_sensitivity", "results_summary.csv")
)

plot_simulations <- results_summary |>
  filter(coverage_type != "difference") |>
  mutate(
    archetype = recode_factor(
      archetype,
      "sars_cov_2" = "SARS-CoV-2",
      "flu" = "Influenza A/B"
    ),
    metric = recode_factor(
      metric,
      "epidemic_final_size" = "Final epidemic size",
      "peak_daily_incidence" = "Peak daily incidence"
    ),
    coverage_type = recode_factor(
      coverage_type,
      "random" = "Random",
      "targeted_riskiness" = "Targeted"
    )
  ) |>
  ggplot(
    aes(
      x = decay_rate,
      y = mean_pct_reduction,
      col = coverage_type,
      shape = coverage_type
    )
  ) +
  geom_vline(
    xintercept = decay_rate_manuscript,
    linetype = "dashed",
    col = "grey40",
    linewidth = 0.4
  ) +
  geom_line(linewidth = 0.7, position = position_dodge(width = 0.06)) +
  geom_pointrange(
    aes(ymin = q05_pct_reduction, ymax = q95_pct_reduction),
    linewidth = 0.6,
    size = 0.6,
    position = position_dodge(width = 0.06)
  ) +
  facet_grid(metric ~ archetype) +
  scale_x_continuous(breaks = seq(0, 2, 0.5), limits = c(0, 2.1)) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, NA)
  ) +
  scale_colour_manual(
    values = c("Random" = "#8a8a8a", "Targeted" = "#3b5fba")
  ) +
  labs(
    x = expression("Pathogen decay rate" ~ k[D] ~ (h^-1)),
    y = "Reduction relative to no AQIs",
    col = "Allocation",
    shape = "Allocation"
  ) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1, "lines"),
    strip.text = element_text(face = "bold")
  )

ggsave(
  here::here("figures", "decay_sensitivity", "simulations.png"),
  plot = plot_simulations,
  h = 5.5,
  w = 7,
  dpi = 600
)
