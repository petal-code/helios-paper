source(here::here("packages.R"))

theme_set(theme_minimal(base_size = 11))

# The decay rate simulations viewed as a sensitivity analysis on the ventilation
# range: see ventilation_scenarios in R/decay_sensitivity.R. Run after
# analyse_results.R
range_levels <- c("Narrower", "Assumed", "Wider")

# A: ventilation ranges simulated for influenza A/B, with their riskiness ratios.
# The assumed range uses the published ratios, which are those in the main analysis
ranges <- ventilation_scenarios |>
  filter(archetype == "flu") |>
  crossing(riskiness_settings) |>
  mutate(
    upper = map2_dbl(setting, decay_rate, equivalent_ach_max),
    ratio = if_else(
      range == "Assumed",
      ratio,
      map2_dbl(setting, decay_rate, riskiness_ratio)
    ),
    range = factor(range, levels = rev(range_levels)),
    setting = recode_factor(
      setting,
      school = "School",
      workplace = "Workplace",
      leisure = "Leisure",
      household = "Household"
    )
  )

plot_ranges <- ggplot(ranges, aes(y = range)) +
  geom_segment(
    aes(x = ach_min, xend = upper, yend = range),
    linewidth = 1.6,
    col = "grey25"
  ) +
  geom_text(
    aes(x = upper + 0.2, label = sprintf("R[s] == '%.2f'", ratio)),
    parse = TRUE,
    hjust = 0,
    size = 2.8,
    col = "grey25"
  ) +
  facet_grid(rows = vars(setting), switch = "y") +
  scale_x_continuous(
    breaks = seq(0, 10, 2),
    limits = c(0, 11),
    expand = expansion(mult = c(0.02, 0))
  ) +
  labs(x = expression("Air changes per hour" ~ (h^-1)), y = NULL) +
  theme(
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0, hjust = 1),
    panel.grid.major.y = element_blank()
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

shared_theme <- theme(
  legend.position = "bottom",
  panel.grid.minor = element_blank(),
  strip.text = element_text(face = "bold")
)

plot_ventilation <- cowplot::plot_grid(
  plot_ranges + shared_theme,
  plot_reduction + shared_theme,
  rel_widths = c(1, 1.15),
  labels = "AUTO",
  label_size = 13
)

ggsave(
  here::here("figures", "decay_sensitivity", "ventilation.png"),
  plot = plot_ventilation,
  h = 4,
  w = 9.5,
  dpi = 600,
  bg = "white"
)
