source(here::here("packages.R"))

# Extend the manuscript palettes with a darker shade for 100%.
colours <- c(
  c(efficacy_colours$sars_cov_2, "100%" = "#09132E"),
  c(efficacy_colours$flu, "100%" = "#300817")
)
colour_keys <- paste(
  rep(c("SARS-CoV-2", "Influenza A/B"), each = 4),
  names(colours)
)

results <- long_range_results() |>
  filter(metric %in% c("annual_incidence", "epidemic_final_size")) |>
  mutate(
    archetype = recode_factor(
      archetype,
      "sars_cov_2" = "SARS-CoV-2",
      "flu" = "Influenza A/B"
    ),
    metric = recode_factor(
      metric,
      "annual_incidence" = "Annualized incidence\n(endemic)",
      "epidemic_final_size" = "Final epidemic size\n(epidemic)"
    ),
    e_label = paste(archetype, scales::percent(e, accuracy = 1))
  )

# Without long-range transmission AQIs have no effect, whatever their performance
origin <- distinct(results, archetype, metric, e_label) |>
  mutate(f = 0, mean = 0)

plot_long_range <- results |>
  ggplot(aes(x = f, y = mean, col = e_label)) +
  geom_line(data = bind_rows(origin, results), linewidth = 0.7) +
  geom_pointrange(
    aes(ymin = q05, ymax = q95),
    linewidth = 0.5,
    size = 0.4
  ) +
  facet_grid(metric ~ archetype) +
  scale_x_continuous(
    breaks = seq(0, 1, 0.25),
    labels = scales::label_percent()
  ) +
  scale_y_continuous(
    breaks = seq(0, 0.5, 0.1),
    labels = scales::label_percent(accuracy = 1),
    limits = c(0, NA)
  ) +
  scale_colour_manual(
    values = setNames(colours, colour_keys),
    breaks = colour_keys,
    labels = names(colours)
  ) +
  labs(
    x = expression(
      "Proportion of transmission that is long-range" ~ (italic(f))
    ),
    y = "Reduction relative to no AQIs",
    col = expression("Long-range transmission prevented by AQIs" ~ (italic(e)))
  ) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_results() +
  theme(
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1, "lines")
  )

ggsave(
  here::here("figures", "long_range", "plot.png"),
  plot = plot_long_range,
  h = 4.5,
  w = 6.5,
  dpi = 600
)
