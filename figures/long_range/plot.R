source(here::here("packages.R"))

theme_set(theme_minimal())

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
    e_label = fct_rev(factor(
      scales::percent(e, accuracy = 1),
      c("40%", "60%", "80%", "100%")
    ))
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
    values = c(
      "40%" = "#8FB0E8",
      "60%" = "#5083DB",
      "80%" = "#395D9C",
      "100%" = "#253B65"
    )
  ) +
  labs(
    x = expression(
      "Proportion of transmission that is long-range" ~ (italic(f))
    ),
    y = "Reduction relative to no AQIs",
    col = expression("Long-range transmission prevented by AQIs" ~ (italic(e)))
  ) +
  guides(colour = guide_legend(reverse = TRUE)) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1, "lines"),
    strip.text = element_text(face = "bold")
  )

ggsave(
  here::here("figures", "long_range", "plot.png"),
  plot = plot_long_range,
  h = 5.5,
  w = 7,
  dpi = 600
)
