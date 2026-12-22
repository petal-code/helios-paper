library(dplyr)
library(ggplot2)
library(patchwork)

folder <- here::here("figures", "computational_performance")

timings <- readr::read_csv(
  file.path(folder, "timings.csv"),
  show_col_types = FALSE
)

results_summary <- timings |>
  group_by(version, human_population, years) |>
  summarise(
    replicates = n(),
    across(
      c(total_seconds, peak_memory_mb),
      list(median = median, min = min, max = max)
    ),
    .groups = "drop"
  )

readr::write_csv(results_summary, file.path(folder, "results_summary.csv"))

# Speed-up of v1.0 relative to the previous version, for matching cases. Mean infection prevalence
# is included to check that both versions simulate similar dynamics.
timings |>
  group_by(version, human_population, years) |>
  summarise(
    seconds = median(total_seconds),
    prevalence = mean(mean_I_proportion),
    .groups = "drop"
  ) |>
  tidyr::pivot_wider(
    names_from = version,
    values_from = c(seconds, prevalence)
  ) |>
  filter(!is.na(seconds_previous), !is.na(seconds_v1.0)) |>
  mutate(speed_up = seconds_previous / seconds_v1.0) |>
  as.data.frame() |>
  print(digits = 3)

figure_theme <- theme_minimal() +
  theme(
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 8),
    panel.grid.minor = element_blank(),
    plot.tag = element_text(face = "bold"),
    plot.margin = margin(5, 15, 5, 5)
  )

timing_panel <- function(data, x) {
  ggplot(data, aes(x = .data[[x]], y = total_seconds / 60)) +
    stat_summary(
      fun = median,
      geom = "line",
      linewidth = 0.8,
      colour = "#257de0"
    ) +
    geom_point(size = 1.8, alpha = 0.7, colour = "#257de0") +
    scale_y_continuous(limits = c(0, NA), expand = expansion(c(0, 0.05))) +
    labs(y = "Run time (minutes)") +
    figure_theme
}

v1 <- filter(timings, version == "v1.0")
by_population <- filter(v1, years == 1)
by_duration <- filter(v1, human_population == 50000)

plot_population <- timing_panel(by_population, "human_population") +
  scale_x_continuous(labels = scales::comma) +
  labs(x = "Population size (simulated for one year)", tag = "A")
plot_duration <- timing_panel(by_duration, "years") +
  # The label for two years would overlap the one for one year
  scale_x_continuous(breaks = setdiff(unique(by_duration$years), 2)) +
  labs(x = "Years simulated (population of 50,000)", tag = "B")

ggsave(
  file.path(folder, "plot.png"),
  plot = plot_population + plot_duration,
  h = 3,
  w = 7.5,
  dpi = 600
)
