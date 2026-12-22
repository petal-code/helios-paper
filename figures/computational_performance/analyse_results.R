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
      c(setup_seconds, loop_seconds, total_seconds, peak_memory_mb),
      list(median = median, min = min, max = max)
    ),
    .groups = "drop"
  )

readr::write_csv(results_summary, file.path(folder, "results_summary.csv"))

# Speed-up of v1.0 relative to the previous version, for matching cases
timings |>
  group_by(version, human_population, years) |>
  summarise(
    loop = median(loop_seconds),
    total = median(total_seconds),
    prevalence = mean(mean_I_proportion),
    .groups = "drop"
  ) |>
  tidyr::pivot_wider(
    names_from = version,
    values_from = c(loop, total, prevalence)
  ) |>
  filter(!is.na(loop_previous), !is.na(loop_v1.0)) |>
  mutate(
    loop_speedup = loop_previous / loop_v1.0,
    total_speedup = total_previous / total_v1.0
  ) |>
  as.data.frame() |>
  print(digits = 3)

# How run time scales: the exponent b in time = a * x^b, where one is proportional
scaling_exponent <- function(data, x, y) {
  unname(coef(lm(log(data[[y]]) ~ log(data[[x]])))[2])
}

components <- c(
  setup_seconds = "Population set-up",
  loop_seconds = "Simulation"
)
cols <- c("Population set-up" = "#f47230", "Simulation" = "#257de0")

figure_theme <- theme_minimal() +
  theme(
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 8),
    panel.grid.minor = element_blank(),
    plot.tag = element_text(face = "bold")
  )

timing_panel <- function(data, x) {
  data <- data |>
    tidyr::pivot_longer(
      all_of(names(components)),
      names_to = "component",
      values_to = "seconds"
    ) |>
    mutate(component = factor(components[component], levels = components))
  medians <- data |>
    group_by(component, .data[[x]]) |>
    summarise(seconds = median(seconds), .groups = "drop")

  ggplot(data, aes(x = .data[[x]], y = seconds / 60, colour = component)) +
    geom_line(data = medians, linewidth = 0.8) +
    geom_point(size = 1.8, alpha = 0.7) +
    scale_colour_manual(values = cols) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(c(0, 0.05))) +
    labs(y = "Run time (minutes)", colour = NULL) +
    figure_theme
}

v1 <- filter(timings, version == "v1.0")
by_population <- filter(v1, years == 1)
by_duration <- filter(v1, human_population == 50000)

plot_population <- timing_panel(by_population, "human_population") +
  scale_x_continuous(labels = scales::comma) +
  labs(x = "Population size (simulated for one year)", tag = "A")
plot_duration <- timing_panel(by_duration, "years") +
  scale_x_continuous(breaks = unique(by_duration$years)) +
  labs(x = "Years simulated (population of 50,000)", tag = "B")

ggsave(
  file.path(folder, "plot.png"),
  plot = plot_population +
    plot_duration +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom"),
  h = 3.5,
  w = 7.5,
  dpi = 600
)

cat(
  "Scaling exponents\n",
  "  simulation, by population:",
  scaling_exponent(by_population, "human_population", "loop_seconds"),
  "\n",
  "  set-up, by population (50,000 and above):",
  scaling_exponent(
    filter(by_population, human_population >= 50000),
    "human_population",
    "setup_seconds"
  ),
  "\n",
  "  simulation, by duration:",
  scaling_exponent(by_duration, "years", "loop_seconds"),
  "\n",
  "  peak memory, by population (50,000 and above):",
  scaling_exponent(
    filter(by_population, human_population >= 50000),
    "human_population",
    "peak_memory_mb"
  ),
  "\n"
)
