source(here::here("packages.R"))

source(here::here("figures", "epidemic_scenario", "version.R"))

simulation_settings <- readRDS(
  file.path(data_dir, paste0("figure_4_simulation_settings-", version, ".rds"))
)
files <- list.files(
  path = file.path(data_dir, version),
  pattern = "_output\\.rds$",
  full.names = TRUE
)
stopifnot(length(files) == nrow(simulation_settings))

get_results <- function(sim) {
  df <- pivot_to_long(sim$simulation$result)
  results <- list(
    "epidemic_final_size" = epidemic_final_size(df),
    "time_to_peak_infections" = time_to_peak_infections(
      df,
      dt = sim$parameters$dt
    ),
    "peak_daily_incidence" = peak_daily_incidence(
      df,
      dt = sim$parameters$dt,
      per = 1000
    ),
    "id" = sim$parameters$id,
    "seed" = sim$parameters$seed
  )
  return(results)
}

results <- purrr::map_dfr(
  files,
  \(f) {
    sim <- readRDS(f)
    get_results(sim)
  },
  .progress = TRUE
) |>
  arrange(id)

stopifnot(
  identical(results$id, simulation_settings$id),
  all(results$seed == simulation_settings$seed)
)

results <- left_join(results, simulation_settings, by = c("id", "seed"))

results_long <- results |>
  tidyr::pivot_longer(
    cols = c(
      "epidemic_final_size",
      "time_to_peak_infections",
      "peak_daily_incidence"
    ),
    names_to = "metric",
    values_to = "value"
  )

# Note: Any results with coverage == 0 would work as a baseline. The efficacy
# and coverage_type do not matter in that case. However, we select a single
# set of results in order to have the sample number of baseline samples as we
# have for other results.
baseline_results <- results_long |>
  filter(
    coverage == 0,
    efficacy == 0.2,
    coverage_type == "random"
  ) |>
  select(
    iteration,
    archetype,
    metric,
    value_baseline = value
  )

results_long <- results_long |>
  left_join(
    baseline_results,
    by = c("iteration", "archetype", "metric")
  ) |>
  mutate(
    pct_reduction = dplyr::case_when(
      is.na(value_baseline) ~ NA_real_,
      value_baseline == 0 ~ NA_real_,
      TRUE ~ (value_baseline - value) / value_baseline
    )
  )

pct <- function(x) {
  paste0(x * 100, "%")
}

update_labels <- function(df) {
  df |>
    mutate(
      coverage_type = case_when(
        coverage_type == "random" ~ "Random",
        coverage_type == "targeted_riskiness" ~ "Targeted",
      ),
      metric_label = case_when(
        metric == "epidemic_final_size" ~ "Final epidemic\nsize",
        metric == "time_to_peak_infections" ~ "Time to peak infections",
        metric == "peak_daily_incidence" ~
          "Peak daily incidence\nper 1,000 population"
      ),
      metric_reduction_label = case_when(
        metric == "epidemic_final_size" ~
          "Final size\nreduction",
        metric == "peak_daily_incidence" ~
          "Peak incidence\nreduction",
        TRUE ~ metric_label
      ),
      archetype_label = case_when(
        archetype == "flu" ~ "Influenza",
        archetype == "sars_cov_2" ~ "SARS-CoV-2"
      ),
      coverage_label = "Coverage strategy",
      efficacy_label = "Efficacy",
      coverage_fct = factor(
        pct(coverage),
        levels = pct(sort(unique(coverage)))
      ),
      efficacy_fct = factor(
        pct(efficacy),
        levels = pct(sort(unique(efficacy)))
      )
    )
}

results_summary <- results_long |>
  group_by(coverage_type, coverage, archetype, efficacy, metric) |>
  summarise(
    mean_value = mean(value, na.rm = TRUE),
    q05_value = quantile(value, 0.05, na.rm = TRUE),
    q95_value = quantile(value, 0.95, na.rm = TRUE),
    sd_value = sd(value, na.rm = TRUE),
    mean_pct_reduction = mean(pct_reduction, na.rm = TRUE),
    q05_pct_reduction = quantile(pct_reduction, 0.05, na.rm = TRUE),
    q95_pct_reduction = quantile(pct_reduction, 0.95, na.rm = TRUE),
    sd_pct_reduction = sd(pct_reduction, na.rm = TRUE),
    .groups = "drop"
  ) |>
  update_labels()

pointrange_plot_metric <- function(metric, archetype) {
  df <- results_summary |>
    filter(
      metric == .env$metric,
      archetype_label == .env$archetype,
      efficacy > 0.2,
      efficacy < 1
    )

  ggplot(df, aes(x = coverage_fct, col = efficacy_fct)) +
    geom_line(aes(y = mean_value, group = efficacy_fct)) +
    geom_pointrange(
      aes(
        y = mean_value,
        ymin = q05_value,
        ymax = q95_value
      ),
      size = 0.4,
      linewidth = 0.3,
      position = position_dodge(width = 0.1)
    ) +
    ggh4x::facet_nested(
      . ~ coverage_type
    ) +
    scale_x_discrete(breaks = c("0%", "20%", "60%", "100%")) +
    labs(
      x = "Coverage",
      col = "Efficacy",
      y = df$metric_label[1]
    ) +
    theme_results()
}

heatmap_plot_metric <- function(metric, archetype) {
  df <- results_summary |>
    filter(
      metric == .env$metric,
      archetype_label == .env$archetype,
      coverage > 0
    )

  ggplot(df, aes(x = coverage_fct, y = efficacy_fct)) +
    geom_tile(aes(fill = mean_pct_reduction)) +
    coord_fixed(ratio = 1) +
    ggh4x::facet_nested(
      . ~ coverage_type
    ) +
    scale_x_discrete(breaks = c("0%", "20%", "60%", "100%")) +
    labs(
      x = "Coverage",
      y = "Efficacy",
      fill = df$metric_reduction_label[1]
    ) +
    theme_results() +
    theme(
      panel.grid = element_blank(),
      legend.key.width = unit(13, "pt"),
      legend.key.height = unit(6, "pt"),
      legend.margin = margin(0, 0, 0, 0),
      legend.title = element_text(margin = margin(r = 10))
    )
}

# N.B.: Time to peak is questionable as metric: include in appendix?

final_size_flu_pointrange <- pointrange_plot_metric(
  "epidemic_final_size",
  "Influenza"
) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = efficacy_colours$flu)

peak_incidence_flu_pointrange <- pointrange_plot_metric(
  "peak_daily_incidence",
  "Influenza"
) +
  scale_colour_manual(values = efficacy_colours$flu)

final_size_flu_heatmap <- heatmap_plot_metric(
  "epidemic_final_size",
  "Influenza"
) +
  ggplot2::scale_fill_viridis_c(
    option = "magma",
    labels = scales::percent,
    direction = -1,
    breaks = c(0, 0.5, 1),
    limits = c(0, 1)
  )

peak_incidence_flu_heatmap <- heatmap_plot_metric(
  "peak_daily_incidence",
  "Influenza"
) +
  ggplot2::scale_fill_viridis_c(
    option = "magma",
    labels = scales::percent,
    direction = -1,
    breaks = c(0, 0.5, 1),
    limits = c(0, 1)
  )

final_size_covid_pointrange <- pointrange_plot_metric(
  "epidemic_final_size",
  "SARS-CoV-2"
) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = efficacy_colours$sars_cov_2)

peak_incidence_covid_pointrange <- pointrange_plot_metric(
  "peak_daily_incidence",
  "SARS-CoV-2"
) +
  scale_colour_manual(values = efficacy_colours$sars_cov_2)

final_size_covid_heatmap <- heatmap_plot_metric(
  "epidemic_final_size",
  "SARS-CoV-2"
) +
  ggplot2::scale_fill_viridis_c(
    option = "mako",
    labels = scales::percent,
    direction = -1,
    breaks = c(0, 0.5, 1),
    limits = c(0, 1)
  )

peak_incidence_covid_heatmap <- heatmap_plot_metric(
  "peak_daily_incidence",
  "SARS-CoV-2"
) +
  ggplot2::scale_fill_viridis_c(
    option = "mako",
    labels = scales::percent,
    direction = -1,
    breaks = c(0, 0.5, 1),
    limits = c(0, 1)
  )

# Show the shared efficacy legend between the two line plots for each pathogen.
row1 <- final_size_covid_pointrange + final_size_covid_heatmap
row2 <- (peak_incidence_covid_pointrange + guides(colour = "none")) +
  peak_incidence_covid_heatmap
row3 <- final_size_flu_pointrange + final_size_flu_heatmap
row4 <- (peak_incidence_flu_pointrange + guides(colour = "none")) +
  peak_incidence_flu_heatmap

plot <- row1 /
  row2 /
  row3 /
  row4 +
  plot_annotation(tag_levels = "A") &
  theme(plot.margin = margin(1, 1, 1, 1))

ggsave(
  filename = here::here("figures", "epidemic_scenario", "plot.png"),
  plot = plot,
  width = 6.5,
  height = 7.75,
  units = "in",
  dpi = 600
)

readr::write_csv(
  results_summary,
  here::here("figures", "epidemic_scenario", "results_summary.csv")
)
