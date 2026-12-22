source(here::here("packages.R"))

dir_sim <- here::here("figures", "endemic_scenario", "outputs")

files <- list.files(
  path = dir_sim,
  pattern = "\\.rds$",
  full.names = TRUE
)

if (length(files) == 0L) {
  stop("No archived simulation outputs found in ", dir_sim)
}

read_simulation <- function(filepath) {
  simulation_file <- readRDS(filepath)
  dt <- simulation_file$parameters$dt
  pop_size <- 50000

  simulation_file$simulation$result |>
    mutate(
      days = timestep * dt,
      year = floor(days / 365) + 1, # Year 1 is the first year simulated
      filename = basename(filepath),
      archetype = simulation_file$parameters$archetype_label,
      coverage = round(simulation_file$parameters$coverage, 10),
      efficacy = round(simulation_file$parameters$efficacy, 10),
      active_infected = E_count + I_count,
      prevalence = (active_infected / pop_size) * 100
    ) |>
    group_by(year, filename, archetype, coverage, efficacy) |>
    summarise(
      total_infections = sum(E_new, na.rm = TRUE),
      annualized_incidence_rate = total_infections / pop_size,
      mean_active_infected = mean(active_infected, na.rm = TRUE),
      mean_prevalence = mean(prevalence, na.rm = TRUE),
      .groups = "drop"
    )
}

all_sims <- purrr::map_dfr(files, read_simulation)

metrics <- all_sims |>
  mutate(
    window = case_when(
      year %in% 11:20 ~ "baseline", # Years 1-10 are burn-in
      year %in% 31:40 ~ "post" # Intervention starts in year 21; years 21-30 are the transition
    )
  ) |>
  filter(!is.na(window)) |>
  group_by(filename, archetype, coverage, efficacy, window) |>
  summarise(
    mean_incidence_rate = mean(annualized_incidence_rate, na.rm = TRUE),
    mean_active_infected = mean(mean_active_infected, na.rm = TRUE),
    mean_prevalence = mean(mean_prevalence, na.rm = TRUE),
    .groups = "drop"
  )

reductions <- metrics |>
  pivot_wider(
    names_from = window,
    values_from = c(mean_incidence_rate, mean_active_infected, mean_prevalence)
  ) |>
  mutate(
    incidence_reduction = 1 -
      mean_incidence_rate_post / mean_incidence_rate_baseline,
    active_infected_reduction = 1 -
      mean_active_infected_post / mean_active_infected_baseline,
    prevalence_reduction = 1 - mean_prevalence_post / mean_prevalence_baseline
  )

reductions_summary <- reductions |>
  group_by(archetype, coverage, efficacy) |>
  summarise(
    mean_incidence_reduction = mean(incidence_reduction, na.rm = TRUE),
    low_incidence = quantile(incidence_reduction, 0.05, na.rm = TRUE),
    hi_incidence = quantile(incidence_reduction, 0.95, na.rm = TRUE),
    mean_active_reduction = mean(active_infected_reduction, na.rm = TRUE),
    low_active = quantile(active_infected_reduction, 0.05, na.rm = TRUE),
    hi_active = quantile(active_infected_reduction, 0.95, na.rm = TRUE),
    mean_prevalence_reduction = mean(prevalence_reduction, na.rm = TRUE),
    low_prev = quantile(prevalence_reduction, 0.05, na.rm = TRUE),
    hi_prev = quantile(prevalence_reduction, 0.95, na.rm = TRUE),
    .groups = "drop"
  )

results_summary <- reductions_summary |>
  left_join(
    metrics |>
      group_by(archetype, coverage, efficacy, window) |>
      summarise(
        mean_prevalence = mean(mean_prevalence, na.rm = TRUE),
        n = n(),
        .groups = "drop"
      ) |>
      pivot_wider(names_from = window, values_from = c(mean_prevalence, n)),
    by = c("archetype", "coverage", "efficacy")
  )

readr::write_csv(
  results_summary,
  here::here("figures", "endemic_scenario", "results_summary.csv")
)

x_percent_scale <- scale_x_continuous(
  labels = scales::label_number(scale = 100, accuracy = 1),
  limits = c(0.2, 1.0),
  breaks = c(0.2, 0.4, 0.6, 0.8, 1.0)
)
target_coverage_intervals <- c(0.2, 0.4, 0.6, 0.8, 1.0)
target_efficacies <- c(0.4, 0.6, 0.8)
target_vals <- c(0.2, 0.4, 0.6, 0.8, 1.0)

# Panel A & B (SC2 lines)
cols_a <- c("#5083DB", "#395D9C", "#253B65")
plot_data_a <- reductions_summary |>
  filter(
    efficacy %in% target_efficacies,
    archetype == "sars_cov_2",
    coverage %in% target_coverage_intervals
  )

panelA <- ggplot(
  plot_data_a,
  aes(
    x = coverage,
    y = mean_incidence_reduction,
    color = factor(
      efficacy,
      levels = target_efficacies,
      labels = scales::percent(target_efficacies, accuracy = 1)
    ),
    group = efficacy
  )
) +
  geom_line() +
  geom_pointrange(
    aes(ymin = low_incidence, ymax = hi_incidence),
    size = 0.4,
    linewidth = 0.3
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  x_percent_scale +
  scale_color_manual(values = cols_a) +
  theme_results() +
  labs(
    x = "Coverage (%)",
    y = "Annual incidence\nreduction (%)",
    colour = "Efficacy"
  )

cols_b <- cols_a
post_active_sc2 <- metrics |>
  filter(
    window == "post",
    archetype == "sars_cov_2",
    efficacy %in% target_efficacies,
    coverage %in% target_coverage_intervals
  ) |>
  group_by(archetype, coverage, efficacy) |>
  summarise(
    mean_active_infected = mean(mean_prevalence, na.rm = TRUE),
    low = quantile(mean_prevalence, 0.05, na.rm = TRUE),
    hi = quantile(mean_prevalence, 0.95, na.rm = TRUE),
    .groups = "drop"
  )

panelB <- ggplot(
  post_active_sc2,
  aes(
    x = coverage,
    y = mean_active_infected,
    color = factor(
      efficacy,
      levels = target_efficacies,
      labels = scales::percent(target_efficacies, accuracy = 1)
    ),
    group = efficacy
  )
) +
  geom_line() +
  scale_y_continuous(
    labels = scales::percent_format(scale = 1),
    limits = c(0, NA)
  ) +
  geom_pointrange(
    aes(ymin = low, ymax = hi),
    size = 0.4,
    linewidth = 0.3
  ) +
  x_percent_scale +
  scale_color_manual(values = cols_b) +
  theme_results() +
  labs(
    x = "Coverage (%)",
    y = "Active infection\nprevalence (%)",
    colour = "Efficacy"
  )

# Panel C (SC2 heatmap)
heat_data_c <- reductions_summary |>
  filter(
    coverage %in% target_vals,
    efficacy %in% target_vals,
    archetype == "sars_cov_2"
  )

panelC <- ggplot(
  heat_data_c,
  aes(
    x = factor(
      coverage,
      levels = target_vals,
      labels = scales::percent(target_vals)
    ),
    y = factor(
      efficacy,
      levels = target_vals,
      labels = scales::percent(target_vals)
    ),
    fill = mean_incidence_reduction
  )
) +
  geom_tile() +
  coord_fixed(ratio = 1) +
  scale_x_discrete(labels = \(x) sub("%", "", x)) +
  ggplot2::scale_fill_viridis_c(
    option = "mako",
    direction = -1,
    limits = c(0, 1),
    breaks = c(0, 0.5, 1),
    labels = scales::percent_format(accuracy = 1)
  ) +
  theme_results() +
  theme(panel.grid = element_blank(), legend.key.width = unit(16, "pt")) +
  labs(
    x = "Coverage (%)",
    y = "Efficacy",
    fill = "Annual incidence\nreduction (%)"
  )

# Panel D & E (flu lines)
cols_d <- c("#E68996", "#D93052", "#9D374C")
plot_data_d <- reductions_summary |>
  filter(
    efficacy %in% target_efficacies,
    archetype == "flu",
    coverage %in% target_coverage_intervals
  )

panelD <- ggplot(
  plot_data_d,
  aes(
    x = coverage,
    y = mean_incidence_reduction,
    color = factor(
      efficacy,
      levels = target_efficacies,
      labels = scales::percent(target_efficacies, accuracy = 1)
    ),
    group = efficacy
  )
) +
  geom_line() +
  geom_pointrange(
    aes(ymin = low_incidence, ymax = hi_incidence),
    size = 0.4,
    linewidth = 0.3
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  x_percent_scale +
  scale_color_manual(values = cols_d) +
  theme_results() +
  labs(
    x = "Coverage (%)",
    y = "Annual incidence\nreduction (%)",
    colour = "Efficacy"
  )

cols_e <- cols_d
post_active_flu <- metrics |>
  filter(
    window == "post",
    archetype == "flu",
    efficacy %in% target_efficacies,
    coverage %in% target_coverage_intervals
  ) |>
  group_by(archetype, coverage, efficacy) |>
  summarise(
    mean_active_infected = mean(mean_prevalence, na.rm = TRUE),
    low = quantile(mean_prevalence, 0.05, na.rm = TRUE),
    hi = quantile(mean_prevalence, 0.95, na.rm = TRUE),
    .groups = "drop"
  )

panelE <- ggplot(
  post_active_flu,
  aes(
    x = coverage,
    y = mean_active_infected,
    color = factor(
      efficacy,
      levels = target_efficacies,
      labels = scales::percent(target_efficacies, accuracy = 1)
    ),
    group = efficacy
  )
) +
  geom_line() +
  scale_y_continuous(
    labels = scales::percent_format(scale = 1),
    limits = c(0, 1.5)
  ) +
  geom_pointrange(
    aes(ymin = low, ymax = hi),
    size = 0.4,
    linewidth = 0.3
  ) +
  x_percent_scale +
  scale_color_manual(values = cols_e) +
  theme_results() +
  labs(
    x = "Coverage (%)",
    y = "Active infection\nprevalence (%)",
    colour = "Efficacy"
  )

# Panel F (flu heatmap)
heat_data_f <- reductions_summary |>
  filter(
    coverage %in% target_vals,
    efficacy %in% target_vals,
    archetype == "flu"
  )
panelF <- ggplot(
  heat_data_f,
  aes(
    x = factor(
      coverage,
      levels = target_vals,
      labels = scales::percent(target_vals)
    ),
    y = factor(
      efficacy,
      levels = target_vals,
      labels = scales::percent(target_vals)
    ),
    fill = mean_incidence_reduction
  )
) +
  geom_tile() +
  coord_fixed(ratio = 1) +
  scale_x_discrete(labels = \(x) sub("%", "", x)) +
  ggplot2::scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    limits = c(0, 1),
    breaks = c(0, 0.5, 1),
    labels = scales::percent_format(accuracy = 1)
  ) +
  theme_results() +
  theme(panel.grid = element_blank(), legend.key.width = unit(16, "pt")) +
  labs(
    x = "Coverage (%)",
    y = "Efficacy",
    fill = "Annual incidence\nreduction (%)"
  )

# Grid assembly
pathogen_row <- function(incidence, prevalence, heatmap) {
  wrap_plots(
    incidence, prevalence + guides(colour = "none"), heatmap,
    nrow = 1, guides = "collect"
  ) &
    theme(legend.position = "bottom", legend.box = "horizontal")
}

complete_combined_plot <- pathogen_row(panelA, panelB, panelC) /
  pathogen_row(panelD, panelE, panelF) +
  plot_annotation(tag_levels = "A")

ggsave(
  filename = here::here("figures", "endemic_scenario", "plot.png"),
  plot = complete_combined_plot,
  width = 6.5,
  height = 5.4,
  units = "in",
  dpi = 600
)
