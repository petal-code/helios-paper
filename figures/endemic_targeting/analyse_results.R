source(here::here("packages.R"))

# Panel A: random vs targeting

# Parameters to generate location riskiness across setting types
parameter_list <- get_parameters(
  archetype = "flu",
  overrides = list(
    seed = 42,
    human_population = 100000,
    number_initial_S = 67000,
    number_initial_E = 6000,
    number_initial_I = 1200,
    number_initial_R = 25800,
    simulation_time = 150
  )
) |>
  set_setting_specific_riskiness(
    setting = "school",
    mean = 0,
    sd = 0.3544,
    min = 1 / sqrt(4.75),
    max = sqrt(4.75)
  ) |>
  set_setting_specific_riskiness(
    setting = "workplace",
    mean = 0,
    sd = 0.5072,
    min = 1 / sqrt(6.35),
    max = sqrt(6.35)
  ) |>
  set_setting_specific_riskiness(
    setting = "household",
    mean = 0,
    sd = 0.0871,
    min = 1 / sqrt(2.5),
    max = sqrt(2.5)
  ) |>
  set_setting_specific_riskiness(
    setting = "leisure",
    mean = 0,
    sd = 0.4278,
    min = 1 / sqrt(5.5),
    max = sqrt(5.5)
  )

vars <- create_variables(parameter_list)
parameters <- vars$parameters_list
variables <- vars$variables_list

# Helper to extract vectors for plotting from a parameters list
extract_df <- function(p_list, v_list, label) {
  sw <- generate_far_uvc_switches(
    parameters_list = p_list,
    variables_list = v_list
  )
  data.frame(
    setting_type = c(
      rep("school", length(sw$school_specific_riskiness)),
      rep("leisure", length(sw$leisure_specific_riskiness)),
      rep("workplace", length(sw$workplace_specific_riskiness))
    ),
    riskiness = c(
      sw$school_specific_riskiness,
      sw$leisure_specific_riskiness,
      sw$workplace_specific_riskiness
    ),
    uvc = c(sw$uvc_school, sw$uvc_leisure, sw$uvc_workplace),
    type = label
  )
}

# Random targeting at 50% square footage
p_rand <- set_uvc(
  parameters_list = parameters,
  setting = "joint",
  coverage = 0.5,
  coverage_target = "square_footage",
  coverage_type = "random",
  efficacy = 0.8,
  timestep = 1
)

# Riskiness-targeted at 50% square footage
p_targ <- set_uvc(
  parameters_list = parameters,
  setting = "joint",
  coverage = 0.5,
  coverage_target = "square_footage",
  coverage_type = "targeted_riskiness",
  efficacy = 0.8,
  timestep = 1
)

df <- bind_rows(
  extract_df(p_rand, variables, "Random Targeting of AQI"),
  extract_df(p_targ, variables, "Targeting AQI Based on Riskiness")
) |>
  arrange(desc(riskiness)) |>
  mutate(rank = row_number(), installed = ifelse(uvc == 1, "Yes", "No"))

panel_a <- ggplot(
  df,
  aes(x = rank, y = riskiness, fill = installed, colour = installed)
) +
  geom_bar(stat = "identity") +
  facet_wrap(~type) +
  scale_colour_manual(values = c("No" = "grey50", "Yes" = "#03113E")) +
  scale_fill_manual(values = c("No" = "grey80", "Yes" = "#03113E")) +
  labs(
    x = "Rank Order of Riskiness of Locations",
    y = "Relative riskiness",
    fill = "AQI Installed?",
    colour = "AQI Installed?"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(colour = "black", linewidth = 0.3),
    axis.text = element_text(size = 11.5),
    strip.text = element_text(size = 13, face = "bold"),
    legend.position = "bottom"
  )
panel_a

# Targeting results
# Targeted runs are saved in this figure's outputs folder. The random runs are identical to the
# Figure 2 runs with the same settings and seed, so they are run once and read from the Figure 2
# outputs folder (see figures/endemic_simulations_workstation.R).
dir_sim <- here::here("figures", "endemic_targeting", "outputs")
dir_sim_random <- here::here("figures", "endemic_scenario", "outputs")
files <- c(
  list.files(path = dir_sim, pattern = "\\.rds$", full.names = TRUE),
  list.files(path = dir_sim_random, pattern = "\\.rds$", full.names = TRUE)
)

if (length(files) == 0L) {
  stop("No archived simulation outputs found in ", dir_sim, " or ", dir_sim_random)
}

read_simulation <- function(filepath) {
  sim <- readRDS(filepath)
  dt <- sim$parameters$dt
  N <- sim$parameters$human_population

  sim$simulation$result |>
    mutate(
      days = timestep * dt,
      year = floor(days / 365) + 1,
      filename = basename(filepath),
      archetype = sim$parameters$archetype_label,
      coverage = round(sim$parameters$coverage, 10),
      efficacy = round(sim$parameters$efficacy, 10),
      coverage_type = sim$parameters$far_uvc_joint_coverage_type,
      iteration = sim$parameters$iteration
    ) |>
    group_by(year, filename, archetype, coverage, efficacy, coverage_type, iteration) |>
    summarise(
      annualized_incidence = sum(E_new, na.rm = TRUE) / N,
      .groups = "drop"
    )
}

all_sims <- map_dfr(files, read_simulation)

metrics <- all_sims |>
  mutate(
    window = case_when(
      year %in% 11:20 ~ "baseline", # Years 1-10 are burn-in
      year %in% 31:40 ~ "post", # Intervention starts in year 21; years 21-30 are the transition
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(window)) |>
  group_by(filename, archetype, coverage, efficacy, coverage_type, iteration, window) |>
  summarise(
    mean_annualized_incidence = mean(annualized_incidence, na.rm = TRUE),
    .groups = "drop"
  )

metrics <- metrics |>
  mutate(
    efficacy = round(efficacy, 1),
    coverage = round(coverage, 1)
  ) |>
  # Keep only the Figure 3 settings (the Figure 2 folder also contains 100% coverage and efficacy)
  filter(coverage <= 0.8, efficacy <= 0.8)

# % reduction per run
reductions <- metrics |>
  pivot_wider(
    names_from = window,
    values_from = mean_annualized_incidence,
    names_glue = "mean_annualized_incidence_{window}"
  ) |>
  mutate(
    pct_reduction_incidence = (mean_annualized_incidence_baseline -
      mean_annualized_incidence_post) /
      mean_annualized_incidence_baseline
  )

# Pairing targeted and random runs: runs in the same archetype and iteration
# share a seed, so each random run is paired with the targeted run from the
# same iteration
reductions_paired <- reductions |>
  pivot_wider(
    id_cols = c(archetype, coverage, efficacy, iteration),
    names_from = coverage_type,
    values_from = pct_reduction_incidence
  ) |>
  filter(!is.na(random), !is.na(targeted_riskiness)) |>
  mutate(
    diff_inc = targeted_riskiness - random,
    ratio_inc = targeted_riskiness / pmax(random, 1e-9),
    rel_extra_impact = (targeted_riskiness - random) / pmax(random, 1e-9)
  )


# Save both marginal reductions and the paired comparisons used in the figure.
summarise_manuscript <- function(data) {
  data |>
    group_by(archetype, coverage, efficacy, coverage_type, metric) |>
    summarise(
      n = sum(!is.na(value)),
      mean_value = mean(value, na.rm = TRUE),
      median_value = median(value, na.rm = TRUE),
      min_value = min(value, na.rm = TRUE),
      max_value = max(value, na.rm = TRUE),
      q05 = quantile(value, 0.05, na.rm = TRUE),
      q25 = quantile(value, 0.25, na.rm = TRUE),
      q75 = quantile(value, 0.75, na.rm = TRUE),
      q95 = quantile(value, 0.95, na.rm = TRUE),
      .groups = "drop"
    )
}

results_summary <- bind_rows(
  reductions |>
    transmute(
      archetype,
      coverage,
      efficacy,
      coverage_type,
      metric = "incidence_reduction",
      value = pct_reduction_incidence
    ) |>
    summarise_manuscript(),
  reductions_paired |>
    mutate(coverage_type = "targeted_vs_random") |>
    pivot_longer(
      c(diff_inc, rel_extra_impact),
      names_to = "metric",
      values_to = "value"
    ) |>
    summarise_manuscript()
)

readr::write_csv(
  results_summary,
  here::here("figures", "endemic_targeting", "results_summary.csv")
)

# Panel B: % reduction in annualized incidence - SC2

panel_b_summary <- reductions |>
  filter(
    archetype == "sars_cov_2",
    efficacy %in% c(0.4, 0.6, 0.8),
    coverage %in% c(0.2, 0.4, 0.6, 0.8)
  ) |>
  group_by(efficacy, coverage, coverage_type) |>
  summarise(
    mean_reduction = mean(pct_reduction_incidence, na.rm = TRUE),
    low = min(pct_reduction_incidence, na.rm = TRUE),
    hi = max(pct_reduction_incidence, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    efficacy_label = paste0(
      "Efficacy = ",
      scales::percent(efficacy, accuracy = 1)
    ),
    coverage_label = scales::percent(coverage, accuracy = 1),
    fill_key = ifelse(
      coverage_type == "random",
      "random",
      paste0("targeted_", efficacy)
    )
  )


dodge <- position_dodge(width = 0.8)

panel_b <- ggplot(
  panel_b_summary,
  aes(
    x = factor(coverage_label),
    y = mean_reduction,
    fill = fill_key,
    group = coverage_type
  )
) +
  geom_col(position = dodge, width = 0.9) +
  geom_errorbar(
    aes(ymin = low, ymax = hi),
    position = dodge,
    width = 0.15,
    color = "black",
    linewidth = 0.6
  ) +
  facet_wrap(~efficacy_label, ncol = 1) +
  scale_fill_manual(
    values = c(
      "random" = "grey70",
      "targeted_0.4" = "#839bd8", # Light blue
      "targeted_0.6" = "#3b5fba", # Medium blue
      "targeted_0.8" = "#1d2f5d" # Dark blue
    ),
    breaks = c("random", "targeted_0.4", "targeted_0.6", "targeted_0.8"),
    labels = c(
      "Random",
      "Targeted (40%)",
      "Targeted (60%)",
      "Targeted (80%)"
    )
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    x = "AQI Coverage",
    y = "% Reduction (vs baseline)",
    fill = "Deployment Type"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 11.5),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold", size = 13)
  )


panel_b


# Panel C:  relative extra impact of targeted vs random - SC2

panel_c_summary <- reductions_paired |>
  filter(
    archetype == "sars_cov_2",
    efficacy %in% c(0.4, 0.6, 0.8),
    coverage %in% c(0.2, 0.4, 0.6, 0.8)
  ) |>
  group_by(coverage, efficacy) |>
  summarise(
    mean_rel_impact = mean(rel_extra_impact, na.rm = TRUE),
    low = min(rel_extra_impact, na.rm = TRUE),
    high = max(rel_extra_impact, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    coverage_label = scales::percent(coverage, accuracy = 1),
    efficacy_label = paste0(
      scales::percent(efficacy, accuracy = 1),
      " Efficacy"
    )
  )

dodge <- position_dodge(width = 0.8)

panel_c <- ggplot(
  panel_c_summary,
  aes(x = factor(coverage_label), y = mean_rel_impact, fill = factor(efficacy))
) +
  geom_col(position = dodge, width = 0.8) +
  geom_errorbar(
    aes(ymin = low, ymax = high),
    position = dodge,
    width = 0.25,
    color = "black",
    linewidth = 0.8
  ) +
  scale_fill_manual(
    values = c("0.4" = "#839bd8", "0.6" = "#3b5fba", "0.8" = "#1d2f5d"),
    labels = c("40%", "60%", "80%"),
    name = "Efficacy"
  ) +
  scale_y_continuous(
    breaks = seq(0, 0.8, 0.2),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "AQI Coverage",
    y = "Relative Extra Impact",
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text = element_text(size = 11.5),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold")
  )

panel_c


# Panel D: absolute differences b/w random and targeted - SC2

panel_d_summary <- reductions_paired |>
  filter(
    archetype == "sars_cov_2",
    efficacy %in% c(0.4, 0.6, 0.8),
    coverage %in% c(0.2, 0.4, 0.6, 0.8)
  ) |>
  group_by(coverage, efficacy) |>
  summarise(
    mean_diff = mean(diff_inc, na.rm = TRUE),
    low = min(diff_inc, na.rm = TRUE),
    high = max(diff_inc, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    coverage_label = scales::percent(coverage, accuracy = 1),
    efficacy_label = paste0(
      scales::percent(efficacy, accuracy = 1),
      " Efficacy"
    )
  )

panel_d <- ggplot(
  panel_d_summary,
  aes(x = factor(coverage_label), y = mean_diff, fill = factor(efficacy))
) +
  geom_col(position = dodge, width = 0.8) +
  geom_errorbar(
    aes(ymin = low, ymax = high),
    position = dodge,
    width = 0.25,
    color = "black",
    linewidth = 0.8
  ) +
  scale_fill_manual(
    values = c("0.4" = "#839bd8", "0.6" = "#3b5fba", "0.8" = "#1d2f5d"),
    labels = c("40%", "60%", "80%"),
    name = "Efficacy"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    x = "AQI Coverage",
    y = "Absolute Difference \n in % Reduction",
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text = element_text(size = 11.5),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold")
  )

panel_d


# Panel E: % reduction in annualized incidence - flu
panel_e_summary <- reductions |>
  filter(
    archetype == "flu",
    efficacy %in% c(0.4, 0.6, 0.8),
    coverage %in% c(0.2, 0.4, 0.6, 0.8)
  ) |>
  group_by(efficacy, coverage, coverage_type) |>
  summarise(
    mean_reduction = mean(pct_reduction_incidence, na.rm = TRUE),
    low = min(pct_reduction_incidence, na.rm = TRUE),
    hi = max(pct_reduction_incidence, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    efficacy_label = paste0(
      "Efficacy = ",
      scales::percent(efficacy, accuracy = 1)
    ),
    coverage_label = scales::percent(coverage, accuracy = 1),
    fill_key = ifelse(
      coverage_type == "random",
      "random",
      paste0("targeted_", efficacy)
    )
  )


dodge <- position_dodge(width = 0.8)

panel_e <- ggplot(
  panel_e_summary,
  aes(
    x = factor(coverage_label),
    y = mean_reduction,
    fill = fill_key,
    group = coverage_type
  )
) +
  geom_col(position = dodge, width = 0.9) +
  geom_errorbar(
    aes(ymin = low, ymax = hi),
    position = dodge,
    width = 0.15,
    color = "black",
    linewidth = 0.6
  ) +
  facet_wrap(~efficacy_label, ncol = 1) +
  scale_fill_manual(
    values = c(
      "random" = "grey70",
      "targeted_0.4" = "#dc6a8b", # Light pink
      "targeted_0.6" = "#c62f5a", # Medium pink
      "targeted_0.8" = "#63172d" # Dark pink
    ),
    breaks = c("random", "targeted_0.4", "targeted_0.6", "targeted_0.8"),
    labels = c(
      "Random",
      "Targeted (40%)",
      "Targeted (60%)",
      "Targeted (80%)"
    )
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    x = "AQI Coverage",
    y = "% Reduction (vs baseline)",
    fill = "Deployment Type"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 11.5),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold", size = 13)
  )


panel_e

# Panel F: ratio of reduction - flu
panel_f_summary <- reductions_paired |>
  filter(
    archetype == "flu",
    efficacy %in% c(0.4, 0.6, 0.8),
    coverage %in% c(0.2, 0.4, 0.6, 0.8)
  ) |>
  group_by(coverage, efficacy) |>
  summarise(
    mean_rel_impact = mean(rel_extra_impact, na.rm = TRUE),
    low = min(rel_extra_impact, na.rm = TRUE),
    high = max(rel_extra_impact, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    coverage_label = scales::percent(coverage, accuracy = 1),
    efficacy_label = paste0(
      scales::percent(efficacy, accuracy = 1),
      " Efficacy"
    )
  )

dodge <- position_dodge(width = 0.8)

panel_f <- ggplot(
  panel_f_summary,
  aes(x = factor(coverage_label), y = mean_rel_impact, fill = factor(efficacy))
) +
  geom_col(position = dodge, width = 0.8) +
  geom_errorbar(
    aes(ymin = low, ymax = high),
    position = dodge,
    width = 0.25,
    color = "black",
    linewidth = 0.8
  ) +
  scale_fill_manual(
    values = c("0.4" = "#dc6a8b", "0.6" = "#C62f5a", "0.8" = "#63172d"),
    labels = c("40%", "60%", "80%"),
    name = "Efficacy"
  ) +
  scale_y_continuous(
    breaks = seq(0, 0.8, 0.2),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "AQI Coverage",
    y = "Relative Extra Impact",
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 11.5),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold")
  )

panel_f

# Panel G: absolute difference - flu
panel_g_summary <- reductions_paired |>
  filter(
    archetype == "flu",
    efficacy %in% c(0.4, 0.6, 0.8),
    coverage %in% c(0.2, 0.4, 0.6, 0.8)
  ) |>
  group_by(coverage, efficacy) |>
  summarise(
    mean_diff = mean(diff_inc, na.rm = TRUE),
    low = min(diff_inc, na.rm = TRUE),
    high = max(diff_inc, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    coverage_label = scales::percent(coverage, accuracy = 1),
    efficacy_label = paste0(
      scales::percent(efficacy, accuracy = 1),
      " Efficacy"
    )
  )

panel_g <- ggplot(
  panel_g_summary,
  aes(x = factor(coverage_label), y = mean_diff, fill = factor(efficacy))
) +
  geom_col(position = dodge, width = 0.8) +
  geom_errorbar(
    aes(ymin = low, ymax = high),
    position = dodge,
    width = 0.25,
    color = "black",
    linewidth = 0.8
  ) +
  scale_fill_manual(
    values = c("0.4" = "#dc6a8b", "0.6" = "#C62f5a", "0.8" = "#63172d"),
    labels = c("40%", "60%", "80%"),
    name = "Efficacy"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    x = "AQI Coverage",
    y = "Absolute Difference \n in % Reduction",
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "botom",
    axis.text = element_text(size = 11.5),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold")
  )

panel_g


# SC2 plot
right_col <- plot_grid(
  panel_c,
  panel_d,
  ncol = 1,
  labels = c("C", "D"),
  label_size = 14,
  align = "v",
  rel_heights = c(1, 1)
)

combined_sc2_plot <- plot_grid(
  panel_b,
  right_col,
  ncol = 2,
  labels = c("B", ""),
  label_size = 14,
  rel_widths = c(1, 1)
)

combined_sc2_plot

# Flu plot
right_col <- plot_grid(
  panel_f,
  panel_g,
  ncol = 1,
  labels = c("F", "G"),
  label_size = 14,
  align = "v",
  rel_heights = c(1, 1)
)

combined_flu_plot <- plot_grid(
  panel_e,
  right_col,
  ncol = 2,
  labels = c("E", ""),
  label_size = 14,
  rel_widths = c(1, 1)
)


combined_flu_plot

final_figure <- plot_grid(
  panel_a,
  combined_sc2_plot,
  combined_flu_plot,
  ncol = 1,
  nrow = 3,
  rel_heights = c(1, 2.5, 2.5),
  labels = c("A", "")
)

final_figure

ggsave(
  filename = here::here("figures", "endemic_targeting", "plot.png"),
  plot = final_figure,
  width = 12,
  height = 14,
  units = "in",
  dpi = 600
)


# Alternative summary of relative extra impact (panels C and F) for comparison
# Relative extra impact is calculated for each random/targeted pair. The figure above summarises it
# by the mean and range across pairs. Because the per-pair ratio divides by the random run's
# reduction, which is close to zero in some low coverage and efficacy runs, a few pairs can dominate
# the mean and range. This version summarises the same per-pair values by the median and
# interquartile range instead; all other panels are unchanged.
summarise_rel_impact_median <- function(data, pathogen) {
  data |>
    filter(
      archetype == pathogen,
      efficacy %in% c(0.4, 0.6, 0.8),
      coverage %in% c(0.2, 0.4, 0.6, 0.8)
    ) |>
    group_by(coverage, efficacy) |>
    summarise(
      median_rel_impact = median(rel_extra_impact, na.rm = TRUE),
      low = quantile(rel_extra_impact, 0.25, na.rm = TRUE),
      high = quantile(rel_extra_impact, 0.75, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(coverage_label = scales::percent(coverage, accuracy = 1))
}

panel_c_median <- (panel_c %+% summarise_rel_impact_median(reductions_paired, "sars_cov_2")) +
  aes(y = median_rel_impact) +
  labs(y = "Relative Extra Impact\n(median, IQR)")
panel_f_median <- (panel_f %+% summarise_rel_impact_median(reductions_paired, "flu")) +
  aes(y = median_rel_impact) +
  labs(y = "Relative Extra Impact\n(median, IQR)")

final_figure_median <- plot_grid(
  panel_a,
  plot_grid(
    panel_b,
    plot_grid(panel_c_median, panel_d, ncol = 1, labels = c("C", "D"), label_size = 14, align = "v"),
    ncol = 2,
    labels = c("B", ""),
    label_size = 14
  ),
  plot_grid(
    panel_e,
    plot_grid(panel_f_median, panel_g, ncol = 1, labels = c("F", "G"), label_size = 14, align = "v"),
    ncol = 2,
    labels = c("E", ""),
    label_size = 14
  ),
  ncol = 1,
  nrow = 3,
  rel_heights = c(1, 2.5, 2.5),
  labels = c("A", "")
)

final_figure_median

ggsave(
  filename = here::here("figures", "endemic_targeting", "plot_median_iqr.png"),
  plot = final_figure_median,
  width = 12,
  height = 14,
  units = "in",
  dpi = 600
)
