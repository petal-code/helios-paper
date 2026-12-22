source(here::here("packages.R"))

# Shared presentation settings
figure_theme <- theme_minimal() +
  theme(
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 8),
    legend.position = "bottom",
    legend.key.size = unit(10, "pt"),
    legend.box.spacing = unit(3, "pt"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.margin = margin(2, 2, 2, 2, unit = "pt")
  )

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
  extract_df(p_rand, variables, "Random allocation"),
  extract_df(p_targ, variables, "Risk-based allocation")
) |>
  arrange(desc(riskiness)) |>
  mutate(rank = row_number(), installed = ifelse(uvc == 1, "Yes", "No"))

panel_a <- ggplot(
  df,
  aes(x = rank, y = riskiness, fill = installed, colour = installed)
) +
  geom_bar(stat = "identity") +
  facet_wrap(~type) +
  scale_y_continuous(breaks = 0:2) +
  scale_colour_manual(values = c("No" = "grey50", "Yes" = "#03113E")) +
  scale_fill_manual(values = c("No" = "grey50", "Yes" = "#03113E")) +
  guides(
    colour = "none",
    fill = guide_legend(override.aes = list(colour = NA))
  ) +
  labs(
    x = "Location rank by riskiness",
    y = "Relative riskiness",
    fill = "AQI installed",
    colour = "AQI installed"
  ) +
  figure_theme +
  theme(
    legend.position = "top",
    legend.margin = margin(0, 0, 0, 0),
    panel.grid = element_blank(),
    axis.line = element_line(colour = "black", linewidth = 0.3)
  )
panel_a

# Targeting results
# Random runs are identical to the matching Figure 2 runs, so they are read from the Figure 2 outputs
dir_sim <- here::here("figures", "endemic_targeting", "outputs")
dir_sim_random <- here::here("figures", "endemic_scenario", "outputs")
files <- c(
  list.files(path = dir_sim, pattern = "\\.rds$", full.names = TRUE),
  list.files(path = dir_sim_random, pattern = "\\.rds$", full.names = TRUE)
)

if (length(files) == 0L) {
  stop(
    "No archived simulation outputs found in ",
    dir_sim,
    " or ",
    dir_sim_random
  )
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
    group_by(
      year,
      filename,
      archetype,
      coverage,
      efficacy,
      coverage_type,
      iteration
    ) |>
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
  group_by(
    filename,
    archetype,
    coverage,
    efficacy,
    coverage_type,
    iteration,
    window
  ) |>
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

# Pairing targeted and random runs from the same iteration (which share a seed)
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
    low = quantile(pct_reduction_incidence, 0.05, na.rm = TRUE),
    hi = quantile(pct_reduction_incidence, 0.95, na.rm = TRUE),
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
    linewidth = 0.5
  ) +
  facet_wrap(~efficacy_label, ncol = 1) +
  scale_fill_manual(
    values = c(
      "random" = "grey70",
      "targeted_0.4" = "#839bd8", # Light blue
      "targeted_0.6" = "#3b5fba", # Medium blue
      "targeted_0.8" = "#1d2f5d" # Dark blue
    ),
    breaks = "random",
    labels = "Random allocation"
  ) +
  scale_y_continuous(
    breaks = seq(0, 1, 0.2),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "Coverage",
    y = "Annual incidence reduction (%)",
    fill = NULL
  ) +
  guides(fill = guide_legend(order = 1)) +
  figure_theme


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
    low = quantile(rel_extra_impact, 0.05, na.rm = TRUE),
    high = quantile(rel_extra_impact, 0.95, na.rm = TRUE),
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
    linewidth = 0.5
  ) +
  scale_fill_manual(
    values = c("0.4" = "#839bd8", "0.6" = "#3b5fba", "0.8" = "#1d2f5d"),
    labels = c("40%", "60%", "80%"),
    name = "Targeted allocation by efficacy"
  ) +
  scale_y_continuous(
    breaks = seq(0, 0.8, 0.2),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "Coverage",
    y = "Relative increase\nin impact (%)",
  ) +
  figure_theme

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
    low = quantile(diff_inc, 0.05, na.rm = TRUE),
    high = quantile(diff_inc, 0.95, na.rm = TRUE),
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
    linewidth = 0.5
  ) +
  scale_fill_manual(
    values = c("0.4" = "#839bd8", "0.6" = "#3b5fba", "0.8" = "#1d2f5d"),
    labels = c("40%", "60%", "80%"),
    name = "Targeted allocation by efficacy"
  ) +
  scale_y_continuous(labels = scales::label_number(scale = 100, accuracy = 1)) +
  labs(
    x = "Coverage",
    y = "Absolute difference\n(percentage points)",
  ) +
  figure_theme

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
    low = quantile(pct_reduction_incidence, 0.05, na.rm = TRUE),
    hi = quantile(pct_reduction_incidence, 0.95, na.rm = TRUE),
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
    linewidth = 0.5
  ) +
  facet_wrap(~efficacy_label, ncol = 1) +
  scale_fill_manual(
    values = c(
      "random" = "grey70",
      "targeted_0.4" = "#dc6a8b", # Light pink
      "targeted_0.6" = "#c62f5a", # Medium pink
      "targeted_0.8" = "#63172d" # Dark pink
    ),
    breaks = "random",
    labels = "Random allocation"
  ) +
  scale_y_continuous(
    breaks = seq(0, 1, 0.25),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "Coverage",
    y = "Annual incidence reduction (%)",
    fill = NULL
  ) +
  guides(fill = guide_legend(order = 1)) +
  figure_theme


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
    low = quantile(rel_extra_impact, 0.05, na.rm = TRUE),
    high = quantile(rel_extra_impact, 0.95, na.rm = TRUE),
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
    linewidth = 0.5
  ) +
  scale_fill_manual(
    values = c("0.4" = "#dc6a8b", "0.6" = "#C62f5a", "0.8" = "#63172d"),
    labels = c("40%", "60%", "80%"),
    name = "Targeted allocation by efficacy"
  ) +
  scale_y_continuous(
    breaks = seq(0, 0.8, 0.2),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    x = "Coverage",
    y = "Relative increase\nin impact (%)",
  ) +
  figure_theme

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
    low = quantile(diff_inc, 0.05, na.rm = TRUE),
    high = quantile(diff_inc, 0.95, na.rm = TRUE),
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
    linewidth = 0.5
  ) +
  scale_fill_manual(
    values = c("0.4" = "#dc6a8b", "0.6" = "#C62f5a", "0.8" = "#63172d"),
    labels = c("40%", "60%", "80%"),
    name = "Targeted allocation by efficacy"
  ) +
  scale_y_continuous(labels = scales::label_number(scale = 100, accuracy = 1)) +
  labs(
    x = "Coverage",
    y = "Absolute difference\n(percentage points)",
  ) +
  figure_theme

panel_g

# Share the allocation and efficacy key across each pathogen's three panels.
pathogen_row <- function(reduction, relative, absolute) {
  wrap_plots(
    reduction,
    relative + guides(fill = "none"),
    absolute,
    design = "
      AB
      AC
    ",
    guides = "collect"
  ) &
    theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.title = element_text(size = 8.8)
    )
}

final_figure <- wrap_plots(
  panel_a,
  pathogen_row(panel_b, panel_c, panel_d),
  pathogen_row(panel_e, panel_f, panel_g),
  ncol = 1,
  heights = c(0.7, 2, 2)
) +
  plot_annotation(tag_levels = "A")

ggsave(
  filename = here::here("figures", "endemic_targeting", "plot.png"),
  plot = final_figure,
  width = 10,
  height = 10,
  units = "in",
  dpi = 600
)
