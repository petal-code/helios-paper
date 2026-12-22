source(here::here("packages.R"))

data_dir <- here::here("figures", "sample_size")
outputs <- file.path(data_dir, "outputs")
latest <- file.path(outputs, "latest.txt")
if (!file.exists(latest)) {
  stop("Run figures/sample_size/generate_data.R first.")
}
run_dir <- file.path(outputs, readLines(latest, n = 1))
settings <- readRDS(file.path(run_dir, "simulation_settings.rds"))

read_metrics <- function(file) {
  run <- readRDS(file)
  p <- run$parameters
  df <- pivot_to_long(run$simulation$result)
  tibble(
    id = p$id,
    iteration = p$iteration,
    seed = p$seed,
    coverage = if (isTRUE(p$far_uvc_joint)) p$far_uvc_joint_coverage else 0,
    `Final size` = epidemic_final_size(df),
    `Peak daily incidence` = peak_daily_incidence(df, p$dt, per = 1000)
  )
}

files <- list.files(run_dir, pattern = "_output\\.rds$", full.names = TRUE)
if (!length(files)) {
  stop("No run outputs found in ", run_dir)
}

# Pair intervention and control by archetype and iteration as in Figure 4.
effects <- map_dfr(files, read_metrics) |>
  inner_join(
    select(settings, id, iteration, seed, coverage, archetype),
    by = join_by(id, iteration, seed, coverage),
    relationship = "one-to-one",
    unmatched = "error"
  ) |>
  pivot_longer(
    c(`Final size`, `Peak daily incidence`),
    names_to = "metric"
  ) |>
  select(archetype, iteration, metric, coverage, value) |>
  pivot_wider(names_from = coverage, values_from = value) |>
  transmute(archetype, iteration, metric, reduction = 1 - `0.4` / `0`)

# Approximate repeated batches of n replicate effects using the full empirical distribution
replicate_counts <- c(10, 25, 50, 100)

effect_stats <- function(x) {
  setNames(
    c(mean(x), quantile(x, c(0.05, 0.95))),
    c("Mean", "5th percentile", "95th percentile")
  )
}

sampling_intervals <- function(x) {
  full <- effect_stats(x)
  map_dfr(replicate_counts, function(n) {
    draws <- replicate(1000, effect_stats(sample(x, n, replace = TRUE)))
    bounds <- apply(draws, 1, quantile, c(0.05, 0.5, 0.95))
    tibble(
      n = n,
      statistic = names(full),
      full = unname(full),
      mcse_percentage_points = 100 * apply(draws, 1, sd),
      lower = bounds[1, ],
      median = bounds[2, ],
      upper = bounds[3, ]
    )
  })
}

set.seed(1)

sampling <- effects |>
  arrange(iteration) |>
  group_by(archetype, metric) |>
  reframe(sampling_intervals(reduction)) |>
  mutate(
    archetype = recode(
      archetype,
      flu = "Influenza-like",
      sars_cov_2 = "SARS-CoV-2-like"
    ),
    statistic = factor(
      statistic,
      c("5th percentile", "Mean", "95th percentile")
    )
  )

# Precision of the estimated means
sampling |>
  filter(statistic == "Mean") |>
  select(archetype, metric, n, mcse_percentage_points) |>
  write_csv(file.path(data_dir, "sample-size-epidemic.csv"))

references <- distinct(sampling, archetype, metric, statistic, full)

sampling_plot <- ggplot(
  sampling,
  aes(factor(n, levels = replicate_counts), median)
) +
  ggh4x::facet_nested(
    rows = vars(metric, archetype),
    cols = vars(statistic),
    scales = "free_y",
    independent = "y"
  ) +
  geom_hline(
    data = references,
    aes(yintercept = full),
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_pointrange(aes(ymin = lower, ymax = upper), colour = "#203E64") +
  scale_y_continuous(labels = scales::label_percent(), n.breaks = 5) +
  labs(
    x = "Number of replicates per batch",
    y = "Reduction relative to baseline"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text.y.right = element_text(angle = -90, margin = margin(1, 2, 1, 2))
  )

ggsave(
  file.path(data_dir, "sample-size-epidemic.png"),
  sampling_plot,
  width = 6.5,
  height = 5.5,
  dpi = 300,
  bg = "white"
)
