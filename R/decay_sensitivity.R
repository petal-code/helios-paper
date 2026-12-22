# Results of the decay rate sensitivity analysis, produced by
# figures/decay_sensitivity/analyse_results.R

decay_sensitivity_summary <- function() {
  readr::read_csv(
    here::here("figures", "decay_sensitivity", "results_summary.csv"),
    show_col_types = FALSE
  )
}

# Mean percentage reduction relative to no AQIs (or, for coverage_type
# "difference", the additional percentage points gained by targeting), to 1 d.p.
decay_sensitivity_value <- function(
  archetype,
  decay_rate,
  coverage_type,
  metric = "epidemic_final_size",
  statistic = "mean_pct_reduction"
) {
  rows <- decay_sensitivity_summary() |>
    dplyr::filter(
      archetype == .env$archetype,
      decay_rate == .env$decay_rate,
      coverage_type == .env$coverage_type,
      metric == .env$metric
    )
  if (nrow(rows) != 1L) {
    stop("Expected one decay rate sensitivity summary row")
  }
  sprintf("%.1f", 100 * rows[[statistic]])
}
