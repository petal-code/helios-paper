# Results of the main analysis, expressed in terms of the proportion of
# transmission that is long-range

# If AQIs only affect long-range airborne transmission, overall efficacy is f * e,
# where f is the proportion of transmission that is long-range and e is the
# proportion of long-range transmission prevented. Each simulated efficacy is
# therefore also the result for f = efficacy / e. No new simulations are needed.
long_range_results <- function(e = c(0.4, 0.6, 0.8, 1), coverage = 0.4) {
  endemic <- readr::read_csv(
    here::here("figures", "endemic_scenario", "results_summary.csv"),
    show_col_types = FALSE
  ) |>
    dplyr::transmute(
      archetype,
      metric = "annual_incidence",
      coverage,
      efficacy,
      mean = mean_incidence_reduction,
      q05 = low_incidence,
      q95 = hi_incidence
    )

  epidemic <- readr::read_csv(
    here::here("figures", "epidemic_scenario", "results_summary.csv"),
    show_col_types = FALSE
  ) |>
    dplyr::filter(coverage_type == "Random") |>
    dplyr::transmute(
      archetype,
      metric,
      coverage,
      efficacy,
      mean = mean_pct_reduction,
      q05 = q05_pct_reduction,
      q95 = q95_pct_reduction
    )

  # The efficacies shown in the main text figures
  simulated <- dplyr::bind_rows(endemic, epidemic) |>
    dplyr::filter(
      dplyr::near(coverage, .env$coverage),
      round(efficacy, 2) %in% c(0.2, 0.4, 0.6, 0.8, 1)
    )

  tidyr::crossing(simulated, e = e) |>
    dplyr::mutate(f = efficacy / e) |>
    dplyr::filter(f < 1 | dplyr::near(f, 1))
}

# Mean percentage reduction relative to no AQIs, to 1 d.p.
long_range_value <- function(
  archetype,
  f,
  e = 0.8,
  metric = "annual_incidence"
) {
  rows <- long_range_results(e = e) |>
    dplyr::filter(
      archetype == .env$archetype,
      metric == .env$metric,
      dplyr::near(f, .env$f)
    )
  if (nrow(rows) != 1L) {
    stop("Expected one long-range transmission result")
  }
  sprintf("%.1f", 100 * rows$mean)
}
