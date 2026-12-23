# Results of the decay rate sensitivity analysis, produced by
# figures/decay_sensitivity/analyse_results.R

decay_sensitivity_summary <- function() {
  readr::read_csv(
    here::here("figures", "decay_sensitivity", "results_summary.csv"),
    show_col_types = FALSE
  )
}

decay_sensitivity_row <- function(
  archetype,
  decay_rate,
  coverage_type,
  metric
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
  rows
}

# Number of simulations in which targeting did worse than random allocation
decay_sensitivity_targeted_worse <- function(
  archetype,
  decay_rate,
  metric = "epidemic_final_size"
) {
  decay_sensitivity_row(
    archetype,
    decay_rate,
    "difference",
    metric
  )$n_below_zero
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
  row <- decay_sensitivity_row(archetype, decay_rate, coverage_type, metric)
  sprintf("%.1f", 100 * row[[statistic]])
}

# The same results expressed as a sensitivity analysis on the ventilation range.
# Each decay rate gives the riskiness ratios that a narrower or wider ACH range
# would give at the manuscript decay rate (see equivalent_ach_max), so the two are
# the same simulations.
ventilation_scenarios <- tibble::tribble(
  ~archetype   , ~range     , ~decay_rate ,
  "sars_cov_2" , "Narrower" , 1.39        ,
  "sars_cov_2" , "Assumed"  , 0.64        ,
  "sars_cov_2" , "Wider"    , 0.24        ,
  "flu"        , "Narrower" , 2           ,
  "flu"        , "Assumed"  , 0.64        ,
  "flu"        , "Wider"    , 0.24
)

# Upper end of the ACH range with the riskiness ratio in brackets. The assumed
# range uses the published ratios, which are those in the main analysis.
format_ventilation <- function(setting, k) {
  row <- riskiness_settings[riskiness_settings$setting == setting, ]
  if (k == decay_rate_manuscript) {
    return(sprintf("%.2f (%.2f)", row$ach_max, row$ratio))
  }
  sprintf(
    "%.2f (%.2f)",
    equivalent_ach_max(setting, k),
    riskiness_ratio(setting, k)
  )
}

ventilation_sensitivity_table <- function() {
  x <- ventilation_scenarios
  ventilation <- function(setting) {
    vapply(x$decay_rate, format_ventilation, character(1), setting = setting)
  }
  reduction <- function(coverage_type) {
    mapply(decay_sensitivity_value, x$archetype, x$decay_rate, coverage_type)
  }
  data.frame(
    "Archetype" = ifelse(x$archetype == "flu", "Influenza A/B", "SARS-CoV-2"),
    "Range" = x$range,
    "School" = ventilation("school"),
    "Workplace" = ventilation("workplace"),
    "Leisure" = ventilation("leisure"),
    "Household" = ventilation("household"),
    "Random (%)" = reduction("random"),
    "Targeted (%)" = reduction("targeted_riskiness"),
    check.names = FALSE,
    row.names = NULL
  )
}
