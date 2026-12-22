# Run times of helios, as measured by figures/computational_performance

performance_summary <- function() {
  readr::read_csv(
    here::here("figures", "computational_performance", "results_summary.csv"),
    show_col_types = FALSE
  )
}

# One value from the summary, e.g. the median seconds to simulate one year
performance_value <- function(
  statistic,
  human_population = 50000,
  years = 1,
  version = "v1.0"
) {
  data <- performance_summary()
  row <- data[
    data$version == version &
      data$human_population == human_population &
      data$years == years,
  ]
  if (nrow(row) != 1L) {
    stop("Expected one performance summary row")
  }
  row[[statistic]]
}
