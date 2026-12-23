source(here::here("packages.R"))

# Epidemic simulations at the bounds of the decay rates reported for each
# pathogen. Seeds, population and initial conditions match those of
# figures/epidemic_scenario, whose results we use for the manuscript decay rate.
# Takes around 75 minutes on four cores.
n_cores <- 4
N <- 50
population <- 50000

archetypes <- c("flu", "sars_cov_2")

config <- list(
  dt = 0.5,
  # Shorter than in figures/epidemic_scenario, but every epidemic is over by then
  simulation_time_days = 500,
  timestep_uvc_on = 1,
  human_population = population,
  setting_size = list(
    size_per_individual_workplace = 10,
    size_per_individual_school = 3.33,
    size_per_individual_leisure = 2,
    size_per_individual_household = 20
  )
)

simulation_settings <- tidyr::crossing(
  iteration = 1:N,
  tribble(
    ~archetype   , ~decay_rate ,
    "flu"        , 0.24        ,
    "flu"        , 2           ,
    "sars_cov_2" , 0.24        ,
    "sars_cov_2" , 1.39
  ),
  tribble(
    ~coverage_type       , ~coverage ,
    "none"               , 0         ,
    "random"             , 0.4       ,
    "targeted_riskiness" , 0.4
  )
) |>
  mutate(
    efficacy = 0.6,
    id = row_number(),
    seed = 1000 * match(archetype, archetypes) + iteration
  )

run_one <- function(i) {
  x <- simulation_settings[i, ]
  result <- expand_parameters(
    archetype = x$archetype,
    coverage_type = x$coverage_type,
    coverage = x$coverage,
    riskiness = "none",
    efficacy = x$efficacy,
    iteration = x$iteration,
    figure = "decay_sensitivity",
    scenario = "epidemic",
    id = x$id,
    seed = x$seed,
    config = config
  ) |>
    set_decay_riskiness(x$decay_rate) |>
    helios::run_simulation() |>
    purrr::pluck("result")

  # The final size is only final if nobody is still infected
  stopifnot(tail(result$E_count + result$I_count, 1) == 0)

  df <- pivot_to_long(result)
  x |>
    mutate(
      epidemic_final_size = epidemic_final_size(df),
      peak_daily_incidence = peak_daily_incidence(
        df,
        dt = config$dt,
        per = 1000
      )
    )
}

output <- here::here("figures", "decay_sensitivity", "simulations.csv")
unlink(output)

# Save after each iteration of all scenarios, so progress is kept
for (ids in split(simulation_settings$id, simulation_settings$iteration)) {
  results <- mclapply(ids, run_one, mc.cores = n_cores, mc.preschedule = FALSE)
  failed <- purrr::map_lgl(results, inherits, "try-error")
  if (any(failed)) {
    stop(results[[which(failed)[1]]])
  }
  readr::write_csv(bind_rows(results), output, append = file.exists(output))
}
