source(here::here("packages.R"))

# Shared parameters between scenarios
config <- list(
  dt = 0.5,
  simulation_time_days = 4 * 365,
  timestep_uvc_on = 1,
  disable_hospitalisation = TRUE,
  human_population = 50000,
  setting_size = list(
    size_per_individual_workplace = 10,
    size_per_individual_school = 3.33,
    size_per_individual_leisure = 2,
    size_per_individual_household = 20
  )
)

# Number of simulations per scenario
N <- 50

archetypes <- c("flu", "sars_cov_2")

# Generate all parameter lists for this figure
simulation_settings <- tidyr::crossing(
  archetype = archetypes,
  coverage_type = c("random", "targeted_riskiness"),
  coverage = seq(0, 1, by = 0.2),
  riskiness = "setting_specific_riskiness",
  efficacy = seq(0.2, 1, by = 0.2),
  figure = 4,
  iteration = 1:N,
  scenario = "epidemic"
) |>
  mutate(
    id = row_number(),
    seed = 1000 * match(archetype, archetypes) + iteration
  )

parameter_lists <- purrr::pmap(
  simulation_settings,
  expand_parameters,
  config = config
)

# Total number of simulations to run
length(parameter_lists)

slug <- ids::adjective_animal()
time <- format(Sys.time(), "%Y%m%d_%H%M%S")
name1 <- paste("figure_4_simulation_settings", slug, time, sep = "-")
name2 <- paste("figure_4_parameter_lists", slug, time, sep = "-")

data_dir <- here::here(
  "figures",
  "epidemic_scenario",
  "data"
)

dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)

saveRDS(
  simulation_settings,
  file.path(data_dir, paste0(name1, ".rds"))
)

saveRDS(
  parameter_lists,
  file.path(data_dir, paste0(name2, ".rds"))
)
