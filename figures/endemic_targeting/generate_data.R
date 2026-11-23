source(here::here("packages.R"))
# Figure 3: targeted vs random

# Core parameters
archetypes <- c("flu", "sars_cov_2")
iterations <- 1:25
years_to_simulate <- 40
simulation_time_days <- (365 * years_to_simulate)
human_population <- 50000
duration_of_immunity <- 365
external_infection_probability <- 1 / human_population
riskiness <- "setting_specific_riskiness"
dt <- 0.5

size_per_individual_workplace <- 10
size_per_individual_school <- 3.33
size_per_individual_leisure <- 2
size_per_individual_household <- 20

# Initial conditions for SARS-CoV-2:
initial_S_SC2 <- round(0.4 * human_population)
initial_E_SC2 <- round(0.01 * human_population)
initial_I_SC2 <- round(0.02 * human_population)
initial_R_SC2 <- human_population -
  initial_S_SC2 -
  initial_E_SC2 -
  initial_I_SC2

# Initial conditions for flu:
initial_S_flu <- round(0.67 * human_population)
initial_E_flu <- round(0.006 * human_population)
initial_I_flu <- round(0.012 * human_population)
initial_R_flu <- human_population -
  initial_S_flu -
  initial_E_flu -
  initial_I_flu

simulations_to_run <- rbind(
  expand.grid(
    archetype = archetypes,
    coverage = seq(0.2, 0.8, 0.2),
    efficacy = seq(0.2, 0.8, 0.2), # Low / medium / high efficacy
    coverage_type = c("random", "targeted_riskiness"),
    iteration = iterations,
    riskiness = riskiness,
    stringsAsFactors = FALSE
  )
)

# Seed by archetype and iteration only, so that every coverage, efficacy and
# allocation strategy within a replicate shares a seed. Runs in the same
# replicate are then identical until the intervention switches on, and
# random and targeted runs can be compared as pairs. Figure 2 uses the same
# seeds, so its random allocation runs match those here.
simulations_to_run <- simulations_to_run |>
  dplyr::mutate(
    scenario = "endemic",
    ID = 1:n(),
    seed = 1000 * match(archetype, archetypes) + iteration
  ) |>
  dplyr::arrange(
    archetype,
    coverage_type,
    coverage,
    efficacy,
    iteration
  )

parameter_lists <- list()

for (i in 1:nrow(simulations_to_run)) {
  if (simulations_to_run$archetype[i] == "sars_cov_2") {
    parameter_lists[[i]] <- get_parameters(
      archetype = simulations_to_run$archetype[i],
      overrides = list(
        human_population = human_population,
        number_initial_S = initial_S_SC2,
        number_initial_E = initial_E_SC2,
        number_initial_I = initial_I_SC2,
        number_initial_R = initial_R_SC2,
        endemic_or_epidemic = "endemic",
        dt = dt,
        duration_immune = duration_of_immunity,
        prob_inf_external = external_infection_probability,
        simulation_time = simulation_time_days,
        seed = simulations_to_run$seed[i],
        size_per_individual_workplace = size_per_individual_workplace,
        size_per_individual_school = size_per_individual_school,
        size_per_individual_leisure = size_per_individual_leisure,
        size_per_individual_household = size_per_individual_household
      )
    )
  } else if (simulations_to_run$archetype[i] == "flu") {
    parameter_lists[[i]] <- get_parameters(
      archetype = simulations_to_run$archetype[i],
      overrides = list(
        human_population = human_population,
        number_initial_S = initial_S_flu,
        number_initial_E = initial_E_flu,
        number_initial_I = initial_I_flu,
        number_initial_R = initial_R_flu,
        endemic_or_epidemic = "endemic",
        dt = dt,
        duration_immune = duration_of_immunity,
        prob_inf_external = external_infection_probability,
        simulation_time = simulation_time_days,
        seed = simulations_to_run$seed[i],
        size_per_individual_workplace = size_per_individual_workplace,
        size_per_individual_school = size_per_individual_school,
        size_per_individual_leisure = size_per_individual_leisure,
        size_per_individual_household = size_per_individual_household
      )
    )
  }
  # UVC parameters
  if (simulations_to_run$coverage[i] > 0) {
    parameter_lists[[i]] <- parameter_lists[[i]] |>
      set_uvc(
        setting = "joint",
        coverage = simulations_to_run$coverage[i],
        coverage_target = "square_footage",
        coverage_type = simulations_to_run$coverage_type[i],
        efficacy = simulations_to_run$efficacy[i],
        timestep = 365 * 20 * 2 # Turn on UV-C at the start of year 21, adjust for dt=0.5
      )
  }

  # Riskiness settings
  if (simulations_to_run$riskiness[i] == "setting_specific_riskiness") {
    parameter_lists[[i]] <- parameter_lists[[i]] |>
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
  }
}

simulations_to_run <- simulations_to_run |>
  dplyr::mutate(
    figure = 3
  ) |>
  select(
    ID,
    figure,
    scenario,
    iteration,
    everything()
  )

for (i in 1:length(parameter_lists)) {
  parameter_lists[[i]]$figure <- simulations_to_run$figure[i]
  parameter_lists[[i]]$scenario <- simulations_to_run$scenario[i]
  parameter_lists[[i]]$id <- simulations_to_run$ID[i]
  parameter_lists[[i]]$iteration <- simulations_to_run$iteration[i]
  parameter_lists[[i]]$archetype_label <- simulations_to_run$archetype[i]
  parameter_lists[[i]]$coverage <- simulations_to_run$coverage[i]
  parameter_lists[[i]]$efficacy <- simulations_to_run$efficacy[i]
  parameter_lists[[i]]$coverage_type <- simulations_to_run$coverage_type[i]
}

saveRDS(
  parameter_lists,
  "figures/endemic_targeting/figure_3_parameter_list.rds"
)
