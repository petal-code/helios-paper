# Time one helios simulation in a fresh R process and append the result to a CSV file.
#
# Usage: Rscript case.R <helios_library> <version_label> <population> <years> <seed> <output_csv>
#
# <helios_library> is a library directory holding the version of helios to time (see README.md).
# The simulation uses the settings of the endemic analyses (figures/endemic_scenario), with AQIs
# at 40% coverage and 60% efficacy (random allocation) in place from the start of the simulation,
# so that every timestep includes the cost of the intervention.

args <- commandArgs(trailingOnly = TRUE)
library(helios, lib.loc = args[1])
version_label <- args[2]
human_population <- as.numeric(args[3])
years <- as.numeric(args[4])
seed <- as.integer(args[5])
output <- args[6]

# As in figures/endemic_scenario/generate_data.R (SARS-CoV-2 archetype):
S <- round(0.4 * human_population)
E <- round(0.01 * human_population)
I <- round(0.02 * human_population)
parameters <- get_parameters(
  archetype = "sars_cov_2",
  overrides = list(
    human_population = human_population,
    number_initial_S = S,
    number_initial_E = E,
    number_initial_I = I,
    number_initial_R = human_population - S - E - I,
    endemic_or_epidemic = "endemic",
    dt = 0.5,
    size_per_individual_workplace = 10,
    size_per_individual_school = 3.33,
    size_per_individual_leisure = 2,
    size_per_individual_household = 20,
    duration_immune = 365,
    prob_inf_external = 1 / human_population,
    simulation_time = round(365 * years),
    seed = seed
  )
)
parameters <- set_uvc(
  parameters,
  setting = "joint",
  coverage = 0.4,
  coverage_target = "square_footage",
  coverage_type = "random",
  efficacy = 0.6,
  timestep = 0
)
riskiness <- list(
  school = c(0.3544, 4.75),
  workplace = c(0.5072, 6.35),
  household = c(0.0871, 2.5),
  leisure = c(0.4278, 5.5)
)
for (setting in names(riskiness)) {
  ratio <- riskiness[[setting]][2]
  parameters <- set_setting_specific_riskiness(
    parameters,
    setting = setting,
    mean = 0,
    sd = riskiness[[setting]][1],
    min = 1 / sqrt(ratio),
    max = sqrt(ratio)
  )
}

# Time the simulation loop separately from the set-up that precedes it (building the synthetic
# population, assigning people to locations and allocating AQIs), by wrapping the function that
# helios calls to step the model forward.
loop_seconds <- NA_real_
simulation_loop <- individual::simulation_loop
timed_loop <- function(...) {
  start <- proc.time()[["elapsed"]]
  value <- simulation_loop(...)
  loop_seconds <<- proc.time()[["elapsed"]] - start
  value
}
utils::assignInNamespace("simulation_loop", timed_loop, "individual")

invisible(gc())
start <- proc.time()[["elapsed"]]
simulation <- run_simulation(parameters)
total_seconds <- proc.time()[["elapsed"]] - start

peak_mb <- as.numeric(gsub(
  "[^0-9]",
  "",
  grep("^VmHWM:", readLines("/proc/self/status"), value = TRUE)
)) /
  1024
counts <- simulation$result
row <- data.frame(
  version = version_label,
  human_population = human_population,
  years = years,
  seed = seed,
  timesteps = nrow(counts),
  setup_seconds = total_seconds - loop_seconds,
  loop_seconds = loop_seconds,
  total_seconds = total_seconds,
  peak_memory_mb = peak_mb,
  # Kept to check that the versions simulate the same dynamics
  mean_I_proportion = mean(counts$I_count) / human_population
)
utils::write.table(
  row,
  output,
  sep = ",",
  row.names = FALSE,
  col.names = !file.exists(output),
  append = file.exists(output)
)
