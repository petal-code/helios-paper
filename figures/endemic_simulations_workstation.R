#++++++++++++++++++++++++++++++++++++++++++++++#
#+++++ Figures 2 and 3 Workstation Script  +++++#
#++++++++++++++++++++++++++++++++++++++++++++++#

#+++ INTRO +++#
##'
##' This script performs the following actions to run the endemic helios simulations on a single
##' multi-core machine:
##'
##' 1. Loads the Figure 2 and Figure 3 parameter lists (as generated using the generate_data.R
##'    scripts in figures/endemic_scenario and figures/endemic_targeting)
##'
##' 2. Checks that every simulation runs for 40 years with UV-C switched on at the start of year 21
##'
##' 3. Drops the Figure 3 random allocation runs, which have the same settings and seed as a Figure 2
##'    run and so would be identical
##'
##' 4. Runs an instance of run_simulation_hipercow() for each remaining parameter list using a PSOCK
##'    cluster (works on Windows, macOS and Linux)
##'
##' 5. Stores the outputs in the helios-paper/figures/endemic_scenario/outputs and
##'    helios-paper/figures/endemic_targeting/outputs directories
##'
##' Note, figures/endemic_targeting/analyse_results.R reads its random allocation runs from the
##' Figure 2 outputs directory. To run this script the working directory must be ./helios-paper and
##' the packages in provision.R must be installed.

# Set the working directory to the project root:
setwd(dir = here::here())

# Load in the requisite packages:
library(helios)
source(here::here("R/run.R"))

# Number of cores to use (leave some free for the operating system; R allows at most 128
# connections, so the cluster is capped at 64 workers):
n_cores <- min(parallel::detectCores() - 2, 64)

# Output directories (run_simulation_hipercow() pastes the file name onto the directory, so each
# must end in "/"):
out_dir_fig2 <- "figures/endemic_scenario/outputs/"
out_dir_fig3 <- "figures/endemic_targeting/outputs/"

# Open the output folders, stopping if either already holds outputs so that batches are not mixed:
for (d in c(out_dir_fig2, out_dir_fig3)) {
  if (length(list.files(d, pattern = "\\.rds$")) > 0) {
    stop(
      "Outputs already present in ",
      d,
      ". Move or delete them before running this script."
    )
  }
  dir.create(
    d,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# Load in the Figure 2 and Figure 3 parameter lists:
fig2 <- readRDS(
  "figures/endemic_scenario/figure_2_parameter_list.rds"
)
fig3 <- readRDS(
  "figures/endemic_targeting/figure_3_parameter_list.rds"
)

# Check that every run lasts 40 years and switches UV-C on at the start of year 21 (simulation_time
# is in days; the UV-C timestep is in model timesteps, with dt = 0.5):
expected_days <- 365 * 40
expected_uvc_timestep <- 365 * 20 * 2
for (p in c(fig2, fig3)) {
  if (
    p$simulation_time != expected_days ||
      p$dt != 0.5 ||
      p$far_uvc_joint_timestep != expected_uvc_timestep
  ) {
    stop(
      "Parameter lists are not set up for 40-year runs (found simulation_time = ",
      p$simulation_time,
      ", far_uvc_joint_timestep = ",
      p$far_uvc_joint_timestep,
      "). Rerun both generate_data.R scripts."
    )
  }
}
message(
  "Checked: all runs are 40 years with UV-C switched on at the start of year 21"
)

# Check that every Figure 3 random run has a matching Figure 2 run before dropping it:
run_key <- function(p) {
  paste(
    p$archetype_label,
    round(p$coverage, 10),
    round(p$efficacy, 10),
    p$iteration,
    p$seed
  )
}
fig3_random <- vapply(fig3, function(p) p$coverage_type == "random", logical(1))
fig2_keys <- vapply(fig2, run_key, character(1))
fig3_random_keys <- vapply(fig3[fig3_random], run_key, character(1))
if (!all(fig3_random_keys %in% fig2_keys)) {
  stop("Some Figure 3 random runs have no matching Figure 2 run")
}

# Combine the runs, recording the output directory for each:
jobs <- c(
  lapply(fig2, function(p) list(parameters = p, directory = out_dir_fig2)),
  lapply(fig3[!fig3_random], function(p) {
    list(parameters = p, directory = out_dir_fig3)
  })
)
message(
  length(jobs),
  " simulations to run: ",
  length(fig2),
  " for Figure 2 and ",
  sum(!fig3_random),
  " targeted runs for Figure 3"
)

# Recreate the R session's temporary folder if it is missing (makeCluster() writes to it, and
# Windows can delete it while an R session is open):
invisible(tempdir(check = TRUE))

# Run the simulations in parallel (parLapplyLB() hands each worker a new simulation as soon as it
# finishes the previous one; outputs are saved to disk, so NULL is returned to save memory):
cl <- parallel::makeCluster(n_cores)
invisible(parallel::clusterEvalQ(cl, {
  library(helios)
  source(here::here("R/run.R"))
}))
invisible(parallel::parLapplyLB(cl, jobs, function(job) {
  run_simulation_hipercow(
    job$parameters,
    file_save = TRUE,
    directory = job$directory
  )
  NULL
}))
parallel::stopCluster(cl)

# Check that every simulation saved an output:
n_fig2 <- length(list.files(out_dir_fig2, pattern = "\\.rds$"))
n_fig3 <- length(list.files(out_dir_fig3, pattern = "\\.rds$"))
message(
  n_fig2,
  " of ",
  length(fig2),
  " Figure 2 outputs saved in ",
  out_dir_fig2
)
message(
  n_fig3,
  " of ",
  sum(!fig3_random),
  " Figure 3 targeted outputs saved in ",
  out_dir_fig3
)
