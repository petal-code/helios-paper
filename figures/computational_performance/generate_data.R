# Time helios simulations across population sizes and simulated durations, for the version of
# helios used in the paper (v1.0) and the version it was developed from.
#
# Each simulation runs in a fresh R process (see case.R). Up to three run at once, so this needs
# at least four cores. Results are appended to timings.csv; finished cases are skipped, so an
# interrupted run can be continued. See README.md for how the two versions are installed.

folder <- here::here("figures", "computational_performance")
libraries <- Sys.getenv("HELIOS_BENCH_LIBRARIES", file.path(folder, "library"))
output <- file.path(folder, "timings.csv")

seeds <- 1:3
case <- function(version, population, years, seed = seeds) {
  expand.grid(
    version = version,
    population = population,
    years = years,
    seed = seed,
    stringsAsFactors = FALSE
  )
}

lanes <- list(
  # Memory use grows with the square of the population, so the largest populations run one at a time
  large = rbind(
    case("v1.0", c(200000, 300000), 1),
    # A longer run of the previous version, to check that its run time is proportional to duration
    case("previous", 50000, 5, seed = 1)
  ),
  duration = rbind(
    case("v1.0", 50000, c(1, 2, 5, 10, 20, 40)),
    case("v1.0", c(10000, 25000, 100000), 1)
  ),
  previous = case("previous", c(10000, 25000, 50000, 100000), 1)
)

run_lane <- function(jobs) {
  for (i in seq_len(nrow(jobs))) {
    job <- jobs[i, ]
    # One file per case, so that simultaneous cases never write to the same file
    name <- sprintf(
      "%s_%d_%d_%d.csv",
      job$version,
      job$population,
      job$years,
      job$seed
    )
    path <- file.path(folder, "outputs", name)
    if (file.exists(path)) {
      next
    }
    system2(
      file.path(R.home("bin"), "Rscript"),
      shQuote(c(
        file.path(folder, "case.R"),
        file.path(libraries, job$version),
        job$version,
        format(job$population, scientific = FALSE),
        job$years,
        job$seed,
        path
      ))
    )
  }
}

dir.create(file.path(folder, "outputs"), showWarnings = FALSE)
invisible(parallel::mclapply(
  lanes,
  run_lane,
  mc.cores = length(lanes),
  mc.preschedule = FALSE
))

timings <- do.call(
  rbind,
  lapply(list.files(file.path(folder, "outputs"), full.names = TRUE), read.csv)
)
timings <- timings[
  order(timings$version, timings$human_population, timings$years, timings$seed),
]
write.csv(timings, output, row.names = FALSE)
