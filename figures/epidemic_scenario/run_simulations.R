source(here::here("packages.R"))

source(here::here("figures", "epidemic_scenario", "version.R"))


parameter_lists <- readRDS(file.path(
  data_dir,
  paste0("figure_4_parameter_lists-", version, ".rds")
))

output_dir <- file.path(data_dir, version)
if (!dir.create(output_dir)) {
  stop("Could not create output directory: ", output_dir)
}
message("Saving paired simulations to ", output_dir)

purrr::walk(
  parameter_lists,
  run_simulation,
  file_save = TRUE,
  directory = paste0(output_dir, "/"),
  .progress = "Running paired epidemic simulations"
)
