# Computational performance

Times `helios` simulations across population sizes and simulated durations, using the settings of
the endemic analyses, for the version used in the paper and the version it was developed from.

Install the two versions into their own libraries (from the root of `helios-paper`):

```r
library_dir <- "figures/computational_performance/library"
dir.create(file.path(library_dir, "previous"), recursive = TRUE)
dir.create(file.path(library_dir, "v1.0"))
remotes::install_github("mrc-ide/individual@v0.1.19")
# The last commit before the changes made for v1.0
remotes::install_github("petal-code/helios@6d9f1f3", lib = file.path(library_dir, "previous"), upgrade = "never")
remotes::install_github("petal-code/helios@helios-v1.0", lib = file.path(library_dir, "v1.0"), upgrade = "never")
```

Installing `helios@6d9f1f3` may replace `individual` with the branch it asks for, which differs from
v0.1.19 only in compiler fixes. Reinstall v0.1.19 afterwards so that both versions use the same one.

Then run `generate_data.R` (about an hour, with up to three simulations at once and a peak of around
10 GB of memory) followed by `analyse_results.R`.

- `case.R`: times one simulation in a fresh R process
- `timings.csv`: one row per simulation
- `results_summary.csv`: medians and ranges across the three replicates, read by the manuscript
- `plot.png`: the figure in the Supplementary Information
