# helios-paper

Code and manuscript for "Modelling the public-health impact of indoor air quality interventions on respiratory virus transmission" ([medRxiv](https://www.medrxiv.org/content/10.64898/2026.06.06.26355067v1)) based on the [`helios`](https://github.com/petal-code/helios/tree/helios-v1.0) R package.

## File structure

- `R/`: Reusable functions
- `figures/`: Scripts to set-up, run, analyse, and produce figures
- `manuscript/`: Quarto files for the manuscript and supplementary information
- `tables/`: Tables to be included in the manuscript
- `tests/`: Lightweight tests for functions

## Installation

To reproduce the simulations in the paper, use `helios` v1.0 (Git tag `helios-v1.0`).
Install it from source in R using the commands below.
You will need a C++ compiler.

```r
install.packages("remotes")
remotes::install_github("mrc-ide/individual@v0.1.19", upgrade = "never")
remotes::install_github("petal-code/helios@helios-v1.0", upgrade = "never")
```

Install the remaining R packages before running the scripts.

```r
install.packages(c(
  "cli", "cowplot", "ggh4x", "gt", "here", "ids", "knitr", "magrittr",
  "patchwork", "rlang", "rmarkdown", "scales", "tidyverse", "viridis"
))
```

Run scripts from the repository root.
Rendering the manuscript as a PDF also requires Quarto and a LaTeX distribution.
The [computational performance comparison](figures/computational_performance/README.md) has separate instructions for installing two versions of `helios` side by side.
