# Wells-Riley parameters, as used to parameterise between-location riskiness
emission_rate <- 27 # infectious units emitted per infectious person per hour
infection_prob_per_unit <- 1.37e-2 # probability of infection per inhaled unit
breathing_rate <- 0.45 # m^3 per hour
room_height <- 2.5 # m
occupancy <- 100 # room occupants; cancels from the ratio

# Decay rate used throughout the manuscript, from a SARS-CoV-2 source
decay_rate_manuscript <- 0.64 # per hour

# Floor area per person, dwell time and ACH range of each setting type, with the
# riskiness ratio and log-standard deviation used throughout the manuscript
riskiness_settings <- tibble::tribble(
  ~setting    , ~area_per_person , ~dwell_time , ~ach_min , ~ach_max , ~ratio , ~sd    ,
  "school"    ,  3.33            ,  8          , 0.10     , 2.90     , 4.75   , 0.3544 ,
  "workplace" , 10               ,  8          , 0.22     , 4.84     , 6.35   , 0.5072 ,
  "household" , 20               , 12          , 0.21     , 1.48     , 2.50   , 0.0871 ,
  "leisure"   ,  2               ,  2.5        , 0.22     , 4.84     , 5.50   , 0.4278
)

# Wells-Riley probability of infection for a single exposure, using the
# transient airborne concentration evaluated at the dwell time. The transient
# term matters only where the dwell time is short relative to 1 / (ACH + k_D),
# which among these settings is leisure alone.
infection_probability <- function(ach, area_per_person, dwell_time, k, r) {
  volume <- occupancy * area_per_person * room_height
  alpha <- ach + k
  concentration <- emission_rate /
    (volume * alpha) *
    (1 - exp(-alpha * dwell_time))
  1 - exp(-r * breathing_rate * concentration * dwell_time)
}

# Riskiness ratio: infection probability at the least ventilated location
# divided by that at the most ventilated location of the same setting type
riskiness_ratio <- function(setting, k, r = infection_prob_per_unit) {
  row <- riskiness_settings[riskiness_settings$setting == setting, ]
  p <- function(ach) {
    infection_probability(ach, row$area_per_person, row$dwell_time, k, r)
  }
  p(row$ach_min) / p(row$ach_max)
}

# Upper end of the ACH range that, at the manuscript decay rate and with the lower
# end unchanged, gives the same riskiness ratio as the decay rate k
equivalent_ach_max <- function(setting, k) {
  row <- riskiness_settings[riskiness_settings$setting == setting, ]
  p <- function(ach) {
    infection_probability(
      ach,
      row$area_per_person,
      row$dwell_time,
      decay_rate_manuscript,
      infection_prob_per_unit
    )
  }
  target <- riskiness_ratio(setting, k)
  excess_ratio <- function(ach_max) p(row$ach_min) / p(ach_max) - target
  uniroot(excess_ratio, c(row$ach_min, 100), tol = 1e-9)$root
}

# Log-standard deviation placing 80% of the truncated lognormal distribution
# within [1 / sqrt(ratio / 2), sqrt(ratio / 2)]. This interval is empty for ratios
# of two or less, for which we assume (effectively) no variation. The value is not
# exactly zero so that helios draws the same random numbers in every simulation.
riskiness_sd <- function(ratio, mass = 0.8) {
  if (ratio <= 2) {
    return(1e-3)
  }
  inner <- log(ratio / 2) / 2
  outer <- log(ratio) / 2
  excess_mass <- function(sd) {
    (2 * pnorm(inner / sd) - 1) / (2 * pnorm(outer / sd) - 1) - mass
  }
  uniroot(excess_mass, c(1e-3, 20), tol = 1e-9)$root
}

# Mean of the truncated lognormal distribution, which has median one
mean_riskiness <- function(ratio, sd) {
  bound <- log(ratio) / 2
  exp(sd^2 / 2) *
    (pnorm(bound / sd - sd) - pnorm(-bound / sd - sd)) /
    (2 * pnorm(bound / sd) - 1)
}

# Riskiness distributions implied by decay rate k, along with the factor by which
# to multiply each setting's beta so that mean transmissibility is unchanged from
# the distributions used throughout the manuscript
decay_riskiness <- function(k) {
  riskiness_settings |>
    dplyr::rowwise() |>
    dplyr::transmute(
      setting,
      mean_manuscript = mean_riskiness(ratio, sd),
      ratio = riskiness_ratio(setting, k),
      sd = riskiness_sd(ratio),
      mean = mean_riskiness(ratio, sd),
      beta_factor = mean_manuscript / mean
    ) |>
    dplyr::ungroup()
}

set_decay_riskiness <- function(param, k) {
  riskiness <- decay_riskiness(k)
  for (i in seq_len(nrow(riskiness))) {
    row <- riskiness[i, ]
    param <- set_setting_specific_riskiness(
      param,
      setting = row$setting,
      mean = 0,
      sd = row$sd,
      min = 1 / sqrt(row$ratio),
      max = sqrt(row$ratio)
    )
    beta <- paste0("beta_", row$setting)
    param[[beta]] <- param[[beta]] * row$beta_factor
  }
  param
}
