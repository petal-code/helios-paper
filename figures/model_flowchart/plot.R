source(here::here("packages.R"))

# Flowchart of the modelling framework. Coordinates are in inches, and each term
# of the force of infection has the colour of the component that determines it.
width <- 7
height <- 8.3

col_calibration <- "#395D9C"
col_indoor <- "#C8611A"
col_aqi <- "#1E8A5F"
col_model <- "#4A4A4A"
tint <- function(col, amount = 0.08) {
  rgb(colorRamp(c("white", col))(amount), maxColorValue = 255)
}

pt <- function(size) size / .pt # font sizes in points

panel <- function(xmin, xmax, ymin, ymax, col, label, title, indent = 0.1) {
  list(
    annotate(
      "rect",
      xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
      fill = tint(col), colour = NA
    ),
    annotate(
      "text",
      x = xmin + indent, y = ymax - 0.16,
      label = paste0(label, "  ", title),
      hjust = 0, size = pt(9), fontface = "bold", colour = col
    )
  )
}

box <- function(xmin, xmax, ymin, ymax, col) {
  annotate(
    "rect",
    xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
    fill = "white", colour = col, linewidth = 0.35
  )
}

heading <- function(x, y, label) {
  annotate("text", x = x, y = y, label = label, size = pt(7.5), fontface = "bold", colour = "grey15")
}

note <- function(x, y, label, hjust = 0.5, size = 7, col = "grey25", vjust = 0.5) {
  annotate(
    "text",
    x = x, y = y, label = label,
    hjust = hjust, vjust = vjust, size = pt(size), colour = col, lineheight = 0.95
  )
}

math <- function(x, y, label, size = 8, col = "grey15", hjust = 0.5) {
  annotate("text", x = x, y = y, label = label, parse = TRUE, size = pt(size), colour = col, hjust = hjust)
}

flow <- function(x, y, col = col_model, linewidth = 0.6) {
  annotate(
    "path",
    x = x, y = y, colour = col, linewidth = linewidth, linejoin = "mitre",
    arrow = arrow(length = unit(0.075, "inches"), type = "closed")
  )
}

# Rescale values to the plotting area of a small inset
rescale_to <- function(x, from, to) to[1] + (x - from[1]) / diff(from) * diff(to)

workplace <- filter(riskiness_settings, setting == "workplace")

# Inset 1: ventilation range of each setting type
inset_ach <- riskiness_settings |>
  mutate(
    label = str_to_title(setting),
    y = 7.41 - 0.145 * (match(setting, c("household", "school", "workplace", "leisure")) - 1)
  )
ach_x <- function(ach) rescale_to(ach, c(0, 5), c(3.62, 4.68))

# Inset 2: airborne concentration by ventilation rate, relative to no ventilation
inset_conc <- tibble(ach = seq(0, 5, 0.05)) |>
  mutate(conc = decay_rate_manuscript / (ach + decay_rate_manuscript))
conc_x <- function(ach) rescale_to(ach, c(0, 5), c(5.32, 6.72))
conc_y <- function(conc) rescale_to(conc, c(0, 1), c(6.94, 7.42))
inset_ends <- tibble(ach = c(workplace$ach_min, workplace$ach_max)) |>
  mutate(conc = decay_rate_manuscript / (ach + decay_rate_manuscript))

# Inset 4: truncated lognormal riskiness distribution
bound <- sqrt(workplace$ratio)
inset_risk <- tibble(gamma = seq(1 / bound, bound, length.out = 200)) |>
  mutate(density = dlnorm(gamma, 0, workplace$sd))
risk_x <- function(gamma) rescale_to(gamma, c(0, 2.7), c(3.05, 4.62))
risk_y <- function(density) rescale_to(density, c(0, 1), c(5.42, 5.84))
inset_risk_area <- bind_rows(
  tibble(gamma = 1 / bound, density = 0),
  inset_risk,
  tibble(gamma = bound, density = 0)
)

# Positions of the terms of the force of infection
eq_y <- 4.44
eq_x <- c(lambda = 0.72, beta = 1.85, gamma = 3.25, prop = 4.42, aqi = 6.42)

flowchart <- ggplot() +
  # ---- A. Epidemiological calibration
  panel(0, 2.7, 4.98, 8.25, col_calibration, "A", "Epidemiological calibration") +
  note(0.1, 7.88, "Sets the overall level of transmission\nin each setting type", hjust = 0, col = col_calibration) +
  box(0.12, 2.58, 6.72, 7.68, col_calibration) +
  heading(1.35, 7.54, "Share of transmission by setting type") +
  note(0.24, 7.35 - 0.155 * 0:3, c("Household", "School or workplace", "Leisure", "Community"), hjust = 0) +
  note(2.46, 7.35 - 0.155 * 0:3, c("30%", "30%", "30%", "10%"), hjust = 1) +
  box(0.62, 2.58, 5.94, 6.54, col_calibration) +
  heading(1.6, 6.4, "Reproduction number") +
  note(0.72, c(6.22, 6.06), c("Influenza A/B archetype", "SARS-CoV-2 archetype"), hjust = 0) +
  math(2.48, c(6.22, 6.06), c("R[0] %~~% 1.5", "R[0] %~~% 2.5"), size = 7, hjust = 1) +
  box(1.12, 2.58, 5.12, 5.76, col_calibration) +
  heading(1.85, 5.62, "Transmissibility") +
  math(1.85, 5.45, "beta[s]*' for each setting type'", size = 7.5, col = col_calibration) +
  note(1.85, 5.25, "Shares set the ratios, reproduction\nnumber sets the overall level", size = 6, col = "grey40") +
  flow(c(1.85, 1.85), c(5.94, 5.78), col_calibration) +
  flow(c(0.37, 0.37, 1.1), c(6.72, 5.44, 5.44), col_calibration) +

  # ---- B. Indoor-air model
  panel(2.82, 7, 4.98, 8.25, col_indoor, "B", "Indoor-air model") +
  note(2.92, 7.88, "Sets how much risk varies between locations of the same setting type\n(run once per setting type, before the simulation)", hjust = 0, col = col_indoor) +
  box(2.94, 4.8, 6.6, 7.68, col_indoor) +
  heading(3.87, 7.55, "Ventilation range (ACH)") +
  geom_segment(
    data = inset_ach,
    aes(x = ach_x(ach_min), xend = ach_x(ach_max), y = y, yend = y),
    colour = col_indoor, linewidth = 1.3
  ) +
  geom_text(data = inset_ach, aes(x = 3.0, y = y, label = label), hjust = 0, size = pt(6.5), colour = "grey25") +
  annotate("segment", x = ach_x(0), xend = ach_x(5), y = 6.86, yend = 6.86, colour = "grey60", linewidth = 0.3) +
  annotate("text", x = ach_x(c(0, 5)), y = 6.78, label = c("0", "5"), size = pt(6), colour = "grey40") +
  note(4.15, 6.69, "Air changes per hour", size = 6, col = "grey40") +
  box(5.08, 6.88, 6.6, 7.68, col_indoor) +
  heading(5.98, 7.55, "Airborne concentration") +
  annotate(
    "path",
    x = conc_x(c(0, 0, 5)), y = conc_y(c(1, 0, 0)), colour = "grey60", linewidth = 0.3
  ) +
  geom_path(data = inset_conc, aes(x = conc_x(ach), y = conc_y(conc)), colour = col_indoor, linewidth = 0.6) +
  geom_point(data = inset_ends, aes(x = conc_x(ach), y = conc_y(conc)), colour = col_indoor, size = 1.5) +
  math(6.2, 7.28, "C[ss] == frac(pi, nu*(ACH + k[D]))", size = 6.5) +
  note(6.02, 6.86, "Air changes per hour", size = 6, col = "grey40") +
  note(6.02, 6.71, "(points mark the workplace range)", size = 6, col = "grey40") +
  flow(c(4.8, 5.06), c(7.14, 7.14), col_indoor) +
  box(5.08, 6.88, 5.16, 6.36, col_indoor) +
  heading(5.98, 6.22, "Range of infection risk") +
  math(5.98, 6.02, "P == 1 - exp(-r*B*C[ss]*tau)", size = 7) +
  note(5.98, 5.86, "Wells–Riley equation", size = 6, col = "grey40") +
  math(5.98, 5.6, "R[s] == frac(P*' at lowest ACH', P*' at highest ACH')", size = 7) +
  note(5.98, 5.28, "From 2.5 (households) to 6.35 (workplaces)", size = 6, col = "grey40") +
  flow(c(5.98, 5.98), c(6.6, 6.38), col_indoor) +
  box(2.94, 4.8, 5.16, 6.36, col_indoor) +
  heading(3.87, 6.22, "Riskiness distribution") +
  math(3.87, 6.05, "gamma[js]*' for each location'", size = 7.5, col = col_indoor) +
  geom_polygon(data = inset_risk_area, aes(x = risk_x(gamma), y = risk_y(density)), fill = tint(col_indoor, 0.3)) +
  geom_path(data = inset_risk, aes(x = risk_x(gamma), y = risk_y(density)), colour = col_indoor, linewidth = 0.6) +
  annotate("segment", x = risk_x(0), xend = risk_x(2.7), y = risk_y(0), yend = risk_y(0), colour = "grey60", linewidth = 0.3) +
  annotate("segment", x = risk_x(1), xend = risk_x(1), y = risk_y(0), yend = risk_y(0.95), colour = "grey40", linewidth = 0.3, linetype = "dashed") +
  annotate("text", x = risk_x(0:2), y = 5.35, label = 0:2, size = pt(6), colour = "grey40") +
  note(3.87, 5.25, "Truncated lognormal (workplaces shown)", size = 6, col = "grey40") +
  flow(c(5.08, 4.82), c(5.76, 5.76), col_indoor) +

  # ---- Force of infection
  annotate("rect", xmin = 0.01, xmax = 6.99, ymin = 3.88, ymax = 4.8, fill = "white", colour = "grey30", linewidth = 0.5) +
  math(eq_x["lambda"], eq_y, "lambda[ijs](t)", size = 14) +
  math(1.33, eq_y, "'='", size = 14) +
  math(eq_x["beta"], eq_y, "beta[s]", size = 14, col = col_calibration) +
  math(2.55, eq_y, "'' %*% ''", size = 14) +
  math(eq_x["gamma"], eq_y, "gamma[js]", size = 14, col = col_indoor) +
  math(3.85, eq_y, "'' %*% ''", size = 14) +
  math(eq_x["prop"], eq_y, "frac(I[js](t), N[js])", size = 12, col = col_model) +
  math(5.42, eq_y, "'' %*% ''", size = 14) +
  math(eq_x["aqi"], eq_y, "(1 - E[js])", size = 14, col = col_aqi) +
  note(eq_x["lambda"], 4.03, "Force of infection", size = 6.5, col = "grey25") +
  note(eq_x["beta"], 4.03, "Setting type", size = 6.5, col = col_calibration) +
  note(eq_x["gamma"], 4.03, "Location", size = 6.5, col = col_indoor) +
  note(eq_x["prop"], 4.03, "Proportion infectious", size = 6.5, col = col_model) +
  note(eq_x["aqi"], 4.03, "AQI, if installed", size = 6.5, col = col_aqi) +
  flow(c(eq_x["beta"], eq_x["beta"]), c(5.12, 4.82), col_calibration) +
  flow(c(eq_x["gamma"], eq_x["gamma"]), c(5.16, 4.82), col_indoor) +

  # ---- C. Individual-based simulation
  panel(0, 4.98, 1.42, 3.7, col_model, "C", "Individual-based simulation", indent = 0.84) +
  note(4.3, 3.54, "Repeated every 0.5 days", hjust = 1, col = col_model) +
  box(0.12, 1.32, 2.4, 3.3, col_model) +
  heading(0.72, 3.16, "Exposure") +
  note(0.72, 2.79, "Sum over locations\nvisited, plus\ncommunity", size = 6.5) +
  math(0.72, 2.52, "lambda[i](t)", size = 7.5) +
  box(1.52, 2.6, 2.4, 3.3, col_model) +
  heading(2.06, 3.16, "Infection") +
  note(2.06, 2.86, "Each susceptible\nperson, with\nprobability", size = 6.5) +
  math(2.06, 2.52, "1 - exp(-lambda[i]*Delta*t)", size = 7) +
  box(2.8, 3.74, 2.4, 3.3, col_model) +
  heading(3.27, 3.16, "Progression") +
  math(3.27, 2.88, "S %->% E %->% I %->% R", size = 7) +
  note(3.27, 2.6, "Immunity wanes in\nendemic scenarios", size = 6) +
  box(3.94, 4.86, 2.4, 3.3, col_model) +
  heading(4.4, 3.16, "Occupancy") +
  note(4.4, 2.78, "Count infectious\npeople in each\nlocation", size = 6.5) +
  flow(c(1.32, 1.5), c(2.85, 2.85)) +
  flow(c(2.6, 2.78), c(2.85, 2.85)) +
  flow(c(3.74, 3.92), c(2.85, 2.85)) +
  flow(c(eq_x["lambda"], eq_x["lambda"]), c(3.88, 3.32)) +
  flow(c(4.4, 4.4), c(3.3, 3.86)) +
  box(0.12, 4.86, 1.54, 2.16, col_model) +
  heading(2.49, 2.02, "Synthetic population of 50,000 people") +
  note(2.49, 1.76, "Children, adults and elderly people assigned to households, schools, workplaces\nand leisure venues, using US data on household, school and workplace sizes", size = 6.5) +
  flow(c(0.72, 0.72), c(2.16, 2.38)) +
  flow(c(4.4, 4.4), c(2.16, 2.38)) +

  # ---- D. Air quality interventions
  panel(5.1, 7, 1.42, 3.7, col_aqi, "D", "AQI scenarios") +
  box(5.22, 6.88, 1.54, 3.38, col_aqi) +
  heading(6.05, 3.2, "Efficacy") +
  note(6.05, 2.99, "20–100% reduction in\nforce of infection", size = 6.5) +
  heading(6.05, 2.68, "Coverage") +
  note(6.05, 2.42, "20–100% of the floor area\nof schools, workplaces\nand leisure venues", size = 6.5) +
  heading(6.05, 2.06, "Allocation") +
  note(6.05, 1.91, "Random, or", size = 6.5) +
  math(6.05, 1.76, "'targeted to highest '*gamma[js]", size = 6.5, col = col_indoor) +
  flow(c(eq_x["aqi"], eq_x["aqi"]), c(3.38, 3.86), col_aqi) +

  # ---- E. Outcomes
  panel(0, 7, 0, 1.22, col_model, "E", "Outcomes") +
  note(6.9, 1.06, "For each pathogen archetype, across 50 replicates", hjust = 1, col = col_model) +
  box(0.12, 3.42, 0.12, 0.86, col_model) +
  heading(1.77, 0.72, "Endemic scenarios (40 years, AQIs after year 20)") +
  note(1.77, 0.48, "Annualized incidence\nPrevalence of active infection", size = 7) +
  note(1.77, 0.24, "Years 31–40, relative to years 11–20 (before AQIs)", size = 6, col = "grey40") +
  box(3.58, 6.88, 0.12, 0.86, col_model) +
  heading(5.23, 0.72, "Epidemic scenarios (4 years, AQIs from start)") +
  note(5.23, 0.48, "Final epidemic size\nPeak incidence", size = 7) +
  note(5.23, 0.24, "Relative to simulations without AQIs", size = 6, col = "grey40") +
  flow(c(2.49, 2.49), c(1.42, 1.24)) +

  coord_fixed(xlim = c(0, width), ylim = c(0, height), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA))

ggsave(
  here::here("figures", "model_flowchart", "plot.png"),
  plot = flowchart,
  h = height,
  w = width,
  dpi = 600
)
