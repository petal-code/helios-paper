source(here::here("packages.R"))

# Flowchart of the modelling framework. Coordinates are in inches, and each term
# of the force of infection has the colour of the component that determines it.

# Example synthetic population, as shown in Figure 1 (takes about a minute)
population_size <- 200000
population <- get_parameters(list(
  human_population = population_size,
  number_initial_S = 190000,
  number_initial_E = 5000,
  number_initial_I = 4000,
  number_initial_R = 1000,
  simulation_time = 100,
  seed = 1
)) |>
  create_variables()

setting_sizes <- population$parameters_list$setting_sizes
age_groups <- c(Child = "child", Adult = "adult", Elderly = "elderly") |>
  map_int(\(x) population$variables_list$age_class$get_size_of(values = x))

dpi <- 600
width <- 7
height <- 8.15

col_calibration <- "#395D9C"
col_indoor <- "#C8611A"
col_aqi <- "#1E8A5F"
col_model <- "#4A4A4A"
col_population <- "#7A4A8C"
tint <- function(col, amount = 0.08) {
  rgb(colorRamp(c("white", col))(amount), maxColorValue = 255)
}

pt <- function(size) size / .pt # font sizes in points

panel <- function(xmin, xmax, ymin, ymax, col, label, title, indent = 0.1) {
  list(
    annotate(
      "rect",
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = tint(col),
      colour = NA
    ),
    annotate(
      "text",
      x = xmin + indent,
      y = ymax - 0.16,
      label = paste0(label, "  ", title),
      hjust = 0,
      size = pt(9),
      fontface = "bold",
      colour = col
    )
  )
}

box <- function(xmin, xmax, ymin, ymax, col) {
  annotate(
    "rect",
    xmin = xmin,
    xmax = xmax,
    ymin = ymin,
    ymax = ymax,
    fill = "white",
    colour = col,
    linewidth = 0.35
  )
}

heading <- function(x, y, label) {
  annotate(
    "text",
    x = x,
    y = y,
    label = label,
    size = pt(7.5),
    fontface = "bold",
    colour = "grey15"
  )
}

note <- function(
  x,
  y,
  label,
  hjust = 0.5,
  size = 7,
  col = "grey25",
  vjust = 0.5
) {
  annotate(
    "text",
    x = x,
    y = y,
    label = label,
    hjust = hjust,
    vjust = vjust,
    size = pt(size),
    colour = col,
    lineheight = 0.95
  )
}

# Typeset each label with the manuscript's Latin Modern fonts. Transparent
# backgrounds preserve the panel colours. Plot coordinates are in inches.
math <- function(x, y, label, size = 8, col = "grey15", hjust = 0.5) {
  dir <- tempfile("flowchart-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  run <- function(command, args) {
    output <- system2(command, args, stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(output, "status"))) {
      stop(paste(output, collapse = "\n"))
    }
  }

  map2(y, label, function(y, label) {
    base <- file.path(dir, "label")
    writeLines(
      c(
        "\\documentclass[border=0.5pt]{standalone}",
        "\\usepackage{amsmath,lmodern,xcolor}",
        "\\begin{document}",
        sprintf("\\fontsize{%g}{%g}\\selectfont", size, size * 1.2),
        sprintf("\\color[RGB]{%s}", paste(col2rgb(col), collapse = ",")),
        paste0("$\\displaystyle ", label, "$"),
        "\\end{document}"
      ),
      paste0(base, ".tex")
    )
    run(
      "pdflatex",
      c(
        "-halt-on-error",
        "-interaction=nonstopmode",
        paste0("-output-directory=", shQuote(dir)),
        shQuote(paste0(base, ".tex"))
      )
    )
    run(
      "pdftocairo",
      c(
        "-png",
        "-transp",
        "-singlefile",
        "-r",
        dpi,
        shQuote(paste0(base, ".pdf")),
        shQuote(base)
      )
    )
    img <- png::readPNG(paste0(base, ".png"))
    w <- ncol(img) / dpi
    h <- nrow(img) / dpi
    annotation_custom(
      grid::rasterGrob(img, interpolate = TRUE),
      xmin = x - hjust * w,
      xmax = x + (1 - hjust) * w,
      ymin = y - h / 2,
      ymax = y + h / 2
    )
  })
}

flow <- function(x, y, col = col_model, linewidth = 0.6) {
  annotate(
    "path",
    x = x,
    y = y,
    colour = col,
    linewidth = linewidth,
    linejoin = "mitre",
    arrow = arrow(length = unit(0.075, "inches"), type = "closed")
  )
}

# Rescale values to the plotting area of a small inset
rescale_to <- function(x, from, to) {
  to[1] + (x - from[1]) / diff(from) * diff(to)
}

# Bars of a small histogram, given their positions and proportions
inset_bars <- function(x, prop, from, to, y, width, col) {
  annotate(
    "rect",
    xmin = rescale_to(x - width / 2, from, to),
    xmax = rescale_to(x + width / 2, from, to),
    ymin = y[1],
    ymax = rescale_to(prop, c(0, max(prop)), y),
    fill = tint(col, 0.45),
    colour = col,
    linewidth = 0.2
  )
}
inset_axis <- function(to, y) {
  annotate(
    "segment",
    x = to[1],
    xend = to[2],
    y = y,
    yend = y,
    colour = "grey60",
    linewidth = 0.3
  )
}
inset_labels <- function(x, y, label) {
  annotate("text", x = x, y = y, label = label, size = pt(6), colour = "grey40")
}

# Insets of panel A: age groups and the sizes of locations of each setting type
pop_y <- c(6.96, 7.3)
age_prop <- age_groups / sum(age_groups)
age_to <- c(0.26, 1.18)
household_prop <- prop.table(table(factor(
  pmin(setting_sizes$household, 7),
  1:7
)))
household_to <- c(1.36, 2.22)
school_hist <- hist(
  pmin(setting_sizes$school, 1199),
  breaks = seq(0, 1200, 200),
  plot = FALSE
)
school_to <- c(2.52, 3.72)
workplace_hist <- hist(
  log10(setting_sizes$workplace),
  breaks = seq(-0.25, 4.25, 0.5),
  plot = FALSE
)
workplace_to <- c(4.04, 5.24)
leisure_hist <- hist(
  pmin(setting_sizes$leisure, 199),
  breaks = seq(0, 200, 20),
  plot = FALSE
)
leisure_to <- c(5.56, 6.76)
hist_bars <- function(h, to, col = col_population) {
  inset_bars(
    h$mids,
    h$counts / sum(h$counts),
    range(h$breaks),
    to,
    pop_y,
    diff(h$breaks)[1],
    col
  )
}

workplace <- filter(riskiness_settings, setting == "workplace")

# Insets of panel C: ventilation range of each setting type
inset_ach <- riskiness_settings |>
  mutate(
    label = str_to_title(setting),
    y = 5.61 -
      0.13 *
        (match(setting, c("household", "school", "workplace", "leisure")) - 1)
  )
ach_x <- function(ach) rescale_to(ach, c(0, 5), c(3.72, 4.74))

# Airborne concentration by ventilation rate, relative to no ventilation
inset_conc <- tibble(ach = seq(0, 5, 0.05)) |>
  mutate(conc = decay_rate_manuscript / (ach + decay_rate_manuscript))
conc_x <- function(ach) rescale_to(ach, c(0, 5), c(5.36, 6.74))
conc_y <- function(conc) rescale_to(conc, c(0, 1), c(5.17, 5.64))
inset_ends <- tibble(ach = c(workplace$ach_min, workplace$ach_max)) |>
  mutate(conc = decay_rate_manuscript / (ach + decay_rate_manuscript))

# Truncated lognormal riskiness distribution
bound <- sqrt(workplace$ratio)
inset_risk <- tibble(gamma = seq(1 / bound, bound, length.out = 200)) |>
  mutate(density = dlnorm(gamma, 0, workplace$sd))
risk_x <- function(gamma) rescale_to(gamma, c(0, 2.7), c(3.13, 4.68))
risk_y <- function(density) rescale_to(density, c(0, 1), c(4.07, 4.37))
inset_risk_area <- bind_rows(
  tibble(gamma = 1 / bound, density = 0),
  inset_risk,
  tibble(gamma = bound, density = 0)
)

# Positions of the terms of the force of infection
eq_y <- 3.18
eq_label_y <- 2.83
eq_x <- c(lambda = 0.9, beta = 1.98, gamma = 3.3, prop = 4.42, aqi = 6.42)

flowchart <- ggplot() +
  # ---- A. Synthetic population
  panel(0, 7, 6.53, 8.15, col_population, "A", "Synthetic population") +
  note(
    6.9,
    7.99,
    "Generated at the start of each simulation (example of 200,000 people shown)",
    hjust = 1,
    col = col_population
  ) +
  box(0.12, 2.3, 6.63, 7.82, col_population) +
  heading(1.21, 7.7, "Households and ages") +
  note(
    1.21,
    7.48,
    "Households sampled from a synthetic\npopulation of San Francisco",
    size = 6.5
  ) +
  inset_bars(1:3, age_prop, c(0.5, 3.5), age_to, pop_y, 0.7, col_population) +
  inset_axis(age_to, pop_y[1]) +
  inset_labels(rescale_to(1:3, c(0.5, 3.5), age_to), 6.88, names(age_groups)) +
  note(mean(age_to), 6.74, "Age group", size = 6, col = "grey40") +
  inset_bars(
    1:7,
    as.numeric(household_prop),
    c(0.5, 7.5),
    household_to,
    pop_y,
    0.8,
    col_population
  ) +
  inset_axis(household_to, pop_y[1]) +
  inset_labels(
    rescale_to(c(1, 3, 5, 7), c(0.5, 7.5), household_to),
    6.88,
    c("1", "3", "5", "7+")
  ) +
  note(mean(household_to), 6.74, "Household size", size = 6, col = "grey40") +
  box(2.42, 3.82, 6.63, 7.82, col_population) +
  heading(3.12, 7.7, "Schools") +
  note(
    3.12,
    7.48,
    "All children, and one adult\nstaff member per 20 children",
    size = 6.5
  ) +
  hist_bars(school_hist, school_to) +
  inset_axis(school_to, pop_y[1]) +
  inset_labels(
    rescale_to(c(0, 500, 1100), c(0, 1200), school_to),
    6.88,
    c("0", "500", "1,000+")
  ) +
  note(mean(school_to), 6.74, "School size", size = 6, col = "grey40") +
  box(3.94, 5.34, 6.63, 7.82, col_population) +
  heading(4.64, 7.7, "Workplaces") +
  note(
    4.64,
    7.48,
    "All other adults, who attend\nthe same workplace daily",
    size = 6.5
  ) +
  hist_bars(workplace_hist, workplace_to) +
  inset_axis(workplace_to, pop_y[1]) +
  inset_labels(
    rescale_to(c(0, 2, 4), range(workplace_hist$breaks), workplace_to),
    6.88,
    c("1", "100", "10,000")
  ) +
  note(
    mean(workplace_to),
    6.74,
    "Workplace size (log scale)",
    size = 6,
    col = "grey40"
  ) +
  box(5.46, 6.88, 6.63, 7.82, col_population) +
  heading(6.17, 7.7, "Leisure venues") +
  note(
    6.17,
    7.48,
    "Everyone, up to once a day\n(about 3 visits per week)",
    size = 6.5
  ) +
  hist_bars(leisure_hist, leisure_to) +
  inset_axis(leisure_to, pop_y[1]) +
  inset_labels(
    rescale_to(c(0, 100, 200), c(0, 200), leisure_to),
    6.88,
    c("0", "100", "200+")
  ) +
  note(mean(leisure_to), 6.74, "Venue size", size = 6, col = "grey40") +

  # ---- B. Epidemiological calibration
  panel(
    0.25,
    2.8,
    3.72,
    6.39,
    col_calibration,
    "B",
    "Epidemiological calibration"
  ) +
  note(
    0.35,
    6.04,
    "Sets the overall level of transmission\nin each setting type",
    hjust = 0,
    col = col_calibration
  ) +
  box(0.37, 2.68, 5.08, 5.86, col_calibration) +
  heading(1.525, 5.74, "Share of transmission by setting type") +
  note(
    0.47,
    5.58 - 0.125 * 0:3,
    c("Household", "School or workplace", "Leisure", "Community"),
    hjust = 0,
    size = 6.5
  ) +
  note(
    2.58,
    5.58 - 0.125 * 0:3,
    c("30%", "30%", "30%", "10%"),
    hjust = 1,
    size = 6.5
  ) +
  box(0.8, 2.68, 4.5, 4.96, col_calibration) +
  heading(1.74, 4.85, "Reproduction number") +
  note(
    0.88,
    c(4.71, 4.58),
    c("Influenza A/B archetype", "SARS-CoV-2 archetype"),
    hjust = 0,
    size = 6.5
  ) +
  math(
    2.6,
    c(4.71, 4.58),
    c("R_0 \\approx 1.5", "R_0 \\approx 2.5"),
    size = 6.5,
    hjust = 1
  ) +
  box(1.28, 2.68, 3.82, 4.36, col_calibration) +
  heading(1.98, 4.25, "Transmissibility") +
  math(
    1.98,
    4.1,
    "\\beta_s\\ \\textsf{for each setting type}",
    size = 7.5,
    col = col_calibration
  ) +
  note(
    1.98,
    3.93,
    "Set by the shares, then scaled\nto the reproduction number",
    size = 6,
    col = "grey40"
  ) +
  flow(c(1.98, 1.98), c(4.5, 4.38), col_calibration) +
  flow(c(0.58, 0.58, 1.26), c(5.08, 4.09, 4.09), col_calibration) +

  # ---- C. Indoor-air model
  panel(2.92, 7, 3.72, 6.39, col_indoor, "C", "Indoor-air model") +
  note(
    3.02,
    6.04,
    "Sets how much risk varies between locations of the same setting type\n(run once per setting type, before the simulation)",
    hjust = 0,
    col = col_indoor
  ) +
  box(3.04, 4.86, 4.9, 5.86, col_indoor) +
  heading(3.95, 5.77, "Ventilation range") +
  geom_segment(
    data = inset_ach,
    aes(x = ach_x(ach_min), xend = ach_x(ach_max), y = y, yend = y),
    colour = col_indoor,
    linewidth = 1.3
  ) +
  geom_text(
    data = inset_ach,
    aes(x = 3.1, y = y, label = label),
    hjust = 0,
    size = pt(6.5),
    colour = "grey25"
  ) +
  inset_axis(ach_x(c(0, 5)), 5.14) +
  inset_labels(ach_x(c(0, 5)), 5.07, c("0", "5")) +
  note(4.23, 4.98, "Air changes per hour (ACH)", size = 6, col = "grey40") +
  box(5.1, 6.88, 4.9, 5.86, col_indoor) +
  heading(5.99, 5.77, "Airborne concentration") +
  annotate(
    "path",
    x = conc_x(c(0, 0, 5)),
    y = conc_y(c(1, 0, 0)),
    colour = "grey60",
    linewidth = 0.3
  ) +
  geom_path(
    data = inset_conc,
    aes(x = conc_x(ach), y = conc_y(conc)),
    colour = col_indoor,
    linewidth = 0.6
  ) +
  geom_point(
    data = inset_ends,
    aes(x = conc_x(ach), y = conc_y(conc)),
    colour = col_indoor,
    size = 1.5
  ) +
  math(
    6.2,
    5.5,
    "C_{\\mathrm{ss}} = \\frac{\\pi}{\\nu(\\mathrm{ACH}+k_{\\mathrm D})}",
    size = 6.5
  ) +
  note(
    5.99,
    5.04,
    "ACH (points mark workplace range)",
    size = 6,
    col = "grey40"
  ) +
  flow(c(4.86, 5.08), c(5.38, 5.38), col_indoor) +
  box(5.1, 6.88, 3.82, 4.72, col_indoor) +
  heading(5.99, 4.62, "Range of infection risk") +
  math(5.99, 4.45, "P = 1-\\exp(-rBC_{\\mathrm{ss}}\\tau)", size = 7) +
  math(
    5.99,
    4.16,
    "R_s = \\frac{P\\ \\textsf{at lowest ACH}}{P\\ \\textsf{at highest ACH}}",
    size = 6.5
  ) +
  note(
    5.99,
    3.91,
    "From 2.5 (households) to 6.35 (workplaces)",
    size = 6,
    col = "grey40"
  ) +
  flow(c(5.99, 5.99), c(4.9, 4.74), col_indoor) +
  box(3.04, 4.86, 3.82, 4.72, col_indoor) +
  heading(3.95, 4.62, "Riskiness distribution") +
  math(
    3.95,
    4.48,
    "\\gamma_{j,s}\\ \\textsf{for each location}",
    size = 7.5,
    col = col_indoor
  ) +
  geom_polygon(
    data = inset_risk_area,
    aes(x = risk_x(gamma), y = risk_y(density)),
    fill = tint(col_indoor, 0.3)
  ) +
  geom_path(
    data = inset_risk,
    aes(x = risk_x(gamma), y = risk_y(density)),
    colour = col_indoor,
    linewidth = 0.6
  ) +
  inset_axis(risk_x(c(0, 2.7)), risk_y(0)) +
  annotate(
    "segment",
    x = risk_x(1),
    xend = risk_x(1),
    y = risk_y(0),
    yend = risk_y(0.95),
    colour = "grey40",
    linewidth = 0.3,
    linetype = "dashed"
  ) +
  inset_labels(risk_x(0:2), 4.01, 0:2) +
  note(
    3.95,
    3.9,
    "Truncated lognormal (workplaces shown)",
    size = 6,
    col = "grey40"
  ) +
  flow(c(5.1, 4.88), c(4.27, 4.27), col_indoor) +

  # ---- Force of infection
  annotate(
    "rect",
    xmin = 0.25,
    xmax = 6.99,
    ymin = 2.72,
    ymax = 3.54,
    fill = "white",
    colour = "grey30",
    linewidth = 0.5
  ) +
  math(eq_x["lambda"], eq_y, "\\lambda_{i,j,s}(t)", size = 13) +
  math(1.47, eq_y, "=", size = 13) +
  math(eq_x["beta"], eq_y, "\\beta_s", size = 13, col = col_calibration) +
  math(2.64, eq_y, "\\times", size = 13) +
  math(eq_x["gamma"], eq_y, "\\gamma_{j,s}", size = 13, col = col_indoor) +
  math(3.87, eq_y, "\\times", size = 13) +
  math(
    eq_x["prop"],
    eq_y,
    "\\frac{I_{j,s}(t)}{N_{j,s}}",
    size = 10.5,
    col = col_model
  ) +
  math(5.42, eq_y, "\\times", size = 13) +
  math(eq_x["aqi"], eq_y, "(1-E_{j,s})", size = 13, col = col_aqi) +
  note(eq_x["lambda"], eq_label_y, "Force of infection", size = 6.5) +
  note(
    eq_x["beta"],
    eq_label_y,
    "Setting type",
    size = 6.5,
    col = col_calibration
  ) +
  note(eq_x["gamma"], eq_label_y, "Location", size = 6.5, col = col_indoor) +
  note(
    eq_x["prop"],
    eq_label_y,
    "Proportion infectious",
    size = 6.5,
    col = col_model
  ) +
  note(
    eq_x["aqi"],
    eq_label_y,
    "AQI, if installed",
    size = 6.5,
    col = col_aqi
  ) +
  flow(c(eq_x["beta"], eq_x["beta"]), c(3.82, 3.56), col_calibration) +
  flow(c(eq_x["gamma"], eq_x["gamma"]), c(3.82, 3.56), col_indoor) +

  # ---- D. Individual-based simulation
  panel(
    0.25,
    4.98,
    1.12,
    2.54,
    col_model,
    "D",
    "Individual-based simulation",
    indent = 0.77
  ) +
  note(4.3, 2.38, "Repeated every 0.5 days", hjust = 1, col = col_model) +
  box(0.37, 1.43, 1.22, 2.18, col_model) +
  heading(0.9, 2.06, "Exposure") +
  note(0.9, 1.72, "Sum over locations\nvisited, plus\ncommunity", size = 6.5) +
  math(0.9, 1.38, "\\lambda_i(t)", size = 7.5) +
  box(1.63, 2.65, 1.22, 2.18, col_model) +
  heading(2.14, 2.06, "Infection") +
  note(2.14, 1.72, "Each susceptible\nperson, with\nprobability", size = 6.5) +
  math(2.14, 1.38, "1-\\exp(-\\lambda_i\\Delta t)", size = 7) +
  box(2.85, 3.77, 1.22, 2.18, col_model) +
  heading(3.31, 2.06, "Progression") +
  math(3.31, 1.77, "S \\to E \\to I \\to R", size = 7) +
  note(3.31, 1.44, "Immunity wanes in\nendemic scenarios", size = 6) +
  box(3.97, 4.86, 1.22, 2.18, col_model) +
  heading(4.415, 2.06, "Occupancy") +
  note(4.415, 1.66, "Count infectious\npeople in each\nlocation", size = 6.5) +
  flow(c(1.43, 1.61), c(1.7, 1.7)) +
  flow(c(2.65, 2.83), c(1.7, 1.7)) +
  flow(c(3.77, 3.95), c(1.7, 1.7)) +
  flow(c(eq_x["lambda"], eq_x["lambda"]), c(2.72, 2.2)) +
  flow(c(4.42, 4.42), c(2.18, 2.7)) +
  # Population to simulation
  flow(c(0.12, 0.12, 0.35), c(6.53, 1.7, 1.7), col_population) +

  # ---- E. Air quality interventions
  panel(5.1, 7, 1.12, 2.54, col_aqi, "E", "AQI scenarios") +
  box(5.22, 6.88, 1.22, 2.24, col_aqi) +
  heading(6.05, 2.14, "Efficacy") +
  note(6.05, 2.02, "20–100% lower force of infection", size = 6.5) +
  heading(6.05, 1.85, "Coverage") +
  note(
    6.05,
    1.68,
    "20–100% of school, workplace\nand leisure venue floor area",
    size = 6.5
  ) +
  heading(6.05, 1.47, "Allocation") +
  note(6.60, 1.33, "Random, or targeted to highest", hjust = 1, size = 6.3) +
  math(6.63, 1.33, "\\gamma_{j,s}", size = 7, col = col_indoor, hjust = 0) +
  flow(c(eq_x["aqi"], eq_x["aqi"]), c(2.24, 2.7), col_aqi) +

  # ---- F. Outcomes
  panel(0.25, 7, 0, 0.94, col_model, "F", "Outcomes") +
  note(
    6.9,
    0.8,
    "For each pathogen archetype, across 50 replicates of 50,000 people",
    hjust = 1,
    col = col_model
  ) +
  box(0.37, 3.56, 0.08, 0.66, col_model) +
  heading(1.965, 0.56, "Endemic scenarios (40 years, AQIs after year 20)") +
  note(
    1.965,
    0.39,
    "Annualized incidence, prevalence of active infection",
    size = 7
  ) +
  note(
    1.965,
    0.2,
    "Years 31–40, relative to years 11–20 (before AQIs)",
    size = 6,
    col = "grey40"
  ) +
  box(3.69, 6.88, 0.08, 0.66, col_model) +
  heading(5.285, 0.56, "Epidemic scenarios (4 years, AQIs from start)") +
  note(5.285, 0.39, "Final epidemic size, peak incidence", size = 7) +
  note(
    5.285,
    0.2,
    "Relative to simulations without AQIs",
    size = 6,
    col = "grey40"
  ) +
  flow(c(2.6, 2.6), c(1.12, 0.96)) +

  coord_fixed(xlim = c(0, width), ylim = c(0, height), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA))

ggsave(
  here::here("figures", "model_flowchart", "plot.png"),
  plot = flowchart,
  h = height,
  w = width,
  dpi = dpi
)
