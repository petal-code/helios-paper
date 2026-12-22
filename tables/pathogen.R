table_data <- data.frame(
  "Parameter" = c(
    "Approximate basic reproduction number (${R}_{0}$)",
    "Mean latent period (days)",
    "Mean infectious period (days)",
    "Mean duration of immunity (days)"
  ),
  "SARS-CoV-2" = c(
    "2.5",
    "3.5",
    "5.5",
    "365"
  ),
  "Influenza A/B" = c(
    "1.5",
    "2.5",
    "3.5",
    "365"
  ),
  "Source(s)" = c(
    "[@liu2020the; @biggerstaff2014estimates]",
    "Supported by [@tuite2010estimated; @zhao2021estimating; @li2020substantial; @xin2022estimating]",
    "Supported by [@tuite2010estimated; @cauchemez2004a; @carrat2008time; @suess2012comparison; @hakki2022onset; @wu2023duration; @killingley2022safety]",
    "Model assumption; see [@ranjeva2019agespecific; @wraith2022homotypic; @cohen2021asymptomatic; @bobrovitz2023protective]"
  ),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

table <- gt::gt(table_data) |>
  gt::cols_align(align = "left", columns = everything()) |>
  gt::cols_align(align = "center", columns = c(2, 3))

saveRDS(table, here::here("tables", "pathogen.rds"))
