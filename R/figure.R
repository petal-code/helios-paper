# Efficacy colours shared by Figures 2–4.
efficacy_colours <- list(
  sars_cov_2 = c("40%" = "#839BD8", "60%" = "#3B5FBA", "80%" = "#1D2F5D"),
  flu = c("40%" = "#DC6A8B", "60%" = "#C62F5A", "80%" = "#63172D")
)

# Shared typography for results figures at manuscript width.
theme_results <- function() {
  theme_minimal(base_size = 9) +
    theme(
      axis.title = element_text(size = 9),
      axis.text = element_text(size = 7),
      strip.text = element_text(size = 8),
      legend.title = element_text(size = 8),
      legend.text = element_text(size = 8),
      plot.tag = element_text(size = 11),
      legend.position = "bottom",
      legend.key.size = unit(10, "pt"),
      legend.box.spacing = unit(3, "pt"),
      plot.margin = margin(2, 2, 2, 2, unit = "pt")
    )
}
