# run_all.R
# Runs the full pipeline in order. Each script also runs on its own.

scripts <- c(
  "00_setup.R",
  "01_download.R",
  "02_clean_ces.R",
  "03_county_costs.R",
  "04_model.R",
  "05_figures.R",
  "06_party_check.R",
  "07_affordability_check.R"
)

for (s in scripts) {
  message("\n==== ", s, " ====")
  source(here::here("R", s), echo = FALSE)
}
