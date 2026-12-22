# 00_setup.R
# Packages, paths, and settings shared by every script.

pkgs <- c(
  "tidyverse", "haven", "janitor", "here", "readr",
  "tidycensus", "lme4", "broom.mixed", "scales", "ggtext",
  "sysfonts", "showtext"
)
missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing) > 0) install.packages(missing)
invisible(lapply(pkgs, library, character.only = TRUE))

# Paths ----------------------------------------------------------------------
dir_raw     <- here("data", "raw")
dir_derived <- here("data", "derived")
dir_fig     <- here("output", "figures")
dir_tab     <- here("output", "tables")
dir_models  <- here("output", "models")
for (d in c(dir_raw, file.path(dir_raw, "zillow"),
            dir_derived, dir_fig, dir_tab, dir_models)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Settings -------------------------------------------------------------------
years          <- c(2020, 2024)
base_period    <- 2019:2019   # ZHVI baseline year(s), averaged
end_period     <- 2024:2024   # ZHVI end year(s), averaged
acs_year       <- 2022        # ACS 5-year vintage for tenure counts and income
years_rent     <- c(2019, 2024)  # ACS vintages for rent growth
n_cost_groups  <- 3
cost_labels    <- c("Slowest growth", "Middle", "Fastest growth")
age_labels     <- c("18-34", "35-54", "55-64", "65+")
age_breaks     <- c(-Inf, 34, 54, 64, Inf)

# CES variable names ---------------------------------------------------------
# Checked against the files in data/raw on 2026-12-17: all names exist.
# Vote codes: 2020 CC20_410 1 = Biden, 2 = Trump; 2024 CC24_410 1 = Harris,
# 2 = Trump (CCES24_Common_post.docx). ownhome: 1 own, 2 rent, 3 other.
# 2024 countyfips drops leading zeros; 02 pads it to five digits.
# Validated turnout follows the CES guides' first definition: respondents with
# no voter-file match count as non-voters.
ces_vars <- list(
  `2020` = list(
    file      = "ces_20/CES20_Common_OUTPUT_vv.csv",
    weight    = "commonpostweight",  # post-election weight
    county    = "countyfips",
    state     = "inputstate",
    ownhome   = "ownhome",           # 1 own, 2 rent, 3 other
    pres_vote = "CC20_410",          # 1 Biden, 2 Trump, others third party / no vote
    dem_code  = 1,
    rep_code  = 2,
    turnout   = "CL_2020gvm",        # validated vote method; missing = no record
    voted_codes = 1:5,
    birthyr   = "birthyr",
    pid3      = "pid3",              # 1 Dem, 2 Rep, 3 Ind, 4 other, 5 not sure
    recall20  = NA                   # 2020 file has no recalled 2020 vote
  ),
  `2024` = list(
    file      = "ces_24/CCES24_Common_OUTPUT_vv_topost_final.csv",
    weight    = "commonpostweight",
    county    = "countyfips",
    state     = "inputstate",
    ownhome   = "ownhome",
    pres_vote = "CC24_410",          # 1 Harris, 2 Trump
    dem_code  = 1,
    rep_code  = 2,
    turnout   = "TS_g2024",          # 1-6 voted (by method), 7 did not; missing = no record
    voted_codes = 1:6,
    birthyr   = "birthyr",
    pid3      = "pid3",
    recall20  = "presvote20post"     # 1 Biden, 2 Trump, 3-5 other, 6 did not vote
  )
)

# Census API key: run once in the console, not in this file.
# tidycensus::census_api_key("YOUR_KEY", install = TRUE)

# Chart theme ----------------------------------------------------------------
# Site theme (ET Book on cream, palette from cotrag.github.io). This is a copy of
# the shared blog theme, so the repository runs on its own.
theme_site_path <- here("R", "theme_site.R")
source(theme_site_path)

theme_post <- function(base_size = 14) theme_site(base_size = base_size)

# Renters and owners use ochre and dark gray so they do not read as Democratic
# blue and Republican red. Renters are the focus series.
col_tenure <- c(Renter = site_colors[["ochre"]], Owner = site_colors[["muted"]])
