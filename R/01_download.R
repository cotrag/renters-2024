# 01_download.R
# Zillow county series, ACS county tenure and income, and a check that the
# CES files are in place.

source(here::here("R", "00_setup.R"))

# Zillow ---------------------------------------------------------------------
# Public research CSVs. If a URL has moved, get the current one from
# https://www.zillow.com/research/data/ (Home Values: ZHVI All Homes,
# Smoothed, Seasonally Adjusted, County; Rentals: ZORI, County).
zillow_urls <- c(
  zhvi = "https://files.zillowstatic.com/research/public_csvs/zhvi/County_zhvi_uc_sfrcondo_tier_0.33_0.67_sm_sa_month.csv",
  zori = "https://files.zillowstatic.com/research/public_csvs/zori/County_zori_uc_sfrcondomfr_sm_month.csv"
)

for (nm in names(zillow_urls)) {
  dest <- file.path(dir_raw, "zillow", paste0(nm, "_county.csv"))
  if (!file.exists(dest)) {
    message("Downloading ", nm)
    tryCatch(
      download.file(zillow_urls[[nm]], dest, mode = "wb"),
      error = function(e) message("  Failed: ", conditionMessage(e),
                                  "\n  Download it by hand to ", dest)
    )
  }
}

# ACS: households by tenure and householder age (B25007), and median household
# income (B19013), by county. Householder age is the closest ACS match to CES
# respondent age; the post's technical notes should say so.
acs_path     <- file.path(dir_raw, "acs_county.rds")
acs_age_path <- file.path(dir_raw, "acs_county_age.rds")
if (!file.exists(acs_path) || !file.exists(acs_age_path)) {
  b25007 <- c(
    own_15_24 = "B25007_003", own_25_34 = "B25007_004", own_35_44 = "B25007_005",
    own_45_54 = "B25007_006", own_55_59 = "B25007_007", own_60_64 = "B25007_008",
    own_65_74 = "B25007_009", own_75_84 = "B25007_010", own_85p   = "B25007_011",
    rent_15_24 = "B25007_013", rent_25_34 = "B25007_014", rent_35_44 = "B25007_015",
    rent_45_54 = "B25007_016", rent_55_59 = "B25007_017", rent_60_64 = "B25007_018",
    rent_65_74 = "B25007_019", rent_75_84 = "B25007_020", rent_85p   = "B25007_021"
  )
  acs_long <- get_acs(
    geography = "county",
    variables = c(b25007, med_inc = "B19013_001"),
    year = acs_year, survey = "acs5"
  )

  acs_age <- acs_long |>
    filter(variable != "med_inc") |>
    separate(variable, into = c("ten", "age_lo", "age_hi"), sep = "_",
             fill = "right", extra = "drop") |>
    mutate(
      tenure  = if_else(ten == "own", "Owner", "Renter"),
      age_lo  = as.integer(str_remove(age_lo, "p")),
      age_grp = case_when(age_lo < 35 ~ "18-34", age_lo < 55 ~ "35-54",
                          age_lo < 65 ~ "55-64", TRUE ~ "65+")
    ) |>
    group_by(county_fips = GEOID, tenure, age_grp) |>
    summarise(households = sum(estimate), .groups = "drop")

  acs <- acs_age |>
    group_by(county_fips, tenure) |>
    summarise(households = sum(households), .groups = "drop") |>
    pivot_wider(names_from = tenure, values_from = households) |>
    transmute(county_fips, hh_owner = Owner, hh_renter = Renter,
              hh_total = Owner + Renter) |>
    left_join(acs_long |> filter(variable == "med_inc") |>
                select(county_fips = GEOID, county_name = NAME, med_inc = estimate),
              by = "county_fips")

  saveRDS(acs, acs_path)
  saveRDS(acs_age, acs_age_path)
}

# ACS rents: median gross rent (B25064) and median gross rent as a percent of
# household income (B25071), by county. These cover all renters, including
# sitting tenants; Zillow's index covers asking rents on new listings. The
# one-year files (main) cover larger counties. The five-year files cover every
# county but average 2015-2019 and 2020-2024.
acs_rent_path <- file.path(dir_raw, "acs_county_rent.rds")
if (!file.exists(acs_rent_path)) {
  acs_rent <- crossing(year = years_rent, survey = c("acs1", "acs5")) |>
    pmap_dfr(function(year, survey) {
      get_acs(geography = "county",
              variables = c(rent = "B25064_001", rent_share = "B25071_001"),
              year = year, survey = survey) |>
        transmute(county_fips = GEOID, year = year, survey = survey, variable, estimate)
    })
  saveRDS(acs_rent, acs_rent_path)
}

# CES check ------------------------------------------------------------------
for (y in names(ces_vars)) {
  f <- file.path(dir_raw, ces_vars[[y]]$file)
  if (file.exists(f)) message("Found CES ", y, ": ", f)
  else message("Missing CES ", y, ": expected ", f)
}
