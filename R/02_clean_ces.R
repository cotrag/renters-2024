# 02_clean_ces.R
# One respondent-level file for 2020 and 2024: two-party presidential vote,
# tenure (owner or renter), county, state, and weight.

source(here::here("R", "00_setup.R"))

read_ces_year <- function(y) {
  v <- ces_vars[[as.character(y)]]
  f <- file.path(dir_raw, v$file)
  if (!file.exists(f)) stop("CES ", y, " file not found: ", f)

  cols <- unlist(v[c("weight", "county", "state", "ownhome", "pres_vote", "turnout",
                     "birthyr", "pid3", "recall20")])
  cols <- cols[!is.na(cols)]

  # Read only the columns needed; check names first so errors are readable.
  if (grepl("\\.dta$", f)) {
    nm <- names(haven::read_dta(f, n_max = 0))
  } else {
    nm <- names(readr::read_csv(f, n_max = 0, show_col_types = FALSE))
  }
  absent <- setdiff(cols, nm)
  if (length(absent) > 0) {
    stop("CES ", y, " is missing: ", paste(absent, collapse = ", "),
         ". Fix the names in ces_vars in 00_setup.R.")
  }

  raw <- if (grepl("\\.dta$", f)) {
    haven::read_dta(f, col_select = all_of(cols)) |> haven::zap_labels()
  } else {
    readr::read_csv(f, col_select = all_of(cols), show_col_types = FALSE)
  }

  # col_select with a named vector already renames the columns on read
  # (commonpostweight -> weight, and so on), so no rename step is needed.
  raw |>
    transmute(
      year        = y,
      weight      = as.numeric(weight),
      county_fips = str_pad(as.character(as.integer(county)), 5, pad = "0"),
      state_fips  = str_pad(as.character(as.integer(state)), 2, pad = "0"),
      tenure      = case_when(ownhome == 1 ~ "Owner",
                              ownhome == 2 ~ "Renter",
                              TRUE ~ NA_character_),
      vote_dem    = case_when(pres_vote == v$dem_code ~ 1L,
                              pres_vote == v$rep_code ~ 0L,
                              TRUE ~ NA_integer_),
      voted       = as.integer(!is.na(turnout) & turnout %in% v$voted_codes),
      age         = y - as.integer(birthyr),
      age_grp     = as.character(cut(age, age_breaks, labels = age_labels)),
      pid         = case_when(pid3 == 1 ~ "Democrat",
                              pid3 == 2 ~ "Republican",
                              pid3 %in% 3:5 ~ "Independent or other",
                              TRUE ~ NA_character_),
      recall20    = if ("recall20" %in% names(raw)) {
                      case_when(recall20 == 1 ~ "Biden",
                                recall20 == 2 ~ "Trump",
                                recall20 %in% 3:5 ~ "Other",
                                recall20 == 6 ~ "Did not vote",
                                TRUE ~ NA_character_)
                    } else NA_character_
    )
}

ces <- map_dfr(years, read_ces_year)

# Data quality report --------------------------------------------------------
qc <- ces |>
  group_by(year) |>
  summarise(
    respondents      = n(),
    pct_tenure_known = mean(!is.na(tenure)),
    pct_two_party    = mean(!is.na(vote_dem)),
    pct_county_known = mean(!is.na(county_fips)),
    counties         = n_distinct(county_fips),
    .groups = "drop"
  )
print(qc)
write_csv(qc, file.path(dir_tab, "ces_quality_check.csv"))

# Weighted two-party Democratic share by tenure, as a sanity check against
# published CES toplines.
ces |>
  filter(!is.na(tenure), !is.na(vote_dem)) |>
  group_by(year, tenure) |>
  summarise(dem_share = weighted.mean(vote_dem, weight, na.rm = TRUE),
            n = n(), .groups = "drop") |>
  print()

# Turnout file: everyone with known tenure and county, voters or not.
turnout <- ces |>
  filter(!is.na(tenure), !is.na(county_fips), !is.na(age_grp))
turnout |>
  filter(!is.na(weight)) |>
  group_by(year, tenure) |>
  summarise(validated_turnout = weighted.mean(voted, weight, na.rm = TRUE),
            .groups = "drop") |>
  print()
saveRDS(turnout, file.path(dir_derived, "ces_turnout.rds"))

analysis <- ces |>
  filter(!is.na(tenure), !is.na(vote_dem), !is.na(county_fips), !is.na(age_grp))

saveRDS(analysis, file.path(dir_derived, "ces_analysis.rds"))
message("Saved ", nrow(analysis), " respondents with tenure, vote, and county.")
