# 07_affordability_check.R
# Two descriptive checks quoted in the post. Weighted CES shares, not MRP.
#
# 1. Renter shift by county home price growth, growth in asking rents (Zillow),
#    growth in rents paid (ACS), home price relative to income, and rent as a
#    share of income. If rising local costs drove the shift, it should be
#    largest in the "High" growth groups.
# 2. How much of the 2024 renter vote reflects switching by 2020 voters and how
#    much reflects people who did not vote in 2020 (recalled vote).

source(here::here("R", "00_setup.R"))

ces      <- readRDS(file.path(dir_derived, "ces_analysis.rds")) |> filter(!is.na(weight))
counties <- readRDS(file.path(dir_derived, "counties.rds"))

zhvi <- read_csv(file.path(dir_raw, "zillow", "zhvi_county.csv"), show_col_types = FALSE)
price <- tibble(
  county_fips = paste0(str_pad(zhvi$StateCodeFIPS, 2, pad = "0"),
                       str_pad(zhvi$MunicipalCodeFIPS, 3, pad = "0")),
  price_end = rowMeans(select(zhvi, matches("^2024-")), na.rm = TRUE)
)

# Household-weighted terciles; counties with missing x stay missing.
tercile <- function(x, w) {
  o  <- order(x, na.last = NA)
  cw <- cumsum(w[o]) / sum(w[o])
  q  <- sapply(1:2 / 3, function(p) x[o][which(cw >= p)[1]])
  cut(x, c(-Inf, q, Inf), labels = c("Low", "Middle", "High"))
}

# ACS: growth in median gross rent, and 2024 rent as a share of income.
acs_rent <- readRDS(file.path(dir_raw, "acs_county_rent.rds")) |>
  pivot_wider(names_from = c(variable, survey, year), values_from = estimate) |>
  transmute(
    county_fips,
    rent_paid_change     = rent_acs1_2024 / rent_acs1_2019 - 1,
    rent_paid_change_5yr = rent_acs5_2024 / rent_acs5_2019 - 1,
    rent_share_2024      = rent_share_acs1_2024
  )

counties <- counties |>
  left_join(price, by = "county_fips") |>
  left_join(acs_rent, by = "county_fips") |>
  mutate(
    home_growth     = tercile(zhvi_pct_change, hh_total),
    rent_growth     = tercile(zori_pct_change, hh_renter),
    rent_paid_growth     = tercile(rent_paid_change, hh_renter),
    rent_paid_growth_5yr = tercile(rent_paid_change_5yr, hh_renter),
    rent_share           = tercile(rent_share_2024, hh_renter),
    price_to_income = tercile(price_end / med_inc, hh_total)
  )

message(sprintf("One-year ACS rents cover counties with %.0f%% of renter households.",
                100 * sum(counties$hh_renter[!is.na(counties$rent_paid_growth)]) /
                  sum(counties$hh_renter)))
message(sprintf("Zillow rent data cover counties with %.0f%% of renter households.",
                100 * sum(counties$hh_renter[!is.na(counties$rent_growth)]) /
                  sum(counties$hh_renter)))

renters <- ces |>
  filter(tenure == "Renter") |>
  inner_join(counties |> select(county_fips, home_growth, rent_growth, rent_paid_growth,
                                 rent_paid_growth_5yr, rent_share, price_to_income),
             by = "county_fips") |>
  mutate(year_f = factor(year))

# Estimate and 90% interval for one term, clustered by county.
term_ci <- function(m, term) {
  v  <- sandwich::vcovCL(m, cluster = ~ county_fips)
  b  <- unname(coef(m)[term])
  se <- sqrt(v[term, term])
  tibble(shift = b, lo = b - 1.645 * se, hi = b + 1.645 * se)
}

shifts <- map_dfr(c("home_growth", "rent_growth", "rent_paid_growth",
                    "rent_paid_growth_5yr", "rent_share", "price_to_income"), function(g) {
  x <- renters |> filter(!is.na(.data[[g]])) |> mutate(grp = .data[[g]])
  by_group <- map_dfr(levels(x$grp), function(k) {
    s <- filter(x, grp == k)
    term_ci(lm(vote_dem ~ year_f, s, weights = weight), "year_f2024") |>
      mutate(group = k, n = nrow(s))
  })
  ends <- x |> filter(grp != "Middle") |> mutate(high = grp == "High")
  diff <- term_ci(lm(vote_dem ~ year_f * high, ends, weights = weight),
                  "year_f2024:highTRUE") |>
    mutate(group = "High minus low", n = nrow(ends))
  bind_rows(by_group, diff) |> mutate(measure = g, .before = 1)
})
print(shifts)
write_csv(shifts, file.path(dir_tab, "affordability_renter_shift.csv"))

# Recalled 2020 vote ----------------------------------------------------------
recall <- ces |> filter(year == 2024, !is.na(recall20))
decomp <- recall |>
  group_by(tenure) |>
  summarise(
    recalled_2020_share = {
      k <- recall20 %in% c("Biden", "Trump")
      weighted.mean(recall20[k] == "Biden", weight[k])
    },
    same_people_2024 = {
      k <- recall20 %in% c("Biden", "Trump")
      weighted.mean(vote_dem[k], weight[k])
    },
    all_2020_voters_2024 = weighted.mean(vote_dem[recall20 != "Did not vote"],
                                         weight[recall20 != "Did not vote"]),
    everyone_2024 = weighted.mean(vote_dem, weight),
    .groups = "drop"
  )
print(decomp)
write_csv(decomp, file.path(dir_tab, "affordability_recall_decomposition.csv"))

# Renter-minus-owner shift among validated voters, same specification as
# "Plus age" in 06.
dat <- ces |> mutate(year_f = factor(year)) |>
  inner_join(counties |> select(county_fips), by = "county_fips")
f_age <- vote_dem ~ tenure * year_f + age_grp * year_f + factor(state_fips)
validated <- bind_rows(
  term_ci(lm(f_age, dat, weights = weight), "tenureRenter:year_f2024") |>
    mutate(sample = "All self-reported voters"),
  term_ci(lm(f_age, filter(dat, voted == 1), weights = weight), "tenureRenter:year_f2024") |>
    mutate(sample = "Validated voters")
)
print(validated)
write_csv(validated, file.path(dir_tab, "affordability_validated_voters.csv"))

# Do race and education explain the high-minus-low home price difference? -----
# These columns are not in ces_analysis.rds, so read them from the raw files.
read_demog <- function(y) {
  v <- ces_vars[[as.character(y)]]
  read_csv(file.path(dir_raw, v$file), show_col_types = FALSE,
           col_select = all_of(c(v$weight, v$county, v$ownhome, v$pres_vote,
                                 v$birthyr, "race", "educ"))) |>
    transmute(
      year_f = factor(y, levels = years),
      weight = .data[[v$weight]],
      county_fips = str_pad(as.character(as.integer(.data[[v$county]])), 5, pad = "0"),
      renter = .data[[v$ownhome]] == 2,
      vote_dem = case_when(.data[[v$pres_vote]] == v$dem_code ~ 1,
                           .data[[v$pres_vote]] == v$rep_code ~ 0),
      age_grp = cut(y - birthyr, age_breaks, labels = age_labels),
      race = case_when(race == 1 ~ "White", race == 2 ~ "Black",
                       race == 3 ~ "Hispanic", TRUE ~ "Other"),
      college = educ >= 5
    )
}
demog <- map_dfr(years, read_demog) |>
  filter(renter, !is.na(weight), !is.na(vote_dem)) |>
  inner_join(counties |> select(county_fips, home_growth), by = "county_fips") |>
  filter(home_growth != "Middle") |>
  mutate(high = home_growth == "High")
composition <- bind_rows(
  term_ci(lm(vote_dem ~ year_f * high, demog, weights = weight),
          "year_f2024:highTRUE") |> mutate(spec = "No controls"),
  term_ci(lm(vote_dem ~ year_f * high + (age_grp + race + college) * year_f, demog,
             weights = weight), "year_f2024:highTRUE") |>
    mutate(spec = "Age, race, and education by year")
)
print(composition)
write_csv(composition, file.path(dir_tab, "affordability_composition.csv"))
