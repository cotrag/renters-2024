# 03_county_costs.R
# County housing-cost growth (2019 to 2024) from Zillow, grouped into
# household-weighted terciles, joined to ACS tenure counts and income.

source(here::here("R", "00_setup.R"))

read_zillow <- function(path, value_name) {
  read_csv(path, show_col_types = FALSE) |>
    mutate(county_fips = paste0(str_pad(StateCodeFIPS, 2, pad = "0"),
                                str_pad(MunicipalCodeFIPS, 3, pad = "0"))) |>
    select(county_fips, matches("^\\d{4}-\\d{2}-\\d{2}$")) |>
    pivot_longer(-county_fips, names_to = "date", values_to = value_name) |>
    mutate(year = as.integer(substr(date, 1, 4)))
}

period_change <- function(df, value_name) {
  df |>
    group_by(county_fips) |>
    summarise(
      base = mean(.data[[value_name]][year %in% base_period], na.rm = TRUE),
      end  = mean(.data[[value_name]][year %in% end_period],  na.rm = TRUE),
      .groups = "drop"
    ) |>
    filter(is.finite(base), is.finite(end), base > 0) |>
    mutate(pct_change = end / base - 1) |>
    select(county_fips, pct_change) |>
    rename_with(~ paste0(value_name, "_", .x), pct_change)
}

zhvi <- read_zillow(file.path(dir_raw, "zillow", "zhvi_county.csv"), "zhvi") |>
  period_change("zhvi")

zori_path <- file.path(dir_raw, "zillow", "zori_county.csv")
zori <- if (file.exists(zori_path)) {
  read_zillow(zori_path, "zori") |> period_change("zori")
} else {
  tibble(county_fips = character(), zori_pct_change = numeric())
}

acs <- readRDS(file.path(dir_raw, "acs_county.rds"))

# Household-weighted quantiles, so each group holds about a third of households.
wtd_quantile <- function(x, w, probs) {
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  sapply(probs, function(p) x[which(cw >= p)[1]])
}

counties <- acs |>
  inner_join(zhvi, by = "county_fips") |>
  left_join(zori, by = "county_fips")

cuts <- wtd_quantile(counties$zhvi_pct_change, counties$hh_total,
                     seq(0, 1, length.out = n_cost_groups + 1)[-c(1, n_cost_groups + 1)])

counties <- counties |>
  mutate(
    cost_group = cut(zhvi_pct_change, breaks = c(-Inf, cuts, Inf),
                     labels = cost_labels, right = TRUE),
    state_fips = substr(county_fips, 1, 2),
    log_med_inc_z = as.numeric(scale(log(med_inc)))
  )

# Coverage report: households in counties Zillow covers.
coverage <- sum(counties$hh_total) / sum(acs$hh_total)
message(sprintf("Zillow ZHVI covers counties with %.1f%% of US households.",
                100 * coverage))

group_summary <- counties |>
  group_by(cost_group) |>
  summarise(
    counties          = n(),
    households_m      = sum(hh_total) / 1e6,
    renter_share      = sum(hh_renter) / sum(hh_total),
    min_growth        = min(zhvi_pct_change),
    median_growth     = median(zhvi_pct_change),
    max_growth        = max(zhvi_pct_change),
    .groups = "drop"
  )
print(group_summary)
write_csv(group_summary, file.path(dir_tab, "cost_group_summary.csv"))

# Poststratification frame: one row per county by tenure by householder age.
acs_age <- readRDS(file.path(dir_raw, "acs_county_age.rds"))

ps_frame <- counties |>
  select(county_fips, state_fips, cost_group, log_med_inc_z) |>
  inner_join(acs_age, by = "county_fips") |>
  filter(!is.na(cost_group), !is.na(log_med_inc_z), households > 0)

saveRDS(counties, file.path(dir_derived, "counties.rds"))
saveRDS(ps_frame, file.path(dir_derived, "ps_frame.rds"))

nrow(counties)

# Ten lowest and ten highest counties by home value growth, for checking.
dir_clean <- here("data", "clean")
dir.create(dir_clean, recursive = TRUE, showWarnings = FALSE)

outliers <- bind_rows(
  slice_min(counties, zhvi_pct_change, n = 10) |> mutate(tail = "lowest"),
  slice_max(counties, zhvi_pct_change, n = 10) |> mutate(tail = "highest")
)
saveRDS(outliers, file.path(dir_clean, "outliers.rds"))
