# 06_party_check.R
# Does the renter shift hold within party, and where did it come from?
#
# Party ID is not added to the MRP model in 04. CES asks party ID in the same
# survey as vote choice, so in 2024 it partly reflects the shift we are
# measuring (some 2020 Democrats who moved right now call themselves
# independents or Republicans). The ACS also has no party counts to
# poststratify to. This script runs two checks instead.
#
# 1. Within-party comparison: a weighted linear probability model of Democratic
#    vote with tenure x year, adding party x year and age x year. If the
#    renter-by-2024 term stays negative with party held fixed, renters moved
#    more than owners who share their party label.
# 2. Where the shift came from (2024 only): recalled 2020 vote by tenure.
#    Defection among 2020 Biden and Trump voters, and the vote of people who
#    did not vote in 2020. Recall is imperfect; treat this as descriptive.

source(here::here("R", "00_setup.R"))
for (p in c("sandwich", "lmtest")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}

ces      <- readRDS(file.path(dir_derived, "ces_analysis.rds"))
counties <- readRDS(file.path(dir_derived, "counties.rds"))

dat <- ces |>
  inner_join(counties |> select(county_fips, cost_group), by = "county_fips") |>
  filter(!is.na(weight), !is.na(pid)) |>
  mutate(
    tenure  = factor(tenure, levels = c("Owner", "Renter")),
    age_grp = factor(age_grp, levels = age_labels),
    pid     = factor(pid, levels = c("Democrat", "Independent or other", "Republican")),
    year_f  = factor(year)
  )

# 1. Within-party comparison --------------------------------------------------
specs <- list(
  "Tenure only"          = vote_dem ~ tenure * year_f + factor(state_fips),
  "Plus age"             = vote_dem ~ tenure * year_f + age_grp * year_f + factor(state_fips),
  "Plus age and party"   = vote_dem ~ tenure * year_f + age_grp * year_f + pid * year_f +
                             factor(state_fips)
)

term <- paste0("tenureRenter:year_f", years[2])

renter_shift <- imap_dfr(specs, function(f, nm) {
  m  <- lm(f, data = dat, weights = weight)
  vc <- sandwich::vcovCL(m, cluster = ~ state_fips)
  ct <- lmtest::coeftest(m, vcov. = vc)
  tibble(
    spec     = nm,
    estimate = ct[term, "Estimate"],
    se       = ct[term, "Std. Error"],
    lo       = estimate - 1.645 * se,
    hi       = estimate + 1.645 * se
  )
})
print(renter_shift)
write_csv(renter_shift, file.path(dir_tab, "party_check_renter_shift.csv"))
# Read: estimate is the extra change in Democratic vote probability for renters
# relative to owners, 2020 to 2024, in proportion units (-0.03 = 3 points).
# Intervals are 90%, clustered by state.

# Same comparison within each party, descriptive weighted shares.
within_party <- dat |>
  group_by(pid, tenure, year) |>
  summarise(dem_share = weighted.mean(vote_dem, weight), n = n(), .groups = "drop") |>
  pivot_wider(names_from = year, values_from = c(dem_share, n)) |>
  mutate(shift = .data[[paste0("dem_share_", years[2])]] -
                 .data[[paste0("dem_share_", years[1])]])
print(within_party)
write_csv(within_party, file.path(dir_tab, "party_check_within_party.csv"))

# Party ID composition by tenure: did renters' party ID itself move?
pid_mix <- ces |>
  filter(!is.na(weight), !is.na(pid), !is.na(tenure)) |>
  count(year, tenure, pid, wt = weight) |>
  group_by(year, tenure) |>
  mutate(share = n / sum(n)) |>
  ungroup() |>
  select(-n)
print(pid_mix)
write_csv(pid_mix, file.path(dir_tab, "party_check_pid_mix.csv"))

# 2. Recalled 2020 vote, 2024 respondents --------------------------------------
recall <- ces |>
  filter(year == years[2], !is.na(weight), !is.na(recall20)) |>
  group_by(tenure, recall20) |>
  summarise(
    voters_share = sum(weight),
    dem_2024     = weighted.mean(vote_dem, weight),
    n            = n(),
    .groups = "drop_last"
  ) |>
  mutate(voters_share = voters_share / sum(voters_share)) |>
  ungroup() |>
  arrange(tenure, desc(voters_share))
print(recall)
write_csv(recall, file.path(dir_tab, "party_check_recalled_vote.csv"))
# Read: within each tenure, voters_share is the share of 2024 two-party voters
# in each 2020 category, and dem_2024 is their 2024 Democratic share. Compare
# renters and owners on (a) Biden-voter retention, (b) Trump-voter retention,
# and (c) how 2020 non-voters split.
