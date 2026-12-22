# 04_model.R
# Multilevel logistic model of two-party presidential vote, then
# poststratification to county-by-tenure-by-age household counts.
#
# include_age = TRUE (main): adds age group and age-by-year terms, so the
# renter estimates are net of renters being younger. Set FALSE to reproduce the
# earlier specification; its tables are saved with the suffix "_noage".
include_age <- TRUE

# use_weights = TRUE (main): CES post-election weights enter the likelihood.
# Without them the model reproduces the raw sample, which is several points too
# Democratic. Set FALSE for the unweighted fit; its tables are saved with the
# suffix "_unweighted".
use_weights <- TRUE

source(here::here("R", "00_setup.R"))

ces      <- readRDS(file.path(dir_derived, "ces_analysis.rds"))
counties <- readRDS(file.path(dir_derived, "counties.rds"))
ps_frame <- readRDS(file.path(dir_derived, "ps_frame.rds"))

dat <- ces |>
  inner_join(counties |> select(county_fips, cost_group, log_med_inc_z),
             by = "county_fips") |>
  mutate(
    tenure  = factor(tenure, levels = c("Owner", "Renter")),
    age_grp = factor(age_grp, levels = age_labels),
    year_f  = factor(year)
  )
sfx <- paste0(if (include_age) "" else "_noage",
              if (use_weights) "" else "_unweighted")

# Scale weights within year to sum to Kish's effective sample size,
# sum(w)^2 / sum(w^2). Point estimates depend on relative weights; this scaling
# keeps the standard errors from treating weighted data as a full-size sample.
if (use_weights) {
  dat <- dat |>
    filter(!is.na(weight), weight > 0) |>
    group_by(year) |>
    mutate(model_wt = weight * sum(weight) / sum(weight^2)) |>
    ungroup()
  dat |> group_by(year) |>
    summarise(n = n(), n_eff = sum(model_wt), .groups = "drop") |> print()
} else {
  dat <- mutate(dat, model_wt = 1)
}

# Sample size check: thin cells are the reason for the multilevel model, and
# readers will ask about them.
cell_n <- dat |> count(year, cost_group, tenure)
print(cell_n)
write_csv(cell_n, file.path(dir_tab, "sample_sizes.csv"))
message("Median respondents per county: ",
        median(count(dat, year, county_fips)$n))

# Model ----------------------------------------------------------------------
# Fixed effects: tenure x cost group x year, plus county income.
# Random effects: state intercept and tenure slope; county intercept.
# Survey weights enter as a pseudo-likelihood (see use_weights above). The
# "non-integer #successes" warning is expected.
#
# R's binomial family rounds weights to whole numbers when it computes the
# log-likelihood, which sets most scaled survey weights to zero and badly biases
# a weighted glmer. For 0/1 outcomes the deviance equals -2 x log-likelihood, so
# returning it from aic() avoids the rounding. The new family name makes lme4 use
# this function in place of its compiled binomial. With all weights equal to 1
# the fit matches family = binomial.
binomial_wt <- binomial(link = "logit")
binomial_wt$family <- "binomial_wt"
binomial_wt$aic <- function(y, n, mu, wt, dev) dev

f_model <- if (include_age) {
  vote_dem ~ tenure * cost_group * year_f + age_grp * year_f + log_med_inc_z +
    (1 + tenure | state_fips) + (1 | county_fips)
} else {
  vote_dem ~ tenure * cost_group * year_f + log_med_inc_z +
    (1 + tenure | state_fips) + (1 | county_fips)
}
fit <- glmer(
  f_model,
  data = dat, family = binomial_wt, weights = model_wt,
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)
saveRDS(fit, file.path(dir_models, paste0("glmer_fit", sfx, ".rds")))
print(summary(fit))

# Turnout weights -------------------------------------------------------------
# Renters vote at lower rates than owners, so household counts overstate their
# share of the electorate. Weight each county-by-tenure cell by households
# times validated turnout for its year, cost group, and tenure. Cells hold
# thousands of respondents, so a weighted mean is stable enough for a first
# pass; a turnout model by county would be the refinement.
turnout <- readRDS(file.path(dir_derived, "ces_turnout.rds")) |>
  inner_join(counties |> select(county_fips, cost_group), by = "county_fips") |>
  filter(!is.na(weight))

turnout_rates <- turnout |>
  group_by(year, cost_group, tenure, age_grp) |>
  summarise(turnout = weighted.mean(voted, weight), n = n(), .groups = "drop")
print(turnout_rates)
write_csv(turnout_rates, file.path(dir_tab, "turnout_rates.csv"))

# Poststratification ---------------------------------------------------------
newdata <- crossing(ps_frame, year = years) |>
  left_join(turnout_rates |> select(year, cost_group, tenure, age_grp, turnout),
            by = c("year", "cost_group", "tenure", "age_grp")) |>
  mutate(
    voters  = households * turnout,
    age_grp = factor(age_grp, levels = age_labels),
    tenure  = factor(tenure, levels = levels(dat$tenure)),
    year_f = factor(year, levels = levels(dat$year_f))
  )

# allow.new.levels: counties with no respondents get the state-level estimate.
newdata$p_dem <- predict(fit, newdata = newdata, type = "response",
                         allow.new.levels = TRUE)

# Weighting choice: "voters" (main) or "households" (robustness check).
poststrat <- function(nd, w = "voters", by = c("year", "cost_group", "tenure")) {
  nd |>
    group_by(across(all_of(by))) |>
    summarise(dem_share = weighted.mean(p_dem, .data[[w]]),
              weight_total = sum(.data[[w]]), .groups = "drop")
}

# Uncertainty: simulate from the approximate posterior of the model.
# Fixed effects are drawn from their sampling distribution; state and county
# effects from their conditional distributions (lme4 condVar). This is quicker
# than bootMer, which would refit the model on every draw. Counties and states
# with no respondents get a random effect of zero (the national estimate).
sim_pred <- function(fit, nd) {
  # nobars() moved from lme4 to reformulas; use reformulas when installed.
  nobars <- if (requireNamespace("reformulas", quietly = TRUE)) reformulas::nobars else lme4::nobars
  ff   <- nobars(formula(fit))[-2]
  X    <- model.matrix(ff, nd)[, names(fixef(fit)), drop = FALSE]
  beta <- MASS::mvrnorm(1, fixef(fit), as.matrix(vcov(fit)))
  eta  <- as.vector(X %*% beta)

  re <- ranef(fit, condVar = TRUE)
  # lme4 names this attribute "condVar" in recent versions, "postVar" before.
  cv <- function(x) if (!is.null(attr(x, "condVar"))) attr(x, "condVar") else attr(x, "postVar")

  # State: intercept and renter slope, drawn jointly.
  st    <- re$state_fips
  st_pv <- cv(st)
  st_draw <- t(vapply(seq_len(nrow(st)), function(i) {
    MASS::mvrnorm(1, unlist(st[i, ]), st_pv[, , i])
  }, numeric(ncol(st))))
  rownames(st_draw) <- rownames(st)
  idx <- match(nd$state_fips, rownames(st_draw))
  st_int   <- ifelse(is.na(idx), 0, st_draw[idx, 1])
  st_slope <- ifelse(is.na(idx), 0, st_draw[idx, 2])

  # County: intercept.
  co    <- re$county_fips
  co_pv <- cv(co)[1, 1, ]
  co_draw <- rnorm(nrow(co), co[, 1], sqrt(co_pv))
  idx_c <- match(nd$county_fips, rownames(co))
  co_int <- ifelse(is.na(idx_c), 0, co_draw[idx_c])

  plogis(eta + st_int + st_slope * (nd$tenure == "Renter") + co_int)
}

# 200 draws is enough for a blog chart; raise it for the final version.
set.seed(20261217)
n_boot <- 200
draws <- map(seq_len(n_boot), function(b) sim_pred(fit, newdata))

# Summaries from the draws ---------------------------------------------------
# Every quantity below is computed within each draw, then summarized, so the
# intervals on differences account for the correlation between their parts.
summarise_draws <- function(w, by) {
  point <- poststrat(newdata, w, by)
  sims <- map_dfr(seq_along(draws), function(b) {
    newdata |> mutate(p_dem = draws[[b]]) |> poststrat(w, by) |> mutate(draw = b)
  })
  list(point = point, sims = sims)
}

shift_wide <- function(df, by) {
  df |>
    select(all_of(c(by, "draw")[c(by, "draw") %in% names(df)]), year, dem_share) |>
    pivot_wider(names_from = year, values_from = dem_share, names_prefix = "y") |>
    mutate(shift = .data[[paste0("y", years[2])]] - .data[[paste0("y", years[1])]])
}

interval <- function(x) tibble(lo = quantile(x, 0.05), hi = quantile(x, 0.95))

run_weighting <- function(w) {
  by_grp <- c("year", "cost_group", "tenure")
  s <- summarise_draws(w, by_grp)

  # Levels by year, cost group, tenure.
  est <- s$point |>
    left_join(s$sims |> group_by(year, cost_group, tenure) |>
                summarise(interval(dem_share), .groups = "drop"),
              by = by_grp)

  # Shift 2020 to 2024 by cost group and tenure.
  shift_pt  <- shift_wide(s$point, c("cost_group", "tenure"))
  shift_sim <- shift_wide(s$sims,  c("cost_group", "tenure"))
  shift <- shift_pt |>
    select(cost_group, tenure, shift) |>
    left_join(shift_sim |> group_by(cost_group, tenure) |>
                summarise(interval(shift), .groups = "drop"),
              by = c("cost_group", "tenure")) |>
    rename(shift_lo = lo, shift_hi = hi)

  # Renter shift minus owner shift, by cost group. Negative = renters moved
  # further toward Republicans than owners did.
  gap_of <- function(df, extra = character()) {
    df |>
      select(all_of(c("cost_group", extra)), tenure, shift) |>
      pivot_wider(names_from = tenure, values_from = shift) |>
      mutate(gap = Renter - Owner)
  }
  gap <- gap_of(shift_pt) |>
    select(cost_group, renter_shift = Renter, owner_shift = Owner, gap) |>
    left_join(gap_of(shift_sim, "draw") |> group_by(cost_group) |>
                summarise(interval(gap), .groups = "drop"),
              by = "cost_group") |>
    rename(gap_lo = lo, gap_hi = hi)

  # National: all counties pooled, by tenure, plus the renter-owner gap.
  s_nat <- summarise_draws(w, c("year", "tenure"))
  nat_pt  <- shift_wide(s_nat$point, "tenure")
  nat_sim <- shift_wide(s_nat$sims,  "tenure")
  national <- bind_rows(
    nat_pt |> select(tenure, shift) |>
      left_join(nat_sim |> group_by(tenure) |> summarise(interval(shift), .groups = "drop"),
                by = "tenure") |>
      mutate(tenure = as.character(tenure)),
    nat_sim |> select(draw, tenure, shift) |>
      pivot_wider(names_from = tenure, values_from = shift) |>
      summarise(interval(Renter - Owner)) |>
      mutate(tenure = "Renter minus owner",
             shift = with(pivot_wider(select(nat_pt, tenure, shift),
                                      names_from = tenure, values_from = shift),
                          Renter - Owner))
  )

  list(est = est, shift = shift, gap = gap, national = national)
}

res_voters <- run_weighting("voters")
res_hh     <- run_weighting("households")

print(res_voters$gap)
print(res_voters$national)

# Main results (turnout-weighted). File names match what 05 reads.
write_csv(res_voters$est,      file.path(dir_tab, paste0("poststrat_estimates", sfx, ".csv")))
write_csv(res_voters$shift,    file.path(dir_tab, paste0("poststrat_shift", sfx, ".csv")))
write_csv(res_voters$gap,      file.path(dir_tab, paste0("poststrat_gap", sfx, ".csv")))
write_csv(res_voters$national, file.path(dir_tab, paste0("poststrat_national", sfx, ".csv")))

# Robustness: household weights, as in the first run.
write_csv(res_hh$shift,    file.path(dir_tab, paste0("robust_households_shift", sfx, ".csv")))
write_csv(res_hh$gap,      file.path(dir_tab, paste0("robust_households_gap", sfx, ".csv")))
write_csv(res_hh$national, file.path(dir_tab, paste0("robust_households_national", sfx, ".csv")))
