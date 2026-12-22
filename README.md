# Renters, homeowners, and home prices in the 2020 and 2024 vote

Code for the blog post ["Renters moved right in 2024, but not where home prices rose most"](https://cotrag.github.io/posts/2026/12/renters-2024/). It asks two questions. Did renters shift away from Democrats more than homeowners did between 2020 and 2024? Was the shift larger in counties where home prices rose fastest?

The design is descriptive. It does not identify the effect of housing tenure or home prices on vote choice.

## Findings

| | Democratic share, 2020 | Democratic share, 2024 | Shift | 90% interval |
| --- | --- | --- | --- | --- |
| Renters | 66.0% | 59.4% | -6.6 points | -8.5 to -4.9 |
| Owners | 45.9% | 45.0% | -0.9 points | -2.0 to +0.3 |

Renters moved further toward Trump than owners did in counties with slow and middling home price growth. The two groups moved by similar amounts where prices grew fastest.

![Renter shift minus owner shift, by county home price growth](output/figures/fig3_gap.png)

## Data

All inputs are public. Raw data are not stored in this repository.

| Source | What it gives | How to get it |
| --- | --- | --- |
| [Cooperative Election Study](https://tischcollege.tufts.edu/research-faculty/research-centers/cooperative-election-study), 2020 and 2024 | Presidential vote, homeownership, county, demographics, weights, validated turnout | Download by hand from Harvard Dataverse |
| [Zillow](https://www.zillow.com/research/data/) ZHVI and ZORI, by county | Typical home value and asking rent | `R/01_download.R` |
| American Community Survey (ACS) five-year tables B25007 and B19013, 2018-2022 | Households by tenure and age, and median income | `R/01_download.R` |
| ACS tables B25064 and B25071, 2019 and 2024 | Median gross rent, and rent as a share of income | `R/01_download.R` |

## Running the code

1. Save the CES files to these paths:
   - `data/raw/ces_20/CES20_Common_OUTPUT_vv.csv`
   - `data/raw/ces_24/CCES24_Common_OUTPUT_vv_topost_final.csv`
2. Install a free [Census API key](https://api.census.gov/data/key_signup.html) once, from the R console: `tidycensus::census_api_key("YOUR_KEY", install = TRUE)`
3. Open `housing_post.Rproj` and run `source("run_all.R")`. Missing packages are installed automatically.

| Script | Purpose |
| --- | --- |
| `R/00_setup.R` | Packages, paths, and settings |
| `R/01_download.R` | Zillow and ACS downloads, CES file check |
| `R/02_clean_ces.R` | One respondent-level file for both years |
| `R/03_county_costs.R` | County home price growth groups and the poststratification frame |
| `R/04_model.R` | Multilevel model and poststratified estimates |
| `R/05_figures.R` | Charts |
| `R/06_party_check.R` | Shifts within party, and recalled 2020 vote |
| `R/07_affordability_check.R` | Shifts by other cost measures, 2020 voters compared with new voters, and race and education controls |
| `R/theme_site.R` | Chart theme |

Results are saved to `output/tables/` and `output/figures/`.

## Method

- **Home price growth.** Percent change in county ZHVI from the 2019 average to the 2024 average. Counties are split into three groups with roughly equal numbers of households.
- **Model.** Logistic regression of two-party presidential vote on tenure, growth group, and year, with all interactions, plus age group by year and county median income. It includes random intercepts for state and county and a random renter slope by state. It is fit with `lme4::glmer`, using CES post-election weights scaled to the effective sample size.
- **Poststratification.** Predictions for each county by tenure by age cell are weighted by ACS household counts times CES validated turnout.
- **Uncertainty.** 90% intervals come from 200 simulated draws of the fixed and random effects. They omit uncertainty in the ACS counts and turnout rates.

## Robustness

- **Survey weights.** The weights affect the results. Without them, renters also outpace owners in the fastest-growth counties, by 3.9 points (`poststrat_gap_unweighted.csv`). Set `use_weights <- FALSE` in `R/04_model.R` to reproduce this.
- **Turnout.** Weighting by households alone gives similar results (`robust_households_*.csv`).
- **Rent growth.** The post covers home prices only. Results by rent growth depend on the data source: one-year ACS rents show a pattern similar to home prices, and five-year ACS rents show none (`affordability_renter_shift.csv`).
