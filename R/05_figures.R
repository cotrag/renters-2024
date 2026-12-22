# 05_figures.R
# Two charts for the post. Titles state the finding; edit them once the
# numbers are in.

source(here::here("R", "00_setup.R"))

est   <- read_csv(file.path(dir_tab, "poststrat_estimates.csv"), show_col_types = FALSE)
shift <- read_csv(file.path(dir_tab, "poststrat_shift.csv"),     show_col_types = FALSE)
gap   <- read_csv(file.path(dir_tab, "poststrat_gap.csv"),       show_col_types = FALSE) |>
  mutate(cost_group = factor(cost_group, levels = cost_labels))

est <- est |>
  mutate(cost_group = factor(cost_group, levels = cost_labels),
         tenure = factor(tenure, levels = c("Renter", "Owner")))
shift <- shift |>
  mutate(cost_group = factor(cost_group, levels = cost_labels),
         tenure = factor(tenure, levels = c("Renter", "Owner")))

caption_txt <- str_wrap(paste0(
  "Estimated Democratic share of the two-party Presidential vote. ",
  "Multilevel model of Cooperative Election Study respondents, poststratified to ",
  "ACS county households by tenure and weighted by CES validated turnout. ",
  "County groups are household-weighted thirds of Zillow home value growth, ",
  min(base_period), " to ", max(end_period), ". Analysis: Connor Tragesser."
), width = 105)

# Chart 1: 2020 to 2024 arrows by tenure and cost group --------------------
arrows <- est |>
  select(year, cost_group, tenure, dem_share) |>
  pivot_wider(names_from = year, values_from = dem_share, names_prefix = "y") |>
  rename(start = !!paste0("y", years[1]), end = !!paste0("y", years[2])) |>
  mutate(y = as.numeric(cost_group) + if_else(tenure == "Renter", 0.15, -0.15))

p1 <- ggplot(arrows) +
  geom_vline(xintercept = 0.5, color = site_colors[["rule"]], linewidth = 0.6) +
  geom_segment(aes(x = start, xend = end, y = y, yend = y, color = tenure),
               linewidth = 1.1, show.legend = FALSE,
               arrow = arrow(length = unit(0.18, "cm"), type = "closed")) +
  geom_point(aes(x = start, y = y, color = tenure), size = 2.4) +
  scale_y_continuous(breaks = seq_along(cost_labels), labels = cost_labels) +
  scale_x_continuous(labels = label_percent(accuracy = 1)) +
  scale_color_manual(values = col_tenure) +
  labs(
    title    = "Renters moved most outside the fastest-growing counties",
    subtitle = paste0("Democratic two-party vote share, ", years[1], " (dot) to ",
                      years[2], " (arrow), by county housing-cost growth"),
    x = NULL, y = NULL, caption = caption_txt
  ) +
  theme_post() +
  theme(panel.grid.major.y = element_blank())

save_site(p1, file.path(dir_fig, "fig1_shift_arrows.png"), width = 7, height = 4.5)

# Chart 2: size of the shift with 90% intervals ----------------------------
p2 <- ggplot(shift, aes(x = shift, y = cost_group, color = tenure)) +
  geom_vline(xintercept = 0, color = site_colors[["muted"]], linewidth = 0.4) +
  geom_pointrange(aes(xmin = shift_lo, xmax = shift_hi),
                  position = position_dodge(width = 0.45), size = 0.5) +
  scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""),
                                                 round(100 * x, 1), " pts")) +
  scale_color_manual(values = col_tenure) +
  labs(
    title    = "The owner-renter gap shrank most in counties with slow price growth",
    subtitle = paste0("Change in Democratic two-party share, ", years[1], " to ",
                      years[2], ", with 90% intervals"),
    x = NULL, y = NULL, caption = caption_txt
  ) +
  theme_post()

save_site(p2, file.path(dir_fig, "fig2_shift_intervals.png"), width = 7, height = 4.2)

# Chart 3: renter shift minus owner shift, by cost group --------------------
pts <- function(x) paste0(ifelse(x > 0, "+", ""), round(100 * x, 1), " pts")

p3 <- ggplot(gap, aes(x = gap, y = cost_group)) +
  geom_vline(xintercept = 0, color = site_colors[["muted"]], linewidth = 0.4) +
  geom_pointrange(aes(xmin = gap_lo, xmax = gap_hi),
                  color = col_tenure[["Renter"]], size = 0.6) +
  geom_text(aes(label = pts(gap)), nudge_y = 0.25, size = pts_to_mm(11),
            family = "et-book", color = site_colors[["ink"]]) +
  scale_x_continuous(labels = pts) +
  labs(
    title    = "Renters outpaced owners except where home prices grew fastest",
    subtitle = paste0("Renter shift minus owner shift in Democratic two-party share, ",
                      years[1], " to ", years[2], ", with 90% intervals"),
    x = NULL, y = NULL, caption = caption_txt
  ) +
  theme_post()

save_site(p3, file.path(dir_fig, "fig3_gap.png"), width = 7, height = 3.8)

message("Saved figures to ", dir_fig)
