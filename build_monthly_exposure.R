# =============================================================================
# Build a state-by-month abortion-ban exposure panel (Jan 2017 - Dec 2025)
# from the "Spells" sheet of state_abortion_law_exposure_2017_2026.xlsx
#
# Output: one row per state (50 + DC) per month = 51 x 108 = 5,508 rows,
# keyed by state FIPS, year, month so it merges directly with BRFSS
# (_STATE, IYEAR, IMONTH).
# =============================================================================

library(readxl)
library(dplyr)
library(tidyr)

# ---- 1. Settings --------------------------------------------------------------
setwd("/Users/zhouhui/Desktop/PhD/2026-2027 fall/GHP 525/Group project")
xlsx_path   <- "state_abortion_law_exposure_2017_2026.xlsx"  # <- edit path
panel_start <- as.Date("2017-01-01")
panel_end   <- as.Date("2025-12-31")
out_csv     <- "abortion_exposure_state_month_2017_2025.csv"
out_rds     <- "abortion_exposure_state_month_2017_2025.rds"

# ---- 2. Read and clean the Spells sheet ---------------------------------------
raw <- read_excel(xlsx_path, sheet = "Spells")

# Locate columns by name pattern (robust to added/reordered columns)
pick <- function(pattern) {
  hit <- grep(pattern, names(raw), value = TRUE)
  if (length(hit) != 1) stop("Expected exactly one column matching: ", pattern)
  hit
}
to_date <- function(x) {
  if (inherits(x, c("POSIXct", "Date"))) return(as.Date(x))
  as.Date(as.character(x))           # fallback if dates were typed as text
}

spells <- raw |>
  transmute(
    state_name    = .data[[pick("^State$")]],
    state_abbr    = .data[[pick("^Abbr$")]],
    start         = to_date(.data[[pick("^Start date")]]),
    legal_level   = as.integer(.data[[pick("^legal_level")]]),
    review_status = if ("Done?" %in% names(raw)) .data[["Done?"]] else NA_character_
  ) |>
  filter(!is.na(state_abbr), !is.na(start)) |>
  arrange(state_abbr, start) |>
  group_by(state_abbr) |>
  # Recompute end dates from the next spell's start, so the script does not
  # depend on Excel formula results being cached in the file
  mutate(end = lead(start) - 1,
         end = if_else(is.na(end), as.Date("2099-12-31"), end)) |>
  ungroup()

# ---- 3. Validation checks -----------------------------------------------------
stopifnot(
  "Expected 51 jurisdictions (50 states + DC)" = n_distinct(spells$state_abbr) == 51,
  "Levels must be integers 0-4" = all(spells$legal_level %in% 0:4),
  "Duplicate start dates within a state" =
    !any(duplicated(spells[c("state_abbr", "start")]))
)
first_starts <- spells |> group_by(state_abbr) |> summarise(first = min(start))
if (any(first_starts$first > panel_start)) {
  stop("These states have no spell covering ", panel_start, ": ",
       paste(first_starts$state_abbr[first_starts$first > panel_start], collapse = ", "))
}
pending <- spells |> filter(!is.na(review_status), toupper(review_status) != "YES")
if (nrow(pending) > 0) {
  warning("Spells not marked 'YES' in the Done? column (included as-is):\n",
          paste0("  ", pending$state_abbr, " ", pending$start, " (", pending$review_status, ")",
                 collapse = "\n"))
}

# ---- 4. Expand to a daily state series -----------------------------------------
# Daily resolution lets the monthly measures count mid-month changes exactly.
daily <- spells |>
  mutate(s = pmax(start, panel_start), e = pmin(end, panel_end)) |>
  filter(s <= e) |>
  rowwise() |>
  mutate(date = list(seq(s, e, by = "day"))) |>
  ungroup() |>
  select(state_abbr, state_name, date, legal_level) |>
  unnest(date) |>
  mutate(year  = as.integer(format(date, "%Y")),
         month = as.integer(format(date, "%m")),
         day   = as.integer(format(date, "%d")))

stopifnot("Each state-day must appear exactly once" =
            !any(duplicated(daily[c("state_abbr", "date")])))

# ---- 5. Collapse to state-month ------------------------------------------------
# Ban levels: 0 = no ban before viability; 1 = 18-22 wk; 2 = 12-15 wk;
#             3 = ~6 wk; 4 = total/near-total ban
cat_labels <- c("None or >=18 wk", "12-15 wk ban", "~6 wk ban", "Total ban")

monthly <- daily |>
  group_by(state_abbr, state_name, year, month) |>
  summarise(
    days_in_month     = n(),
    legal_level_mid   = legal_level[day == 15],   # level on the 15th
    legal_level_eom   = last(legal_level),        # level on the last day
    legal_level_max   = max(legal_level),         # most restrictive level on any day
    days_no_ban       = sum(legal_level == 0),
    days_ban_18_22wk  = sum(legal_level == 1),
    days_ban_12_15wk  = sum(legal_level == 2),
    days_ban_6wk      = sum(legal_level == 3),
    days_total_ban    = sum(legal_level == 4),
    ban_mean          = mean(legal_level),        # day-weighted mean level
    .groups = "drop"
  ) |>
  mutate(
    ban_cat_mid    = factor(pmax(legal_level_mid - 1L, 0L), levels = 0:3, labels = cat_labels),
    total_ban_mid  = as.integer(legal_level_mid == 4),
    ban_ge6wk_mid  = as.integer(legal_level_mid >= 3),
    ban_ge12wk_mid = as.integer(legal_level_mid >= 2),
    post_dobbs     = as.integer(as.Date(sprintf("%d-%02d-15", year, month)) >= as.Date("2022-06-24")),
    ym             = as.Date(sprintf("%d-%02d-01", year, month)),
    period         = (year - 2017L) * 12L + month   # 1 = Jan 2017 ... 108 = Dec 2025
  )

# ---- 6. State FIPS codes (BRFSS _STATE) ----------------------------------------
fips <- data.frame(
  state_abbr = c("AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL",
                 "IN","IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE",
                 "NV","NH","NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD",
                 "TN","TX","UT","VT","VA","WA","WV","WI","WY"),
  state_fips = c(1,2,4,5,6,8,9,10,11,12,13,15,16,17,18,19,20,21,22,23,24,25,26,27,28,
                 29,30,31,32,33,34,35,36,37,38,39,40,41,42,44,45,46,47,48,49,50,51,53,
                 54,55,56)
)

exposure <- monthly |>
  left_join(fips, by = "state_abbr") |>
  relocate(state_fips, state_abbr, state_name, year, month, ym, period, days_in_month,
           legal_level_mid, legal_level_eom, legal_level_max,
           days_no_ban, days_ban_18_22wk, days_ban_12_15wk, days_ban_6wk, days_total_ban,
           ban_mean) |>
  arrange(state_fips, year, month)

exposure <- exposure |>
  mutate(
    ban3_mid = cut(legal_level_mid, breaks = c(-Inf, 1, 3, 4),
                   labels = c("No early ban", "Gestational ban", "Total ban")),
    days_no_early_ban = days_no_ban + days_ban_18_22wk,
    days_gestational  = days_ban_12_15wk + days_ban_6wk
    # days_total_ban is unchanged
  ) |>
  mutate(
    banned    = as.integer(legal_level_mid == 4),          # total/near-total ban
    limited   = as.integer(legal_level_mid %in% c(2, 3)),  # 6-15 week ban
    protected = as.integer(legal_level_mid %in% c(0, 1))   # no ban before ~18 weeks
    )

# Check: every state-month falls in exactly one category
stopifnot(all(exposure$banned + exposure$limited + exposure$protected == 1))

# ---- 7. Final checks and export ------------------------------------------------
n_months <- length(seq(panel_start, panel_end, by = "month"))
stopifnot(
  "Panel is not 51 states x all months" = nrow(exposure) == 51 * n_months,
  "Missing FIPS" = !any(is.na(exposure$state_fips)),
  "Missing mid-month level" = !any(is.na(exposure$legal_level_mid)),
  "Ban-day counts do not sum to days in month" =
    with(exposure, all(days_no_ban + days_ban_18_22wk + days_ban_12_15wk +
                       days_ban_6wk + days_total_ban == days_in_month))
)

write.csv(exposure, out_csv, row.names = FALSE)
saveRDS(exposure, out_rds)   # keeps factor levels and Date classes

message("Wrote ", nrow(exposure), " rows (", n_distinct(exposure$state_abbr),
        " states x ", n_months, " months) to ", out_csv)


# =============================================================================
# Plot: abortion ban level by state and month, Jan 2017 - Dec 2025
# Input: abortion_exposure_state_month_2017_2025.csv (from build_monthly_exposure.R)
# =============================================================================

library(dplyr)
library(ggplot2)

exposure <- read.csv("abortion_exposure_state_month_2017_2025.csv") |>   # <- edit path
  mutate(ym = as.Date(ym))

# Choose what to colour by: "level5" (original 0-4 levels) or "ban3"
# (protected / limited / banned)
fill_by <- "ban3"

level_labels <- c("0" = "No ban before viability",
                  "1" = "18-22 week ban",
                  "2" = "12-15 week ban",
                  "3" = "~6 week ban",
                  "4" = "Total ban")
level_colours <- c("No ban before viability" = "#f7f7f7",
                   "18-22 week ban"          = "#fdd49e",
                   "12-15 week ban"          = "#fc8d59",
                   "~6 week ban"             = "#d7301f",
                   "Total ban"               = "#7f0000")

ban3_colours <- c("Protected" = "#f7f7f7",
                  "Limited"   = "#fc8d59",
                  "Banned"    = "#7f0000")

plot_df <- exposure |>
  mutate(
    level5 = factor(level_labels[as.character(legal_level_mid)], levels = level_labels),
    ban3   = factor(case_when(legal_level_mid == 4 ~ "Banned",
                              legal_level_mid %in% 2:3 ~ "Limited",
                              TRUE ~ "Protected"),
                    levels = c("Protected", "Limited", "Banned")),
    fill_var = if (fill_by == "level5") level5 else ban3
  )

# Order states: most restrictive at the top. Sort by level in Dec 2025, then by
# total months under a total ban, then months under any ban stricter than 18 wk,
# then alphabetically.
state_order <- plot_df |>
  group_by(state_abbr) |>
  summarise(final_level  = legal_level_mid[ym == max(ym)],
            months_total = sum(legal_level_mid == 4),
            months_ge2   = sum(legal_level_mid >= 2),
            .groups = "drop") |>
  arrange(final_level, months_total, months_ge2, desc(state_abbr)) |>
  pull(state_abbr)

plot_df <- plot_df |> mutate(state_abbr = factor(state_abbr, levels = state_order))

p <- ggplot(plot_df, aes(x = ym, y = state_abbr, fill = fill_var)) +
  geom_tile(width = 31, height = 0.9) +
  geom_vline(xintercept = as.Date("2022-06-24"), linetype = "dashed", linewidth = 0.4) +
  annotate("text", x = as.Date("2022-06-24"), y = length(state_order) + 1.2,
           label = "Dobbs (June 24, 2022)", hjust = 1.05, size = 3) +
  scale_fill_manual(values = if (fill_by == "level5") level_colours else ban3_colours,
                    name = NULL, drop = FALSE) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(title = "Abortion ban level by state, January 2017 - December 2025",
       subtitle = "Ban level in force on the 15th of each month",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 10) +
  theme(panel.grid = element_blank(),
        axis.text.y = element_text(size = 7),
        legend.position = "bottom",
        legend.key = element_rect(colour = "grey70", linewidth = 0.2),
        plot.title.position = "plot",
        plot.margin = margin(15, 10, 5, 5))

print(p)
ggsave("ban_level_timeline_ban3.png", p, width = 9, height = 10, dpi = 300, bg = "white")
