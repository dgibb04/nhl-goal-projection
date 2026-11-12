# =============================================================================
# 01_get_standings.R
# Download final regular-season NHL standings (2021-22 to 2024-25) from the
# public NHL API and assign each team to a tier by points percentage.
#
# Output: data/raw/standings.csv
#   Committed to Git so the analysis can be reproduced without internet access.
#
# Seasons are labelled by their starting year (2024 = 2024-25), matching MoneyPuck.
# Only standings from BEFORE each target season are needed (see 02_build_dataset.R),
# so 2025-26 is not required as a predictor; it is downloaded anyway for reference.
# =============================================================================

library(dplyr)
library(purrr)
library(readr)
library(jsonlite)

seasons_needed <- c(20212022, 20222023, 20232024, 20242025, 20252026)

# --- 1. Find the last day of each regular season ------------------------------
season_info <- fromJSON("https://api-web.nhle.com/v1/standings-season")$seasons |>
  filter(id %in% seasons_needed)

# --- 2. Pull the standings as of that final day -------------------------------
get_final_standings <- function(season_id, end_date) {
  s <- fromJSON(paste0("https://api-web.nhle.com/v1/standings/", end_date))$standings
  tibble(
    season = as.integer(substr(season_id, 1, 4)),
    team   = s$teamAbbrev$default,
    gp     = s$gamesPlayed,
    points = s$points,
    pt_pct = s$pointPctg
  )
}

standings <- map2_dfr(season_info$id, season_info$standingsEnd, get_final_standings)

# --- 3. Tiers: top 11 / middle 11 / bottom 10 by points percentage ------------
standings <- standings |>
  group_by(season) |>
  mutate(
    league_rank = rank(-pt_pct, ties.method = "first"),
    tier = cut(league_rank, breaks = c(0, 11, 22, 32),
               labels = c("Top", "Middle", "Bottom"))
  ) |>
  ungroup() |>
  # Arizona relocated to Utah for 2024-25; treat them as the same franchise
  mutate(team = recode(team, ARI = "UTA"))

# --- 4. Sanity checks -----------------------------------------------------------
stopifnot(
  all(count(standings, season)$n == 32),   # 32 teams every season
  all(standings$gp == 82)                  # complete seasons only
)

write_csv(standings, "data/raw/standings.csv")
message("Saved data/raw/standings.csv (", nrow(standings), " rows)")
