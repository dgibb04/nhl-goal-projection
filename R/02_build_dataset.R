# =============================================================================
# 02_build_dataset.R
# Assemble the raw MoneyPuck data into one row per player per target season,
# with three lag seasons of stats joined.
#
# Output: data/processed/model_data_wide.csv
#   This wide dataset preserves all "all"-situation columns as season totals
#   plus situation-specific ice time. Feature selection and pooling happen
#   in 03_select_features.R.
#
# LEAKAGE RULE: from the target season we use ONLY the response (gs_gp), the
# team (for team tier / changed_team) and games played (for the sample filter).
# Every other predictor comes from seasons t-1, t-2, t-3.
#
# Data: MoneyPuck.com (https://moneypuck.com/data.htm) and the NHL API.
# =============================================================================

library(dplyr)
library(purrr)
library(readr)
library(tidyr)

target_seasons <- c(2024, 2025)   # 2024 = 2024-25, 2025 = 2025-26
min_gp_target  <- 40              # games required in the target season
min_gp_lag     <- 20              # games required in each of the 3 lag seasons

# -----------------------------------------------------------------------------
# 1. Read every MoneyPuck skater file
# -----------------------------------------------------------------------------
skater_files <- list.files("data/raw", pattern = "^skaters.*\\.csv$", full.names = TRUE)
skaters_raw  <- map_dfr(skater_files, read_csv, show_col_types = FALSE)

stopifnot(all(2021:2025 %in% skaters_raw$season))

# Arizona relocated to Utah; treat as the same franchise
skaters_raw <- skaters_raw |>
  mutate(team = recode(team, ARI = "UTA"))

# -----------------------------------------------------------------------------
# 2. Extract "all" situation totals + situation-specific ice time
# -----------------------------------------------------------------------------
season_stats <- skaters_raw |>
  filter(situation == "all") |>
  select(playerId, season, name, team, position, gp = games_played,
         everything(), -situation)

# Situation-specific ice time for deployment shares
toi_wide <- skaters_raw |>
  select(playerId, season, situation, icetime) |>
  pivot_wider(names_from = situation, values_from = icetime,
              names_prefix = "toi_") |>
  select(playerId, season, toi_5on4, toi_4on5)

season_stats <- season_stats |>
  left_join(toi_wide, by = c("playerId", "season"))

# Traded players appear once per season, listed under their LAST team.
stopifnot(!any(duplicated(season_stats[c("playerId", "season")])))

# -----------------------------------------------------------------------------
# 3. Join three lag seasons to each target season
# -----------------------------------------------------------------------------
make_lag <- function(k) {
  season_stats |>
    mutate(target_season = season + k) |>
    rename_with(~ paste0(.x, "_", k), -c(playerId, target_season))
}

# From the target season: ONLY response, team, and gp (leakage rule)
targets <- season_stats |>
  filter(season %in% target_seasons) |>
  transmute(playerId, target_season = season, name, team, gp,
            gs_gp = gameScore / gp)

model_data <- targets |>
  inner_join(make_lag(1), by = c("playerId", "target_season")) |>
  inner_join(make_lag(2), by = c("playerId", "target_season")) |>
  inner_join(make_lag(3), by = c("playerId", "target_season")) |>
  filter(gp      >= min_gp_target,
         gp_1    >= min_gp_lag,
         gp_2    >= min_gp_lag,
         gp_3    >= min_gp_lag)

# -----------------------------------------------------------------------------
# 4. Player bios: age and handedness
#    Four qualifying players have no bio in allPlayersLookup.csv; their values
#    are filled in by hand below.
#    VERIFY each against the player's NHL.com page before submitting.
# -----------------------------------------------------------------------------
bios <- read_csv("data/raw/allPlayersLookup.csv", show_col_types = FALSE) |>
  select(playerId, birthDate, shootsCatches)

manual_bios <- tribble(
  ~playerId, ~birthDate_fix, ~shoots_fix,
  8478911,   "1995-03-01",   "R",   # Matt Roy        - VERIFY on NHL.com
  8478975,   "1995-06-06",   "L",   # Mason Marchment - VERIFY on NHL.com
  8481481,   "1997-12-13",   "L",   # Blake Lizotte   - VERIFY on NHL.com
  8479414,   "1997-12-06",   "R"    # Nathan Bastian  - VERIFY on NHL.com
) |>
  mutate(birthDate_fix = as.Date(birthDate_fix))

model_data <- model_data |>
  left_join(bios, by = "playerId") |>
  left_join(manual_bios, by = "playerId") |>
  mutate(
    birthDate = coalesce(as.Date(birthDate), birthDate_fix),
    shoots    = coalesce(shootsCatches, shoots_fix),
    age = as.numeric(as.Date(paste0(target_season, "-10-01")) - birthDate) / 365.25
  ) |>
  select(-birthDate_fix, -shoots_fix, -shootsCatches)

missing_bio <- model_data |> filter(is.na(age) | is.na(shoots))
if (nrow(missing_bio) > 0) {
  stop("Missing birth date or handedness for: ",
       paste(unique(missing_bio$name), collapse = ", "))
}

# -----------------------------------------------------------------------------
# 5. Team tier and team change
# -----------------------------------------------------------------------------
if (!file.exists("data/raw/standings.csv")) {
  stop("data/raw/standings.csv not found - run R/01_get_standings.R first")
}

prev_standings <- read_csv("data/raw/standings.csv", show_col_types = FALSE) |>
  transmute(target_season = season + 1, team, team_tier = tier)

model_data <- model_data |>
  left_join(prev_standings, by = c("target_season", "team")) |>
  mutate(changed_team = team != team_1)

stopifnot(!any(is.na(model_data$team_tier)))

# -----------------------------------------------------------------------------
# 6. Save wide dataset
# -----------------------------------------------------------------------------
write_csv(model_data, "data/processed/model_data_wide.csv")

message("Saved data/processed/model_data_wide.csv: ", nrow(model_data), " rows, ",
        ncol(model_data), " columns, ",
        n_distinct(model_data$playerId), " unique players")
