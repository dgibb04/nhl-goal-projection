# =============================================================================
# 04_pass2_features.R
# Add team-quality and team-movement features for the second modelling pass.
#
# Input:  data/processed/model_data.csv        (from 03_select_features.R)
#         data/processed/model_data_wide.csv   (from 02_build_dataset.R; teams t-2, t-3)
#         data/processed/column_reference.csv  (from 03_select_features.R)
#         data/raw/standings.csv               (from 01_get_standings.R)
# Output: data/processed/model_data_pass2.csv        (model_data.csv + new columns)
#         data/processed/column_reference_pass2.csv  (existing reference + new columns)
#
# Every column of model_data.csv is carried through unchanged; new columns are
# appended on the right.
#
# LEAKAGE RULE: as in 02, the target-season team is ranked by season t-1
# standings (same as team_tier). Lag teams are ranked by their own season's
# standings, all of which finished before the target season.
# =============================================================================

library(dplyr)
library(readr)

model_data <- read_csv("data/processed/model_data.csv", show_col_types = FALSE)
wide       <- read_csv("data/processed/model_data_wide.csv", show_col_types = FALSE)
col_ref    <- read_csv("data/processed/column_reference.csv", show_col_types = FALSE)
standings  <- read_csv("data/raw/standings.csv", show_col_types = FALSE)

# Points % and tier for each team in each season
team_season <- standings |>
  select(season, team, pt_pct, tier)

# -----------------------------------------------------------------------------
# 1. Teams in seasons t-1, t-2, t-3 from the wide file
#    (traded players are listed under their last team that season)
# -----------------------------------------------------------------------------
lag_teams <- wide |>
  transmute(playerId,
            season_t      = target_season,   # numeric start year, e.g. 2024
            target_season = paste0(season_t, "-", substr(season_t + 1, 3, 4)),
            team_1, team_2, team_3)

out <- model_data |>
  left_join(lag_teams, by = c("playerId", "target_season"))

stopifnot(!anyNA(out$season_t),
          identical(out$team_1, out$team_lag1))   # same t-1 team as model_data.csv

# -----------------------------------------------------------------------------
# 2. Look up points % and tier
# -----------------------------------------------------------------------------
lookup <- function(team, season, what) {
  team_season[[what]][match(paste(season, team), paste(team_season$season, team_season$team))]
}

out <- out |>
  mutate(
    # Points % of the target-season team in season t-1 standings (same ranking as team_tier)
    team_pt_pct     = lookup(team,      season_t - 1, "pt_pct"),
    # Points % of the season t-1 team in season t-1 standings
    old_team_pt_pct = lookup(team_lag1, season_t - 1, "pt_pct"),
    # Tier of the season t-1 team in season t-1 standings (used for move_type only)
    old_team_tier   = lookup(team_lag1, season_t - 1, "tier"),
    # Points % of each prior season's team, from that same season's standings
    team_pt_lag1    = lookup(team_1, season_t - 1, "pt_pct"),
    team_pt_lag2    = lookup(team_2, season_t - 2, "pt_pct"),
    team_pt_lag3    = lookup(team_3, season_t - 3, "pt_pct")
  )

stopifnot(!anyNA(select(out, team_pt_pct, old_team_pt_pct, old_team_tier,
                        team_pt_lag1, team_pt_lag2, team_pt_lag3)))

# -----------------------------------------------------------------------------
# 3. New features
# -----------------------------------------------------------------------------
tier_levels <- c("Top", "Middle", "Bottom")

out <- out |>
  mutate(
    # Target-season team's tier as a number: Top = 1, Middle = 2, Bottom = 3
    tier_score = match(team_tier, tier_levels),
    # Change in team points % from old team to new team, both from season t-1
    # standings (positive = moved to a better team; 0 for players who stayed)
    team_diff  = team_pt_pct - old_team_pt_pct,
    # Old tier vs. new tier: Stayed (same team) / Moved up (better tier) /
    # Sideways (new team, same tier) / Moved down (worse tier)
    move_type  = {
      old_score <- match(old_team_tier, tier_levels)
      factor(case_when(changed_team == "No"     ~ "Stayed",
                       tier_score <  old_score  ~ "Moved up",
                       tier_score == old_score  ~ "Sideways",
                       tier_score >  old_score  ~ "Moved down"),
             levels = c("Stayed", "Moved up", "Sideways", "Moved down"))
    },
    # Team in season t-1 differs from team in season t-2
    moved_t2_t1 = factor(if_else(team_1 != team_2, "Yes", "No"), levels = c("No", "Yes")),
    # Team in season t-2 differs from team in season t-3
    moved_t3_t2 = factor(if_else(team_2 != team_3, "Yes", "No"), levels = c("No", "Yes")),
    # Team changes over the last 3 years: t-3 -> t-2, t-2 -> t-1, t-1 -> t (0 to 3)
    n_moves_3yr = (moved_t3_t2 == "Yes") + (moved_t2_t1 == "Yes") + (changed_team == "Yes")
  )

# -----------------------------------------------------------------------------
# 4. Validation checks
# -----------------------------------------------------------------------------
new_cols <- c("tier_score", "team_pt_pct", "old_team_pt_pct", "team_diff", "move_type",
              "team_pt_lag1", "team_pt_lag2", "team_pt_lag3",
              "moved_t2_t1", "moved_t3_t2", "n_moves_3yr")

team_cols <- out[c("team", "team_lag1", "team_2", "team_3")]

stopifnot(
  # Every column of model_data.csv is unchanged (values, types and row order)
  all(mapply(identical, out[names(model_data)], model_data)),
  # Stayers have no team difference
  all(out$team_diff[out$changed_team == "No"] == 0),
  # Arizona fully recoded to Utah
  !any(unlist(team_cols) == "ARI"),
  # Row counts: 840 total, 419 training, 421 test
  nrow(out) == 840,
  sum(out$target_season == "2024-25") == 419,
  sum(out$target_season == "2025-26") == 421,
  !anyNA(out[new_cols]),
  # team_pt_lag1 and old_team_pt_pct are the same lookup
  all(out$team_pt_lag1 == out$old_team_pt_pct),
  all(out$move_type[out$changed_team == "Yes"] != "Stayed")
)

out <- out |>
  select(all_of(names(model_data)), all_of(new_cols))

message("All validation checks passed.")

# -----------------------------------------------------------------------------
# 5. Column reference: existing rows plus the new columns
# -----------------------------------------------------------------------------
new_ref <- tribble(
  ~name, ~group, ~formula_source, ~type, ~description, ~units,
  "tier_score", "team", "team_tier: Top = 1, Middle = 2, Bottom = 3", "integer", "Target-season team's tier as a number (prior-season standings)", "tier (1-3)",
  "team_pt_pct", "team", "standings pt_pct of team, season t-1", "numeric", "Target-season team's points % in prior-season standings", "proportion of possible points",
  "old_team_pt_pct", "team", "standings pt_pct of team_lag1, season t-1", "numeric", "Season t-1 team's points % in season t-1 standings", "proportion of possible points",
  "team_diff", "team", "team_pt_pct - old_team_pt_pct", "numeric", "Change in team points % from moving (0 for players who stayed; positive = better team)", "proportion of possible points",
  "move_type", "team", "changed_team and tier of team vs. team_lag1, season t-1 standings", "factor", "Stayed / Moved up / Sideways / Moved down", "category",
  "team_pt_lag1", "team", "standings pt_pct of team_1, season t-1", "numeric", "Points % of the player's team in season t-1, from season t-1 standings", "proportion of possible points",
  "team_pt_lag2", "team", "standings pt_pct of team_2, season t-2", "numeric", "Points % of the player's team in season t-2, from season t-2 standings", "proportion of possible points",
  "team_pt_lag3", "team", "standings pt_pct of team_3, season t-3", "numeric", "Points % of the player's team in season t-3, from season t-3 standings", "proportion of possible points",
  "moved_t2_t1", "team", "team_1 != team_2", "factor", "Whether the player's team in season t-1 differs from season t-2 (Yes / No)", "category",
  "moved_t3_t2", "team", "team_2 != team_3", "factor", "Whether the player's team in season t-2 differs from season t-3 (Yes / No)", "category",
  "n_moves_3yr", "team", "moved_t3_t2 + moved_t2_t1 + changed_team", "integer", "Number of team changes over the last 3 years (t-3 to t)", "moves (0-3)"
)

column_reference <- bind_rows(col_ref, new_ref)
stopifnot(identical(column_reference$name, names(out)))

# -----------------------------------------------------------------------------
# 6. Save and summarise
# -----------------------------------------------------------------------------
write_csv(out, "data/processed/model_data_pass2.csv")
write_csv(column_reference, "data/processed/column_reference_pass2.csv")

# Columns from model_data.csv survive the write/read round trip
reread <- read_csv("data/processed/model_data_pass2.csv", show_col_types = FALSE)
stopifnot(isTRUE(all.equal(reread[names(model_data)], model_data, check.attributes = FALSE)))

message("Saved data/processed/model_data_pass2.csv: ", nrow(out), " rows, ",
        ncol(out), " columns")
print(count(out, target_season))
print(count(out, move_type))
print(count(out, n_moves_3yr))
print(summary(select(out, team_pt_pct, old_team_pt_pct, team_diff,
                     team_pt_lag1, team_pt_lag2, team_pt_lag3)))
