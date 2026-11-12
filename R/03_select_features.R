# =============================================================================
# 03_select_features.R
# Reduce the wide dataset to 31 well-defined columns for modelling.
#
# Input:  data/processed/model_data_wide.csv  (from 02_build_dataset.R)
# Output: data/processed/model_data.csv       (31 columns, ~840 rows)
#
# Design decisions:
#   - Game Score lags kept separate so the model estimates time-decay weights.
#   - Other stats pooled across 3 seasons as GP-weighted averages to reduce
#     noise and avoid multicollinearity between lag1/lag2/lag3 of each stat.
#   - On-ice shares rebuilt from raw counts (not MoneyPuck's rounded %).
#   - Deployment shares weighted by total ice time across the 3 seasons.
# =============================================================================
#
# --- Dropped column groups (with reasons) ------------------------------------
#
# Danger-level splits (low/med/high shots, xGoals, goals):
#   Sum to their parent totals -> perfect multicollinearity.
# Shot-outcome columns (I_F_freeze, playStopped, playContinued*):
#   What happened after the shot, not the player's skill; noise.
# Rebound columns (I_F_xRebounds, reboundGoals, reboundxGoals,
#   xGoalsFromxReboundsOfShots, xGoalsFromActualReboundsOfShots,
#   xGoals_with_earned_rebounds and its score/flurry variants):
#   Rebound quality already captured inside I_F_xGoals.
# Zone shift ends and fly starts/ends:
#   Outcomes of play, not deployment decisions.
# OffIce_ columns (OffIce_F/A_xGoals, OffIce_F/A_shotAttempts):
#   Team quality without this player; covered by team_tier.
# OnIce_ shot-count columns (OnIce_F/A SOG, missed, blocked, attempts,
#   goals, rebounds, reboundGoals, xOnGoal, and all adjusted variants):
#   Summarised by the three on-ice share columns (xG%, Corsi%, Fenwick%).
# Separate penalty and faceoff columns:
#   Reduced to net_pen_3yr. Faceoffs are position-specific; covered by
#   the position factor.
# Hits, takeaways, giveaways (I_F_hits, I_F_takeaways, I_F_giveaways,
#   I_F_dZoneGiveaways):  Inconsistent scorekeeping between arenas.
# toi_pct_other:  TOI shares sum to 1; dropping one avoids collinearity.
# Shifts / I_F_shifts:  Duplicates ice time information.
# position_lag2/3:  Position rarely changes; lag1 is sufficient.
# *AfterShifts (6 × 5 situations):  All zeros in "all" situation.
# MoneyPuck rounded % columns (onIce_*Percentage, offIce_*Percentage):
#   Rounded to 2 decimals (21-66 distinct values); rebuilt from counts.
# Score/venue/flurry adjusted variants of xGoals and shot attempts:
#   r > 0.999 with base columns -> near-perfect multicollinearity.
# savedShotsOnGoal, savedUnblockedShotAttempts:  = SOG - goals, etc.
# I_F_points:  = goals + primaryAssists + secondaryAssists.
# I_F_shotAttempts, I_F_unblockedShotAttempts:  = sum of components.
# I_F_xOnGoal, OnIce_F/A_xOnGoal:  r > 0.995 with shotsOnGoal.
# timeOnBench:  Inverse of ice time.
# iceTimeRank:  Ordinal rank; ice time itself is richer.
# I_F_secondaryAssists:  Noisy; primary assists (a1) kept.
# I_F_missedShots, I_F_blockedShotAttempts:  "not on net" components; noise.
# neutralZoneShiftStarts:  oz/(oz+dz) captures deployment; NZ is complement.
# =============================================================================

library(dplyr)
library(readr)

wide <- read_csv("data/processed/model_data_wide.csv", show_col_types = FALSE)

# -----------------------------------------------------------------------------
# 1. Game Score history: 3 separate lags (per-game)
#    Kept separate so the model can estimate recency weights.
# -----------------------------------------------------------------------------
model_data <- wide |>
  mutate(
    gs_lag1 = gameScore_1 / gp_1,
    gs_lag2 = gameScore_2 / gp_2,
    gs_lag3 = gameScore_3 / gp_3
  )

# -----------------------------------------------------------------------------
# 2. Pooled 3-year per-game rates
#    Formula: (x1 + x2 + x3) / (gp1 + gp2 + gp3)
#    = GP-weighted average that down-weights short seasons.
# -----------------------------------------------------------------------------
gp_sum <- model_data$gp_1 + model_data$gp_2 + model_data$gp_3

model_data <- model_data |>
  mutate(
    # TOI per game (minutes)
    toi_3yr     = (icetime_1 + icetime_2 + icetime_3) / 60 / gp_sum,
    # Goals per game
    goals_3yr   = (I_F_goals_1 + I_F_goals_2 + I_F_goals_3) / gp_sum,
    # Expected goals per game
    xg_3yr      = (I_F_xGoals_1 + I_F_xGoals_2 + I_F_xGoals_3) / gp_sum,
    # Shots on goal per game
    shots_3yr   = (I_F_shotsOnGoal_1 + I_F_shotsOnGoal_2 + I_F_shotsOnGoal_3) / gp_sum,
    # Primary assists per game
    a1_3yr      = (I_F_primaryAssists_1 + I_F_primaryAssists_2 + I_F_primaryAssists_3) / gp_sum,
    # Blocked shots per game (shots this player blocked defensively)
    blocks_3yr  = (shotsBlockedByPlayer_1 + shotsBlockedByPlayer_2 + shotsBlockedByPlayer_3) / gp_sum,
    # Net penalties per game: drawn minus taken (positive = net benefit)
    net_pen_3yr = ((penaltiesDrawn_1 - penalties_1) +
                   (penaltiesDrawn_2 - penalties_2) +
                   (penaltiesDrawn_3 - penalties_3)) / gp_sum
  )

# -----------------------------------------------------------------------------
# 3. On-ice shares, rebuilt from raw counts (not MoneyPuck's rounded %)
#    Sum season totals across 3 years THEN divide for GP-weighted shares.
# -----------------------------------------------------------------------------
model_data <- model_data |>
  mutate(
    # On-ice expected goals %: team's xGoals share while player is on ice
    oi_xg_pct_3yr = (OnIce_F_xGoals_1 + OnIce_F_xGoals_2 + OnIce_F_xGoals_3) /
                    (OnIce_F_xGoals_1 + OnIce_F_xGoals_2 + OnIce_F_xGoals_3 +
                     OnIce_A_xGoals_1 + OnIce_A_xGoals_2 + OnIce_A_xGoals_3),

    # Corsi %: shot attempts for / (for + against)
    # Corsi = shotsOnGoal + missedShots + blockedShotAttempts
    oi_corsi_pct_3yr = {
      cf <- (OnIce_F_shotsOnGoal_1 + OnIce_F_missedShots_1 + OnIce_F_blockedShotAttempts_1 +
             OnIce_F_shotsOnGoal_2 + OnIce_F_missedShots_2 + OnIce_F_blockedShotAttempts_2 +
             OnIce_F_shotsOnGoal_3 + OnIce_F_missedShots_3 + OnIce_F_blockedShotAttempts_3)
      ca <- (OnIce_A_shotsOnGoal_1 + OnIce_A_missedShots_1 + OnIce_A_blockedShotAttempts_1 +
             OnIce_A_shotsOnGoal_2 + OnIce_A_missedShots_2 + OnIce_A_blockedShotAttempts_2 +
             OnIce_A_shotsOnGoal_3 + OnIce_A_missedShots_3 + OnIce_A_blockedShotAttempts_3)
      cf / (cf + ca)
    },

    # Fenwick %: unblocked attempts for / (for + against)
    # Fenwick = shotsOnGoal + missedShots
    oi_fenwick_pct_3yr = {
      ff <- (OnIce_F_shotsOnGoal_1 + OnIce_F_missedShots_1 +
             OnIce_F_shotsOnGoal_2 + OnIce_F_missedShots_2 +
             OnIce_F_shotsOnGoal_3 + OnIce_F_missedShots_3)
      fa <- (OnIce_A_shotsOnGoal_1 + OnIce_A_missedShots_1 +
             OnIce_A_shotsOnGoal_2 + OnIce_A_missedShots_2 +
             OnIce_A_shotsOnGoal_3 + OnIce_A_missedShots_3)
      ff / (ff + fa)
    }
  )

# -----------------------------------------------------------------------------
# 4. Deployment, weighted by total ice time across 3 seasons
# -----------------------------------------------------------------------------
toi_total <- wide$icetime_1 + wide$icetime_2 + wide$icetime_3

model_data <- model_data |>
  mutate(
    # Power-play share: 5-on-4 ice time / total ice time
    pp_share_3yr = (toi_5on4_1 + toi_5on4_2 + toi_5on4_3) / toi_total,
    # Penalty-kill share: 4-on-5 ice time / total ice time
    pk_share_3yr = (toi_4on5_1 + toi_4on5_2 + toi_4on5_3) / toi_total,
    # Offensive zone start %: oz / (oz + dz)
    oz_start_pct_3yr = (I_F_oZoneShiftStarts_1 + I_F_oZoneShiftStarts_2 + I_F_oZoneShiftStarts_3) /
                       (I_F_oZoneShiftStarts_1 + I_F_oZoneShiftStarts_2 + I_F_oZoneShiftStarts_3 +
                        I_F_dZoneShiftStarts_1 + I_F_dZoneShiftStarts_2 + I_F_dZoneShiftStarts_3)
  )

# -----------------------------------------------------------------------------
# 5. Durability and factors
# -----------------------------------------------------------------------------
model_data <- model_data |>
  mutate(
    # Total GP over 3 lag seasons (max = 246)
    gp_3yr = gp_1 + gp_2 + gp_3,
    # Factors with meaningful labels
    target_season = factor(target_season, levels = c(2024, 2025),
                           labels = c("2024-25", "2025-26")),
    position      = factor(position_1, levels = c("C", "L", "R", "D"),
                           labels = c("Centre", "Left wing", "Right wing", "Defence")),
    pos_group     = factor(if_else(position_1 == "D", "Defence", "Forward"),
                           levels = c("Forward", "Defence")),
    shoots        = factor(shoots, levels = c("L", "R")),
    team_tier     = factor(team_tier, levels = c("Top", "Middle", "Bottom")),
    changed_team  = factor(changed_team, levels = c(FALSE, TRUE),
                           labels = c("No", "Yes"))
  )

# -----------------------------------------------------------------------------
# 6. Select exactly 31 columns
# -----------------------------------------------------------------------------
model_data <- model_data |>
  select(
    # ID / bookkeeping (7)
    playerId, name, target_season, team, team_lag1 = team_1, birthDate, gp,
    # Response (1)
    gs_gp,
    # Game Score history - 3 separate lags (3)
    gs_lag1, gs_lag2, gs_lag3,
    # Pooled 3-year per-game rates (7)
    toi_3yr, goals_3yr, xg_3yr, shots_3yr, a1_3yr, blocks_3yr, net_pen_3yr,
    # Pooled on-ice shares from raw counts (3)
    oi_xg_pct_3yr, oi_corsi_pct_3yr, oi_fenwick_pct_3yr,
    # Deployment shares (3)
    pp_share_3yr, pk_share_3yr, oz_start_pct_3yr,
    # Durability (1)
    gp_3yr,
    # Player / team (6)
    age, position, pos_group, shoots, team_tier, changed_team
  ) |>
  arrange(target_season, desc(gs_gp))

# -----------------------------------------------------------------------------
# 7. Validation checks
# -----------------------------------------------------------------------------
stopifnot(
  ncol(model_data) == 31,
  !any(is.na(model_data)),
  all(model_data$oi_xg_pct_3yr      >= 0 & model_data$oi_xg_pct_3yr      <= 1),
  all(model_data$oi_corsi_pct_3yr   >= 0 & model_data$oi_corsi_pct_3yr   <= 1),
  all(model_data$oi_fenwick_pct_3yr >= 0 & model_data$oi_fenwick_pct_3yr <= 1),
  all(model_data$pp_share_3yr       >= 0 & model_data$pp_share_3yr       <= 1),
  all(model_data$pk_share_3yr       >= 0 & model_data$pk_share_3yr       <= 1),
  all(model_data$oz_start_pct_3yr   >= 0 & model_data$oz_start_pct_3yr   <= 1)
)

# Check pooled rates lie between min and max of their single-season values
check_pooled_bounds <- function(pooled, v1, v2, v3, label) {
  mins <- pmin(v1, v2, v3)
  maxs <- pmax(v1, v2, v3)
  ok <- all(pooled >= mins - 1e-10 & pooled <= maxs + 1e-10)
  if (!ok) stop(label, " pooled value outside single-season min/max bounds")
}

wide_check <- read_csv("data/processed/model_data_wide.csv", show_col_types = FALSE) |>
  semi_join(model_data |> mutate(target_season = as.numeric(as.character(target_season))),
            by = c("playerId", "target_season"))

check_pooled_bounds(model_data$goals_3yr,
  wide_check$I_F_goals_1/wide_check$gp_1,
  wide_check$I_F_goals_2/wide_check$gp_2,
  wide_check$I_F_goals_3/wide_check$gp_3, "goals_3yr")
check_pooled_bounds(model_data$xg_3yr,
  wide_check$I_F_xGoals_1/wide_check$gp_1,
  wide_check$I_F_xGoals_2/wide_check$gp_2,
  wide_check$I_F_xGoals_3/wide_check$gp_3, "xg_3yr")
check_pooled_bounds(model_data$shots_3yr,
  wide_check$I_F_shotsOnGoal_1/wide_check$gp_1,
  wide_check$I_F_shotsOnGoal_2/wide_check$gp_2,
  wide_check$I_F_shotsOnGoal_3/wide_check$gp_3, "shots_3yr")
check_pooled_bounds(model_data$a1_3yr,
  wide_check$I_F_primaryAssists_1/wide_check$gp_1,
  wide_check$I_F_primaryAssists_2/wide_check$gp_2,
  wide_check$I_F_primaryAssists_3/wide_check$gp_3, "a1_3yr")
check_pooled_bounds(model_data$toi_3yr,
  wide_check$icetime_1/60/wide_check$gp_1,
  wide_check$icetime_2/60/wide_check$gp_2,
  wide_check$icetime_3/60/wide_check$gp_3, "toi_3yr")

message("All validation checks passed.")

# -----------------------------------------------------------------------------
# 8. Save and summarise
# -----------------------------------------------------------------------------
write_csv(model_data, "data/processed/model_data.csv")

message("Saved data/processed/model_data.csv: ", nrow(model_data), " rows, ",
        ncol(model_data), " columns, ",
        n_distinct(model_data$playerId), " unique players")
print(count(model_data, target_season))
print(count(model_data, pos_group, position))
print(count(model_data, changed_team, team_tier))

# Summary and correlations with gs_gp
cat("\n=== Summary ===\n")
print(summary(model_data))

cat("\n=== Correlation of each numeric predictor with gs_gp ===\n")
num_preds <- model_data |>
  select(where(is.numeric), -playerId, -gp) |>   # gp is filter-only, not a predictor
  select(-gs_gp)
cors <- sort(cor(num_preds, model_data$gs_gp)[,1], decreasing = TRUE)
print(round(cors, 4))
