# =============================================================================
# 03_select_features.R
# Reduce the wide dataset to 79 well-defined columns for modelling.
#
# Input:  data/processed/model_data_wide.csv   (from 02_build_dataset.R)
# Output: data/processed/model_data.csv        (79 columns, ~840 rows)
#         data/processed/column_reference.csv  (one row per column: meaning, units)
#
# Design decisions:
#   - Game Score lags kept separate so the model estimates time-decay weights.
#   - Other stats pooled across 3 seasons as GP-weighted averages to reduce
#     noise and avoid multicollinearity between lag1/lag2/lag3 of each stat.
#   - The same stats also kept season by season (<stat>_lag1..3), so a stat
#     can enter the model as one block of its three seasons. Secondary assists
#     and net faceoffs are added here as the parts of Game Score not otherwise
#     covered (their pooled versions are not used).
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
# 2b. Per-season rates for each stat: <stat>_lag1, _lag2, _lag3 = seasons t-1, t-2, t-3
#     Used when a stat enters the model as a block of its three seasons.
#     Same definitions as the pooled versions, computed one season at a time.
#     Adds secondary assists (a2) and net faceoffs (won - lost), the two parts of
#     Game Score not otherwise covered.
# -----------------------------------------------------------------------------
season_rates <- function(df, k) {
  v <- function(x) df[[paste0(x, "_", k)]]   # raw column for season t-k

  cf <- v("OnIce_F_shotsOnGoal") + v("OnIce_F_missedShots") + v("OnIce_F_blockedShotAttempts")
  ca <- v("OnIce_A_shotsOnGoal") + v("OnIce_A_missedShots") + v("OnIce_A_blockedShotAttempts")
  ff <- v("OnIce_F_shotsOnGoal") + v("OnIce_F_missedShots")
  fa <- v("OnIce_A_shotsOnGoal") + v("OnIce_A_missedShots")
  oz <- v("I_F_oZoneShiftStarts")
  dz <- v("I_F_dZoneShiftStarts")

  tibble(
    toi            = v("icetime") / 60 / v("gp"),                      # minutes per game
    goals          = v("I_F_goals") / v("gp"),
    xg             = v("I_F_xGoals") / v("gp"),
    shots          = v("I_F_shotsOnGoal") / v("gp"),
    a1             = v("I_F_primaryAssists") / v("gp"),
    a2             = v("I_F_secondaryAssists") / v("gp"),
    blocks         = v("shotsBlockedByPlayer") / v("gp"),
    net_pen        = (v("penaltiesDrawn") - v("penalties")) / v("gp"),
    net_fo         = (v("faceoffsWon") - v("faceoffsLost")) / v("gp"),
    oi_xg_pct      = v("OnIce_F_xGoals") / (v("OnIce_F_xGoals") + v("OnIce_A_xGoals")),
    oi_corsi_pct   = cf / (cf + ca),
    oi_fenwick_pct = ff / (ff + fa),
    pp_share       = v("toi_5on4") / v("icetime"),
    pk_share       = v("toi_4on5") / v("icetime"),
    oz_start_pct   = oz / (oz + dz),
    gp             = v("gp")                                           # games played
  ) |>
    rename_with(~ paste0(.x, "_lag", k))
}

lag_stats <- c("toi", "goals", "xg", "shots", "a1", "a2", "blocks", "net_pen", "net_fo",
               "oi_xg_pct", "oi_corsi_pct", "oi_fenwick_pct", "pp_share", "pk_share",
               "oz_start_pct", "gp")
lag_cols  <- paste0(rep(lag_stats, each = 3), "_lag", 1:3)   # toi_lag1, toi_lag2, ...

model_data <- bind_cols(model_data,
                        season_rates(model_data, 1),
                        season_rates(model_data, 2),
                        season_rates(model_data, 3))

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
# 6. Select exactly 79 columns (31 core + 48 per-season stat lags)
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
    age, position, pos_group, shoots, team_tier, changed_team,
    # Per-season stat lags: 16 stats x 3 seasons (48)
    all_of(lag_cols)
  ) |>
  arrange(target_season, desc(gs_gp))

# -----------------------------------------------------------------------------
# 7. Validation checks
# -----------------------------------------------------------------------------
stopifnot(
  ncol(model_data) == 79,
  # Every per-season share lies between 0 and 1
  all(sapply(model_data[grep("_(pct|share)_lag[123]$", names(model_data))],
             function(x) all(x >= 0 & x <= 1))),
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

# Wide rows in the same order as model_data ("2024-25" -> 2024 to match the wide file)
wide_check <- model_data |>
  transmute(playerId, target_season = as.numeric(substr(as.character(target_season), 1, 4))) |>
  left_join(wide, by = c("playerId", "target_season"))
stopifnot(nrow(wide_check) == nrow(model_data), !anyNA(wide_check$gp_1))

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
# 7b. Column reference: name, group, source formula, type, meaning and units
#     for every column, read by the notebooks for the variable table.
# -----------------------------------------------------------------------------
core_ref <- tribble(
  ~name, ~group, ~formula_source, ~type, ~description, ~units,
  "playerId", "id", "MoneyPuck playerId", "integer", "Unique player identifier", "",
  "name", "id", "MoneyPuck name", "character", "Player full name", "",
  "target_season", "id", "season label", "factor", "Target season (2024-25 or 2025-26)", "",
  "team", "id", "MoneyPuck team (target season)", "character", "Player's team in the target season", "",
  "team_lag1", "id", "MoneyPuck team (season t-1)", "character", "Player's team in the previous season", "",
  "birthDate", "id", "allPlayersLookup.csv / manual", "date", "Date of birth", "",
  "gp", "filter", "MoneyPuck games_played (target season)", "integer", "Games played in target season (filter only; never a predictor)", "games",
  "gs_gp", "response", "gameScore / gp (target season)", "numeric", "Game Score per game in the target season", "Game Score per game",
  "gs_lag1", "gs_history", "gameScore_1 / gp_1", "numeric", "Game Score per game in season t-1", "Game Score per game",
  "gs_lag2", "gs_history", "gameScore_2 / gp_2", "numeric", "Game Score per game in season t-2", "Game Score per game",
  "gs_lag3", "gs_history", "gameScore_3 / gp_3", "numeric", "Game Score per game in season t-3", "Game Score per game",
  "toi_3yr", "pooled_rate", "sum(icetime) / 60 / sum(gp) over 3 seasons", "numeric", "Average TOI per game across 3 prior seasons", "minutes per game",
  "goals_3yr", "pooled_rate", "sum(I_F_goals) / sum(gp) over 3 seasons", "numeric", "Goals per game (GP-weighted 3-year average)", "goals per game",
  "xg_3yr", "pooled_rate", "sum(I_F_xGoals) / sum(gp) over 3 seasons", "numeric", "Expected goals per game (GP-weighted 3-year average)", "expected goals per game",
  "shots_3yr", "pooled_rate", "sum(I_F_shotsOnGoal) / sum(gp) over 3 seasons", "numeric", "Shots on goal per game (GP-weighted 3-year average)", "shots per game",
  "a1_3yr", "pooled_rate", "sum(I_F_primaryAssists) / sum(gp) over 3 seasons", "numeric", "Primary assists per game (GP-weighted 3-year average)", "assists per game",
  "blocks_3yr", "pooled_rate", "sum(shotsBlockedByPlayer) / sum(gp) over 3 seasons", "numeric", "Blocked shots per game (GP-weighted 3-year average)", "blocks per game",
  "net_pen_3yr", "pooled_rate", "sum(penaltiesDrawn - penalties) / sum(gp) over 3 seasons", "numeric", "Net penalties per game (drawn minus taken; positive = benefit)", "penalties per game",
  "oi_xg_pct_3yr", "on_ice_share", "sum(OnIce_F_xGoals) / sum(OnIce_F + OnIce_A xGoals)", "numeric", "On-ice expected goals share (rebuilt from raw counts)", "proportion (0-1)",
  "oi_corsi_pct_3yr", "on_ice_share", "Corsi for / (for + against); Corsi = SOG + missed + blocked", "numeric", "On-ice Corsi % (rebuilt from raw counts)", "proportion (0-1)",
  "oi_fenwick_pct_3yr", "on_ice_share", "Fenwick for / (for + against); Fenwick = SOG + missed", "numeric", "On-ice Fenwick % (rebuilt from raw counts)", "proportion (0-1)",
  "pp_share_3yr", "deployment", "sum(toi_5on4) / sum(toi_all) over 3 seasons", "numeric", "Power-play share of total ice time", "proportion of ice time",
  "pk_share_3yr", "deployment", "sum(toi_4on5) / sum(toi_all) over 3 seasons", "numeric", "Penalty-kill share of total ice time", "proportion of ice time",
  "oz_start_pct_3yr", "deployment", "sum(oZoneShiftStarts) / sum(oZone + dZoneShiftStarts)", "numeric", "Offensive zone start % (deployment measure)", "proportion of zone starts",
  "gp_3yr", "durability", "gp_1 + gp_2 + gp_3", "integer", "Total games played across 3 prior seasons (max 246)", "games",
  "age", "player", "days(target Oct 1 - birthDate) / 365.25", "numeric", "Age on October 1 of the target season", "years",
  "position", "player", "position from season t-1", "factor", "Position: Centre / Left wing / Right wing / Defence", "category",
  "pos_group", "player", "D -> Defence; else Forward", "factor", "Position group: Forward / Defence", "category",
  "shoots", "player", "allPlayersLookup.csv shootsCatches", "factor", "Shooting hand: L / R", "category",
  "team_tier", "team", "previous season standings tier", "factor", "Target-season team's tier from prior-season standings: Top (1-11) / Middle (12-22) / Bottom (23-32)", "category",
  "changed_team", "team", "team != team_lag1", "factor", "Whether the player changed teams (Yes / No)", "category"
)

# One row per stat; expanded below to its three season columns
lag_ref <- tribble(
  ~stat, ~formula_source, ~description, ~units,
  "toi", "icetime / 60 / gp", "Ice time per game", "minutes per game",
  "goals", "I_F_goals / gp", "Goals per game", "goals per game",
  "xg", "I_F_xGoals / gp", "Expected goals per game", "expected goals per game",
  "shots", "I_F_shotsOnGoal / gp", "Shots on goal per game", "shots per game",
  "a1", "I_F_primaryAssists / gp", "Primary assists per game", "assists per game",
  "a2", "I_F_secondaryAssists / gp", "Secondary assists per game", "assists per game",
  "blocks", "shotsBlockedByPlayer / gp", "Blocked shots per game", "blocks per game",
  "net_pen", "(penaltiesDrawn - penalties) / gp", "Net penalties per game (drawn minus taken)", "penalties per game",
  "net_fo", "(faceoffsWon - faceoffsLost) / gp", "Net faceoffs per game (won minus lost)", "faceoffs per game",
  "oi_xg_pct", "OnIce_F_xGoals / (OnIce_F + OnIce_A xGoals)", "On-ice expected goals share", "proportion (0-1)",
  "oi_corsi_pct", "Corsi for / (for + against)", "On-ice Corsi share", "proportion (0-1)",
  "oi_fenwick_pct", "Fenwick for / (for + against)", "On-ice Fenwick share", "proportion (0-1)",
  "pp_share", "toi_5on4 / icetime", "Power-play share of ice time", "proportion of ice time",
  "pk_share", "toi_4on5 / icetime", "Penalty-kill share of ice time", "proportion of ice time",
  "oz_start_pct", "oZoneShiftStarts / (oZone + dZoneShiftStarts)", "Offensive zone start share", "proportion of zone starts",
  "gp", "games_played", "Games played", "games"
)
stopifnot(setequal(lag_ref$stat, lag_stats))   # every lagged stat is described

# Expand to one row per season column (e.g. goals_lag1, goals_lag2, goals_lag3)
lag_rows <- lag_ref |>
  tidyr::crossing(k = 1:3) |>
  mutate(name           = paste0(stat, "_lag", k),
         group          = "season_lag",
         formula_source = paste0(formula_source, ", season t-", k, " columns (_", k, ")"),
         type           = "numeric",
         description    = paste0(description, ", season t-", k)) |>
  select(name, group, formula_source, type, description, units)

column_reference <- bind_rows(core_ref, lag_rows) |>
  slice(match(names(model_data), name))        # same order as model_data columns
stopifnot(identical(column_reference$name, names(model_data)))

write_csv(column_reference, "data/processed/column_reference.csv")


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
