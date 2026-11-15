# Feature Selection Decisions

## Screening results (Step 1, training set = 2024-25, n=419)

### (a) Zero-variance columns
18 columns with sd < 1e-8, all `*AfterShifts_all_lag*` — confirmed all zeros
in the "all" situation across every lag and season.

### (b) Fewest distinct values
- Bottom 18: the 18 zero-variance AfterShifts columns (1 distinct value)
- Next: `I_F_reboundGoals_4on5` and `I_F_playStopped_4on5` (2 distinct values)
- MoneyPuck percentage columns rounded to 2 decimals: `onIce_xGoalsPercentage_all`
  has 41 distinct values, `offIce_xGoalsPercentage_5on5` has 21.

### (c) High-correlation pairs (|r| > 0.95)
556 pairs among 147 all-situation lag1 numeric columns. Key groups:
- Exact duplicates (r=1.0): shifts/I_F_shifts, faceoffsWon/I_F_faceOffsWon,
  penalityMinutes/I_F_penalityMinutes
- Score/venue/flurry adjustments (r>0.999): all xGoals variants, scoreAdjusted
  shot attempts
- Algebraic sums: shotAttempts = SOG + missed + blocked, etc.
- On-ice rebound variants (r>0.999): reboundxGoals ≈ xGoalsFromActualReboundsOfShots

## Dropped column groups

| Group | Reason |
|-------|--------|
| Danger-level splits (low/med/high shots, xGoals, goals) | Sum to parent totals -> perfect multicollinearity |
| Shot-outcome columns (freeze, playStopped, playContinued*) | Post-shot noise, not player skill |
| Rebound columns (xRebounds, reboundGoals, reboundxGoals, xGoals_with_earned_rebounds*) | Already captured inside I_F_xGoals |
| Zone shift ends + fly starts/ends | Outcomes of play, not deployment decisions |
| OffIce_ columns (OffIce_F/A xGoals, shotAttempts) | Team quality without player; covered by team_tier |
| OnIce_ shot-count columns (SOG, missed, blocked, attempts, goals, rebounds, xOnGoal, all variants) | Summarised by oi_xg_pct, oi_corsi_pct, oi_fenwick_pct |
| Separate penalty/faceoff columns | Reduced to net_pen_3yr; faceoffs captured by position |
| Hits, takeaways, giveaways, dZoneGiveaways | Inconsistent scorekeeping between arenas |
| toi_pct_other | TOI shares sum to 1; dropping one avoids collinearity |
| Shifts / I_F_shifts | Duplicates ice time |
| position_lag2, position_lag3 | Position rarely changes; lag1 sufficient |
| *AfterShifts (all situation) | Zero variance — all zeros |
| MoneyPuck rounded % columns (onIce_*Percentage, offIce_*Percentage) | Rounded to 2 decimals; rebuilt from raw counts |
| Score/venue/flurry adjusted xGoals and shot attempts | r > 0.999 with base columns |
| savedShotsOnGoal, savedUnblockedShotAttempts | Algebraic: SOG - goals, unblocked - goals |
| I_F_points | = goals + primaryAssists + secondaryAssists |
| I_F_shotAttempts, I_F_unblockedShotAttempts | = sum of SOG + missed + blocked components |
| I_F_xOnGoal, OnIce_F/A_xOnGoal | r > 0.995 with shotsOnGoal |
| timeOnBench | Inverse of ice time |
| iceTimeRank | Ordinal rank; icetime is richer |
| I_F_secondaryAssists | Noisy; primary assists kept |
| I_F_missedShots, I_F_blockedShotAttempts | "Not on net" components; noise |
| neutralZoneShiftStarts | oz/(oz+dz) captures deployment; NZ is complement |

## Design choices

- **Game Score lags kept separate** (not pooled): allows the model to estimate
  time-decay weights for recent vs older performance.
- **Other stats pooled as GP-weighted 3-year averages**: reduces noise and avoids
  multicollinearity between lag1/lag2/lag3 of each stat.
- **On-ice shares rebuilt from raw counts**: avoids MoneyPuck's 2-decimal rounding
  and gives naturally GP-weighted shares.
- **Deployment shares weighted by total ice time**: players who played more games
  contribute proportionally more to the share calculation.

## 2026-11-12: First modelling pass (EDA and Steps 0-5, main effects)

What this pass did (no interpretations; those go in the notebook):

- Created `analysis/02_modelling.Rmd` (html_notebook). All steps use the 2024-25
  training rows only (n = 419); the 2025-26 test rows are not used yet.
- Factor reference groups set after reading the CSV: position = Centre,
  pos_group = Forward, shoots = L, team_tier = Top, changed_team = No.
- EDA (rubric B): data overview, variable table built from `column_reference.csv`,
  summary statistics for gs_gp and 13 numeric predictors, categorical counts,
  changed_team x team_tier cross-table, group means of gs_gp, six ggplot2 plots,
  and "Potential issues" headings left for interpretation.
- Step 0: naive "same as last season" RMSE and mean error.
- Step 1: `m0` = gs_gp ~ gs_lag1, logged.
- Step 2: base model written as an equation with the MLR assumptions; `m_lag2`
  (parent m0) and `m_lag3` (parent m_lag2) logged; sequential F-tests with
  `anova(m0, m_lag2, m_lag3)`. Base model = gs_lag1 + gs_lag2; gs_lag3 offered
  as a candidate in Step 4.
- Step 3: `screen_candidates()` on 21 candidates against the base model.
- Step 4: forward selection by partial F at alpha = 0.15 (logged `main_F15`) and
  alpha = 0.05 (logged `main_F05`), both with parent m_lag2, plus BIC selection
  (min gain 2, not logged). AIC added to each path by refitting. Reference groups
  and dummy coding shown for the factors that entered. Nested F-tests:
  pos_group vs position, and team_tier as a factor vs an equal-step score.
- Step 5: `prune_terms()`, `car::vif()` (with GVIF^(1/(2*Df)) and its square)
  and `coef_path("gs_lag1")` on `main_F15`.
- Kept methods not yet in the uploaded slides (AIC, BIC, forward selection, VIF,
  PRESS, RMSE, correlation heatmap); expected in later decks, and named in the
  marking scheme where applicable. PRESS is reported but not used to decide.
- Fixed `load_model_log()` in `R/model_log.R`: it read `logged_at` back as a
  date-time, so logging a model in a new session failed in `bind_rows()`.
- Installed tidyverse and car from the Posit Package Manager snapshot of
  2024-02-01, because current CRAN versions of their dependencies (Matrix, Deriv)
  need R >= 4.4 / 4.5 and this project uses R 4.3.1. `renv.lock` updated.

## 2026-11-12: Revised first pass (no Game Score predictors, 3-season blocks, lenient selection)

What this revision changed (no interpretations):

- Game Score lags (`gs_lag1-3`) removed from the candidate predictors. Kept only as
  benchmarks: the naive "same as last season" RMSE (Step 0) and `m0` = gs_gp ~ gs_lag1.
- Every stat now enters as one block of its three seasons
  (e.g. `goals_lag1 + goals_lag2 + goals_lag3`, 3 df), so all three seasons enter
  or leave together. 22 candidate groups: 16 stat blocks, age + age^2, position,
  pos_group, shoots, team_tier, changed_team.
- Added two stats as the parts of Game Score not otherwise covered: secondary
  assists per game (`a2`) and net faceoffs per game, won minus lost (`net_fo`).
- `R/03_select_features.R` now also writes the 48 per-season stat columns
  (79 columns in total) and writes `data/processed/column_reference.csv`, which was
  previously not produced by any script. Units added as a column.
- Fixed the pooled-rate bounds check in `R/03_select_features.R`: it matched no rows
  ("2024-25" coerced to NA), so it never ran. It now runs and passes.
- Step 2 is now the initial (full) model with all groups (position, not pos_group);
  logged `m_null` (intercept only) and `m_full`. Removed `m_lag2`, `m_lag3`.
- Step 4: forward selection from the intercept-only model with four rules: adjusted R²
  (main model, logged `main_adjr2`), partial F at alpha = 0.20 (`sel_F20`), AIC
  (`sel_AIC`) and BIC with min gain 2 (`sel_BIC`). Replaces the alpha = 0.15 /
  0.05 rules of the earlier pass.
- `R/selection_helpers.R`: added `criterion = "AIC"` to `forward_select()` and an
  AIC column to its path.
- Step 5: GVIF per group (a stat's three seasons as one group) added beside the
  per-column `car::vif()`; the coefficient path follows the first group to enter
  the main model.
- `analysis/pipeline_plan.md` still describes the earlier design (Game Score base
  model, alpha = 0.15); it has not been updated.
