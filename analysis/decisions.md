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
