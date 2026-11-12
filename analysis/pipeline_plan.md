# NHL Game Score Projection – Modelling Pipeline

Nov 12, 2026 · @David

## Overview

The pipeline projects each player's **Game Score per game** next season (gs_gp) from his previous three seasons, and tests what adds information beyond past Game Score. The data has 840 rows: 419 training rows (2024-25 targets) and 421 test rows (2025-26 targets). It produces a final model, a holdout comparison against "same as last season", and 2026-27 projections with prediction intervals.

**Research question:** Can a player's last three seasons predict his value next season, and which extra information (age, team change, team quality, deployment, on-ice results) improves on past Game Score?

**Stages**, each a section below:

1.  Build the data: scripts 01–03

2.  Naive benchmark and simple regression (Steps 0–1)

3.  Base model: Game Score history (Step 2)

4.  Main effects: screen and forward selection by partial F-test at α = 0.15 (Steps 3–4)

5.  Backward check on the selected terms: prune, VIF, coefficient path (Step 5)

6.  Interactions, and a check for wrongly excluded predictors (Step 6)

7.  Free lags vs. fixed weights for the selected stats (Step 7)

8.  Assumptions, nonlinearity, transformations, WLS (Step 8); loop back to Step 4 if a fix changes which terms matter

9.  Outliers and influence (Step 9)

10. Holdout test once, final refit, intervals and projections (Steps 10–11)

## Data pipeline

Three scripts turn the raw MoneyPuck and NHL files into model_data.csv. Run them in order; each one stops with an error if a check fails.

| Script | Reads | Writes | What it does |
|----|----|----|----|
| R/01_get_standings.R | NHL API | data/raw/standings.csv | Final standings 2021-22 to 2025-26; tiers by points % (top 11 / middle 11 / bottom 10); ARI recoded to UTA |
| R/02_build_dataset.R | skaters\*.csv, allPlayersLookup.csv, standings.csv | data/processed/model_data_wide.csv | One row per player per target season with all stats for seasons t-1, t-2, t-3; age, handedness, tier, team change |
| R/03_select_features.R | model_data_wide.csv | data/processed/model_data.csv, column_reference.csv | Cuts about 470 columns to 31: Game Score lags, pooled 3-year rates, on-ice shares rebuilt from counts, deployment |
| R/selection_helpers.R | — | — | screen_candidates(), prune_terms(), forward_select(), screen_interactions(), auto_build() |
| R/model_log.R | — | output/model_log.csv, output/models/\*.rds | log_model(), model_table(), compare_two(), coef_path() |

source("R/01_get_standings.R") \# needs internet; commit the output  
source("R/02_build_dataset.R")  
source("R/03_select_features.R")

**Settings you can tweak** (in 02_build_dataset.R):

- min_gp_target = 40 and min_gp_lag = 20: games required in the target season and in each prior season. Lower values add rows but noisier rates.

- Tier cutoffs c(0, 11, 22, 32) in 01_get_standings.R.

- Hand-entered bios for Roy, Marchment, Lizotte and Bastian: verify on NHL.com.

## Final dataset

model_data.csv has 31 columns: 23 candidate predictors, the response, and 7 ID or filter columns. There are no missing values.

| Group | Columns | Notes |
|----|----|----|
| Response | gs_gp | Game Score ÷ games, target season |
| Game Score history | gs_lag1, gs_lag2, gs_lag3 | Kept separate so the model estimates the weights |
| Pooled 3-year rates (per game) | toi_3yr, goals_3yr, xg_3yr, shots_3yr, a1_3yr, blocks_3yr, net_pen_3yr | Total over 3 seasons ÷ total games |
| On-ice shares | oi_xg_pct_3yr, oi_corsi_pct_3yr, oi_fenwick_pct_3yr | Rebuilt from counts; about 0.9 correlated with each other |
| Deployment | pp_share_3yr, pk_share_3yr, oz_start_pct_3yr | Ice-time shares and offensive-zone start % |
| Durability | gp_3yr | Total games over 3 seasons |
| Player | age, position, pos_group, shoots | Age on Oct 1; position from season t-1 |
| Team | team_tier, changed_team | Tier from the previous season's standings |
| ID and filter | playerId, name, target_season, team, team_lag1, birthDate, gp | gp is the filter only, never a predictor |

**Factor levels** (set again after reading the CSV, since CSV files don't keep them):

| Factor       | Levels                                 | Reference |
|--------------|----------------------------------------|-----------|
| position     | Centre, Left wing, Right wing, Defence | Centre    |
| pos_group    | Forward, Defence                       | Forward   |
| shoots       | L, R                                   | L         |
| team_tier    | Top, Middle, Bottom                    | Top       |
| changed_team | No, Yes                                | No        |

**Added in the notebook:**

d \<- d \|\> mutate(gs_wtd = 0.5 \* gs_lag1 + 0.3 \* gs_lag2 + 0.2 \* gs_lag3) \# fixed weights  
  
\# Optional: per-season goals and xG lags from the wide file, for lag-by-lag selection  
w \<- read_csv(here("data/processed/model_data_wide.csv"), show_col_types = FALSE)  
lags \<- w \|\> transmute(playerId,  
target_season = if_else(target_season == 2024, "2024-25", "2025-26"),  
goals_lag1 = I_F_goals_1 / gp_1, goals_lag2 = I_F_goals_2 / gp_2, goals_lag3 = I_F_goals_3 / gp_3,  
xg_lag1 = I_F_xGoals_1 / gp_1, xg_lag2 = I_F_xGoals_2 / gp_2, xg_lag3 = I_F_xGoals_3 / gp_3)  
d \<- left_join(d, lags, by = c("playerId", "target_season"))

## Design rules

Every modelling choice is made on the 2024-25 training rows. The 2025-26 rows are scored once, at the end.

**Leakage rules**

- From the target season, use only the response (gs_gp), the team (for tier and team change) and games played (for the filter).

- Team tier comes from the **previous** season's standings, which is what you'd know in the summer.

- Age is measured on October 1 of the target season.

- Known leak, listed as a limitation: a player traded at the deadline is assigned to his new team for the whole target season.

**Train and test**

train \<- filter(d, target_season == "2024-25") \# 419 rows: build and choose here  
test \<- filter(d, target_season == "2025-26") \# 421 rows: score once, in Step 10

**Recording every step**

- Every model you may cite goes through log_model(name, model, step, parent, note). The log adds fit statistics and the F-test against the parent model, and saves to output/model_log.csv.

- model_table() shows every logged model, with changes from its parent and from the baseline.

- Each decision gets one line in analysis/decisions.md: what you chose and the evidence.

- Notebook: analysis/02_modelling.Rmd, one section per step, with a **My interpretation** note under each output.

## Steps 0–2: Baselines

The history model, three free Game Score lags, is the base every later step builds on. It beat fixed 5/3/2 weights (F = 6.9, p = 0.001).

**Step 0 – Naive baseline** (no model): "same as last season". Training RMSE = 0.181.

sqrt(mean((train\$gs_gp - train\$gs_lag1)^2))

**Step 1 – Simple regression** on last season only. Look at whether the slope is below 1 (regression to the mean), at R², and at whether points fan out at higher values (unequal spread).

log_model("m0", lm(gs_gp ~ gs_lag1, data = train), step = "1 simple", note = "last season only")  
  
ggplot(train, aes(gs_lag1, gs_gp)) +  
geom_point(alpha = 0.4) +  
geom_abline(linetype = "dashed") +  
geom_smooth(method = "lm", se = FALSE)

**Step 2 – History baseline.** The fixed-weight model is nested in the free-lag model, so a partial F-test compares them (Week 4).

log_model("h_free", lm(gs_gp ~ gs_lag1 + gs_lag2 + gs_lag3, data = train),  
step = "2 history", parent = "m0", note = "model estimates the weights")  
log_model("h_wtd", lm(gs_gp ~ gs_wtd, data = train),  
step = "2 history", note = "fixed 5/3/2")  
anova(get_model("h_wtd"), get_model("h_free"))  
model_table()

| Model               | Coefficients (t-1 / t-2 / t-3) | Adj R² | BIC    |
|---------------------|--------------------------------|--------|--------|
| m0 last season only | 0.82 / — / —                   | 0.753  | −309.0 |
| h_wtd fixed 5/3/2   | one combined term              | —      | −331.2 |
| h_free free lags    | 0.59 / 0.21 / 0.07             | 0.772  | −332.8 |

**Does the third season belong?** Adding season t-2 to last season is clearly worth it (F = 34.3, p \< 0.001, BIC −309.0 → −336.1). Adding season t-3 is not (F = 2.7, p = 0.098, BIC worsens to −332.8), and it stays non-significant with the main effects in (p = 0.064). Recommended base model: gs_gp ~ gs_lag1 + gs_lag2, with the t-3 test reported as a finding. At α = 0.15 entry, gs_lag3 is offered as a candidate in Step 4 rather than forced into the base.

**Tweak:** the fixed weights. Choose any alternative (such as 5/4/3) **before** looking at results, or the test means nothing.

## Steps 3–4: Main effects

Forward selection by partial F-test adds age + age², team change, tier and power-play share to the history model, taking adjusted R² from 0.772 to 0.798. Every other candidate adds nothing once history is in.

**Entry rule: partial F-test at α = 0.15.** It's a lenient, established stepwise entry level, so plausible but weaker predictors aren't excluded early, while every step is still a significance test. Adjusted R² is reported at every step but not used to decide: it rises whenever F \> 1 (p ≈ 0.32 for a 1-df term), which would let several noise terms in. Guards against the lenient rule: the backward check in Step 5, a hockey reason for every term, and a holdout comparison with a strict α = 0.05 model in Step 10.

The results table below is from the earlier α = 0.05 run with the three-lag base; rerun it with the two-lag base at α = 0.15.

**Candidates.** Each string is one term, so a factor or a polynomial enters or leaves as a unit (multi-df F-test).

base \<- c("gs_lag1", "gs_lag2", "gs_lag3")  
cands \<- c("toi_3yr", "goals_3yr", "xg_3yr", "shots_3yr", "a1_3yr", "blocks_3yr",  
"net_pen_3yr", "oi_xg_pct_3yr", "oi_corsi_pct_3yr", "oi_fenwick_pct_3yr",  
"pp_share_3yr", "pk_share_3yr", "oz_start_pct_3yr", "gp_3yr",  
"age + I(age^2)", "pos_group", "position", "shoots", "team_tier", "changed_team")

**Step 3 – Screen.** screen_candidates() adds each candidate to the base **on its own** and reports F, p, Δadj R², ΔBIC and ΔPRESS, sorted by ΔBIC. It chooses nothing.

screen_candidates(train, "gs_gp", base, cands)

**Step 4 – Forward selection.** Each round, forward_select() tries every remaining candidate added to the current model and adds the one with the smallest partial F-test p-value, if p \< α. It stops when nothing passes. Run the BIC version beside it and compare.

base \<- c("gs_lag1", "gs_lag2") \# Step 2 base model  
cands \<- c("gs_lag3", cands) \# third season offered as a candidate  
fs \<- forward_select(train, "gs_gp", base, cands, criterion = "F", alpha = 0.15)  
fs05 \<- forward_select(train, "gs_gp", base, cands, criterion = "F", alpha = 0.05) \# strict, for comparison  
fb \<- forward_select(train, "gs_gp", base, cands, criterion = "BIC", min_gain = 2)  
fs\$path; fb\$path  
log_model("main_F", fs\$model, step = "4 main effects", parent = "h_free", note = "forward F, alpha 0.15")  
log_model("main_F05", fs05\$model, step = "4 main effects", parent = "h_free", note = "forward F, alpha 0.05 (strict)")

| Step | Added            | F    | p        | Adj R² | BIC            |
|------|------------------|------|----------|--------|----------------|
| 0    | history (3 lags) | —    | —        | 0.772  | −332.8         |
| 1    | age + age²       | 11.3 | \< 0.001 | 0.783  | −343.0         |
| 2    | changed_team     | 11.9 | \< 0.001 | 0.789  | −348.9         |
| 3    | team_tier        | 6.4  | 0.002    | 0.794  | −349.8         |
| 4    | pp_share_3yr     | 8.2  | 0.004    | 0.798  | −352.1         |
| 5    | oi_xg_pct_3yr    | 4.9  | 0.027    | 0.800  | −351.1 (worse) |

BIC selection stops after step 2. Step 5 passes the F-test but makes BIC worse: a judgment call to make and explain.

**Keeping lag years together**, for any stat with per-season lags (such as goals_lag1–3 from the wide file):

- **Bundle** them as one candidate, so all three enter together on one 3-df test: "goals_lag1 + goals_lag2 + goals_lag3".

- **Unlock** them in order, so an older season can only enter after the newer one:

forward_select(train, "gs_gp", "gs_lag1", c("goals_lag1", "xg_lag1", cands),  
unlocks = list(gs_lag1 = "gs_lag2", gs_lag2 = "gs_lag3",  
goals_lag1 = "goals_lag2", goals_lag2 = "goals_lag3",  
xg_lag1 = "xg_lag2", xg_lag2 = "xg_lag3"))

Tested on the training rows: with unlocking, gs_lag2 entered first (F = 34.2) but gs_lag3 never did, and no goals or xG lag entered. Bundling gave the same main effects as the table above.

## Step 5: Check the selected terms

Three checks confirm that each selected term still earns its place, and show how much the predictors overlap.

prune_terms(train, "gs_gp", fs\$terms) \# drop each term given the others: F, p, Δadj R², ΔBIC  
car::vif(fs\$model) \# overlap among predictors (GVIF for factors)  
coef_path("gs_lag1") \# how last season's weight changes as the model grows

**What to look for**

- prune_terms(): a term whose removal **lowers** BIC is a candidate to drop. Its rows for the history terms just show how much history matters.

- VIF: for factors read GVIF^(1/(2\*Df)); squared values above 5–10 signal a problem. The full kitchen-sink model had VIFs of 9–27 for goals, shots, xG and shooting %.

- coef_path(): last season's coefficient fell from 0.82 alone to 0.59 with older lags. Part of what looked like last season's effect was long-run ability.

**Tweak:** if two on-ice shares end up in the same model, keep the one with the better F-test or BIC, and record the VIF that justified dropping the other.

## Step 6: Interactions and wrongly excluded predictors

Interactions are tested after the main effects, among the selected terms plus variables with a planned hypothesis. The strongest, last season's Game Score × team change, is just short of Bonferroni significance.

**Why after the main effects:** 23 predictors give 253 possible pairs, and an interaction has no clear meaning without its main effects (Week 5 hierarchy). Three-way terms are tested only if planned.

si \<- screen_interactions(train, "gs_gp", fs\$terms,  
vars = c("gs_lag1", "age", "changed_team", "team_tier", "pp_share_3yr", "pos_group"))  
si \# decide on p_adj (Bonferroni) and d_BIC, plus a hockey reason

| Interaction              | F   | p       | Bonferroni p | ΔBIC  |
|--------------------------|-----|---------|--------------|-------|
| gs_lag1 × changed_team   | 8.1 | 0.005   | 0.07         | −2.2  |
| gs_lag1 × age            | 6.0 | 0.015   | 0.22         | −0.1  |
| changed_team × pos_group | 4.3 | 0.038   | 0.57         | +1.6  |
| all others               | —   | \> 0.15 | 1.00         | \> +4 |

The top interaction means a team change costs **better players more**: the slope on last season drops by 0.16 for movers, about −0.07 per game at an average player and −0.17 for a star. It may reflect which players get moved rather than an effect of moving.

**The four regression shapes** (Week 4) for any group × numeric pair:

lm(gs_gp ~ gs_lag1, train) \# one line  
lm(gs_gp ~ gs_lag1 + pos_group, train) \# parallel lines  
lm(gs_gp ~ gs_lag1 + gs_lag1:pos_group, train) \# different slopes, same intercept  
lm(gs_gp ~ gs_lag1 \* pos_group, train) \# separate lines

**Fully automatic alternative:** auto_build() runs main effects, then interactions at α ÷ number of pairs, then a backward check, and logs each step. With 36 pairs (α = 0.0014), no interaction passed. Restrict it to planned pairs with inter_vars:

res \<- auto_build(train, "gs_gp", base, cands, extra_vars = "pos_group",  
inter_vars = c("gs_lag1", "changed_team", "age", "team_tier", "pos_group"))  
res\$path

### Checking for wrongly excluded predictors

One-at-a-time forward selection can miss a predictor in three ways. Each has its own check, all done in this step on the main-effects model.

1.  **It only matters through an interaction.** Include rejected variables with a plausible reason (such as pos_group) in the interaction screen. Test the rejected variable's main effect **plus** the interaction as one block against the model without either: one partial F-test with the combined df. If the block passes, the variable was wrongly excluded.

2.  **Two predictors are useless alone but useful together (suppression).** Test a few planned pairs of excluded predictors as a 2-df block, such as goals and xG. If a pair passes, consider one combined measure instead, such as goals − xG (shooting luck).

3.  **It becomes useful once other terms are in.** After the interactions are settled, re-screen every excluded main effect against the current model with screen_candidates(). Anything now passing at α = 0.15 is reconsidered.

**Keeping it manageable:** test only pairs you could explain, use the Bonferroni-adjusted p-value for anything screened in bulk, keep both main effects with every interaction, and test three-way terms only if planned. Log every test, including the ones that fail; they are the evidence that nothing was missed.

## Step 7: Free lags vs. fixed weights

For each selected stat, test whether separate season-by-season terms fit better than one fixed-weight average. The fixed version is nested in the free version, so a partial F-test applies (same logic as Week 6's ordinal score vs. factor).

- **Free lags:** x_lag1 + x_lag2 + x_lag3, three coefficients.

- **Fixed weights:** I(0.5\*x_lag1 + 0.3\*x_lag2 + 0.1\*x_lag3), one coefficient. The test has 2 df per stat; only the ratio (5 : 3 : 1) is tested, so the weights needn't add to 1.

- p below the threshold → keep separate lags and report the estimated weights. p above it → use the weighted average.

**Order:** one joint test with every selected stat restricted at once (2 × number of stats df), then one test per stat (note multiple testing or use Bonferroni), then re-run the backward check if any stat switches to free lags.

**Before running it:**

- Fix the weight ratio (5:3:1 or 5:3:2) **before** looking at results.

- Add per-season lags for each selected stat from model_data_wide.csv; the 31-column file has them only for Game Score.

- The pooled \_3yr rates weight each season by that player's games, so they are **not nested** in the free-lag model. Compare them with BIC, adjusted R² or the paired t-test, not an F-test.

## Step 8: Assumptions, nonlinearity, transformations, WLS

Check linearity, constant variance and normality on the chosen model, then try the Week 10 remedies if a check fails. If a fix changes which terms matter, return to Step 4.

### Nonlinearity across many predictors

Check curvature only for the **numeric predictors in the chosen model**, not all 23, using a visual screen first and a formal test second.

1.  **Visual screen:** car::crPlots(chosen) gives one residual-plus-component plot per numeric predictor (Week 7). A clear bend away from the straight line is a candidate. For excluded predictors, plot the residuals against each one: a curve there means a curved form might help where the straight-line term failed.

2.  **Formal test:** add I(x^2) for one predictor at a time and run a 1-df partial F-test (Week 6). Loop it with screen_candidates(), using the squared terms as candidates, and use the Bonferroni-adjusted p-value because several are tested.

3.  **Alternatives for skewed predictors:** a log transform of the predictor (Week 10) can fix a bend as well as a square term, and is often easier to interpret.

4.  **Excluded predictors:** offer "x + I(x^2)" as one 2-df block in the Step 6 re-screen, so a predictor that only works curved gets a fair test.

5.  **Keep a curve only with a reason**, as for age² (the aging curve). Report the rest as checked: "no other predictor showed curvature (all p \> …)".

chosen \<- get_model("main_F") \# or the model with an interaction  
  
aug \<- broom::augment(chosen)  
ggplot(aug, aes(.fitted, .resid)) + geom_point(alpha = 0.4) +  
geom_hline(yintercept = 0, linetype = "dashed") + geom_smooth(se = FALSE) \# curvature? funnel?  
ggplot(aug, aes(sample = .std.resid)) + stat_qq() + stat_qq_line() \# normality  
car::crPlots(chosen) \# does a predictor need a curve? (Week 7)

**Remedies (Week 10)**

- **Box-Cox** needs a positive response, and gs_gp goes down to −0.16. Shift it first and say why, or show that no transformation is needed.

MASS::boxcox(update(chosen, I(gs_gp + 0.2) ~ .))

- **Weighted least squares.** A rate from 40 games is noisier than one from 82, so its variance is roughly proportional to 1 ÷ games.

wls \<- update(chosen, weights = gp)  
plot(fitted(wls), rstandard(wls)); abline(h = 0, lty = 2) \# standardized residuals for WLS

**Rules from Week 10:** don't compare WLS and OLS by R² or AIC, because the sums of squares are weighted differently. Nested WLS models can be compared only if they use the same weights. A prediction from a WLS model needs a prediction weight.

## Step 9: Outliers and influence

Follow the Week 8 checklist: leverage, outliers, then influence. Name the players behind the flags, and refit without them rather than deleting them silently.

p \<- length(coef(chosen)); n \<- nobs(chosen)  
  
infl \<- train \|\>  
mutate(lev = hatvalues(chosen), rstu = rstudent(chosen), cooks = cooks.distance(chosen),  
fitted = fitted(chosen)) \|\>  
arrange(desc(cooks))  
  
filter(infl, lev \> 2 \* p / n) \# high leverage: unusual predictor combinations  
filter(infl, abs(rstu) \> 3) \# outliers: unusual given the model  
head(select(infl, name, position, gs_gp, fitted, gs_lag1, gp, lev, rstu, cooks), 10)  
car::avPlots(chosen) \# which players drive each coefficient  
  
\# Sensitivity: refit without the 10 most influential players  
refit \<- update(chosen, data = filter(train, !playerId %in% head(infl\$playerId, 10)))  
cbind(all = coef(chosen), without_top10 = coef(refit))

**What to look for:** an influential player usually has a story (injury season, trade, breakout). If the coefficients barely change without them, say so and keep everyone. If one coefficient flips sign, report both fits.

**Tweak:** the cutoffs (2p/n for leverage, \|rstudent\| \> 3, the top-10 refit). Use whichever the Week 8 slides use, if they differ.

## Steps 10–11: Holdout, final model, projections

The chosen model is scored once on 2025-26, then refit on all 840 rows for the coefficients and intervals in the report.

**Step 10 – Holdout, run once** (eval = FALSE in the notebook until the model is final):

final_formula \<- formula(chosen)  
fit \<- lm(final_formula, data = train)  
pred \<- predict(fit, newdata = test)  
err_model \<- test\$gs_gp - pred  
err_naive \<- test\$gs_gp - test\$gs_lag1  
  
tibble(model = c("chosen", "same as last season"),  
RMSE = c(sqrt(mean(err_model^2)), sqrt(mean(err_naive^2))),  
mean_error = c(mean(err_model), mean(err_naive))) \# mean error \> 0 = under-predicting  
t.test(err_naive^2, err_model^2, paired = TRUE) \# same players, better predictions?

League scoring differs between seasons, so a small average error on 2025-26 is expected; discuss it rather than fix it.

**Step 11 – Final model on all rows**

final \<- update(chosen, data = d) \# add target_season as a factor here if you test it  
broom::tidy(final, conf.int = TRUE) \# coefficients with 95% CIs  
summary(final)\$adj.r.squared

**Projections for 2026-27** need new rows built from the 2023-24 to 2025-26 seasons, with tiers from 2025-26 standings and each player's current team. 02_build_dataset.R doesn't build these yet. Then:

predict(final, newdata = proj_rows, interval = "prediction") \# one player's season: wide  
predict(final, newdata = proj_rows, interval = "confidence") \# average for players like him: narrow

## Results so far and open decisions

On the training rows, the history model explains 77% of the variation, and age, team change, tier and power-play share together raise that to about 80%. Nothing else adds information beyond past Game Score.

**Findings to date** (training rows, 2024-25 targets)

- Regression to the mean: last season's slope alone is 0.82.

- Recent seasons matter most: free weights 0.59 / 0.21 / 0.07, and fixed 5/3/2 fits significantly worse.

- Moving teams: about −0.06 per game on average, larger for better players. Possibly selection, not cause.

- Production, shot and on-ice measures, ice time, handedness and position add nothing once history is in.

**Open decisions**

- [ ] Confirm the base model: gs_lag1 + gs_lag2, with gs_lag3 offered as a candidate.

- [ ] Rerun Step 4 at α = 0.15 with the two-lag base; keep the α = 0.05 model for the holdout comparison.

- [ ] Keep oi_xg_pct_3yr? It passed the F-test (p = 0.027) but made BIC worse in the earlier run.

- [ ] Keep gs_lag1 × changed_team? It's just short of Bonferroni significance (0.07) but improves BIC.

- [ ] Choose the planned interaction pairs and suppression pairs for Step 6.

- [ ] Fix the lag-weight ratio for Step 7 (5:3:1 or 5:3:2) before running it, and add per-season lags for the selected stats.

- [ ] Decide OLS vs. WLS (weights = gp) from the residual plots.

- [ ] Build the 2026-27 projection rows.

- [ ] Verify the four hand-entered bios on NHL.com.

- [ ] Upload the missing course decks (model selection and multicollinearity, correlated errors, Weeks 1–3) and check AIC/BIC and stepwise use against them.

- [ ] Players appearing in both target seasons: run the one-row-per-player sensitivity check for the limitations section.
