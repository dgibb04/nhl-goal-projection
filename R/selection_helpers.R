# =============================================================================
# selection_helpers.R
# Reusable functions for screening and selecting predictors with lm().
# Load with: source(here::here("R/selection_helpers.R"))
#
# Every function takes model TERMS as text (e.g. "age + I(age^2)" or "team_tier"),
# so a factor or a polynomial is added or dropped as one unit, never split apart.
# Run these on the TRAINING rows only.
# =============================================================================

library(dplyr)
library(purrr)
library(tibble)

# Build a formula from a response and a vector of term strings
make_formula <- function(response, terms) {
  rhs <- if (length(terms) == 0) "1" else paste(terms, collapse = " + ")
  as.formula(paste(response, "~", rhs))
}

# Leave-one-out prediction error, computed exactly from the hat values (no refitting)
press <- function(m) sum((resid(m) / (1 - hatvalues(m)))^2)

# Fit statistics for one model
model_stats <- function(m) {
  s <- summary(m)
  tibble(adj_r2 = s$adj.r.squared, sigma = s$sigma,
         AIC = AIC(m), BIC = BIC(m), PRESS = press(m), n_coef = length(coef(m)))
}

# -----------------------------------------------------------------------------
# screen_candidates(): add each candidate to the base model ONE AT A TIME.
# Answers: "Given what is already in the model, does this term help?"
# -----------------------------------------------------------------------------
screen_candidates <- function(data, response, base_terms, candidates) {
  base   <- lm(make_formula(response, base_terms), data = data)
  base_s <- model_stats(base)

  map_dfr(candidates, function(term) {
    m <- lm(make_formula(response, c(base_terms, term)), data = data)
    f <- anova(base, m)                                   # partial F-test
    s <- model_stats(m)
    tibble(term       = term,
           df_added   = f$Df[2],
           F          = f$F[2],
           p_value    = f$`Pr(>F)`[2],
           d_adj_r2   = s$adj_r2 - base_s$adj_r2,         # > 0 means it helps
           d_BIC      = s$BIC    - base_s$BIC,            # < 0 means it helps
           d_PRESS    = s$PRESS  - base_s$PRESS)          # < 0 means better prediction
  }) |>
    arrange(d_BIC)
}

# -----------------------------------------------------------------------------
# prune_terms(): drop each term from the model ONE AT A TIME.
# Answers: "Given everything else, is this term still pulling its weight?"
# -----------------------------------------------------------------------------
prune_terms <- function(data, response, terms) {
  full   <- lm(make_formula(response, terms), data = data)
  full_s <- model_stats(full)

  map_dfr(terms, function(term) {
    m <- lm(make_formula(response, setdiff(terms, term)), data = data)
    f <- anova(m, full)
    s <- model_stats(m)
    tibble(term     = term,
           F        = f$F[2],
           p_value  = f$`Pr(>F)`[2],
           d_adj_r2 = s$adj_r2 - full_s$adj_r2,   # < 0 means dropping it hurts (keep it)
           d_BIC    = s$BIC    - full_s$BIC)      # < 0 means dropping it helps (drop it)
  }) |>
    arrange(desc(d_BIC))                          # most important terms first
}

# -----------------------------------------------------------------------------
# forward_select(): start from the base model and repeatedly add the most useful
# term, stopping when nothing passes the rule.
#   criterion = "F"      add the term with the smallest partial F-test p-value,
#                        if p < alpha (Week 4 partial F-test)
#               "AIC"    add the term that lowers AIC most, if by >= min_gain
#               "BIC"    add the term that lowers BIC most, if by >= min_gain
#               "adj_r2" add the term that raises adjusted R2 most, if by >= min_gain
#               "PRESS"  add the term that lowers leave-one-out error most
# Returns the path (the order terms entered, with the test at each step) and the
# final model.
# -----------------------------------------------------------------------------
forward_select <- function(data, response, base_terms, candidates,
                           criterion = "F", alpha = 0.05, min_gain = 2) {
  current   <- base_terms
  remaining <- candidates
  cur_model <- lm(make_formula(response, current), data = data)
  path <- tibble(step = 0, added = "(base)", df = NA_real_, F = NA_real_,
                 p_value = NA_real_, adj_r2 = summary(cur_model)$adj.r.squared,
                 AIC = AIC(cur_model), BIC = BIC(cur_model))

  repeat {
    if (length(remaining) == 0) break
    trials <- map_dfr(remaining, function(term) {
      m <- lm(make_formula(response, c(current, term)), data = data)
      a <- anova(cur_model, m)
      tibble(term = term, df = a$Df[2], F = a$F[2], p_value = a$`Pr(>F)`[2],
             adj_r2 = summary(m)$adj.r.squared, AIC = AIC(m), BIC = BIC(m),
             PRESS = press(m))
    })

    if (criterion == "F") {
      best <- slice_min(trials, p_value, n = 1, with_ties = FALSE)
      if (best$p_value >= alpha) break
    } else if (criterion == "AIC") {
      best <- slice_min(trials, AIC, n = 1, with_ties = FALSE)
      if (AIC(cur_model) - best$AIC < min_gain) break
    } else if (criterion == "BIC") {
      best <- slice_min(trials, BIC, n = 1, with_ties = FALSE)
      if (BIC(cur_model) - best$BIC < min_gain) break
    } else if (criterion == "adj_r2") {
      best <- slice_max(trials, adj_r2, n = 1, with_ties = FALSE)
      if (best$adj_r2 - summary(cur_model)$adj.r.squared < min_gain) break
    } else {
      best <- slice_min(trials, PRESS, n = 1, with_ties = FALSE)
      if (press(cur_model) - best$PRESS <= 0) break
    }

    current   <- c(current, best$term)
    remaining <- setdiff(remaining, best$term)
    cur_model <- lm(make_formula(response, current), data = data)
    path <- add_row(path, step = nrow(path), added = best$term, df = best$df,
                    F = best$F, p_value = best$p_value,
                    adj_r2 = best$adj_r2, AIC = best$AIC, BIC = best$BIC)
  }

  list(terms = current, path = path, model = cur_model)
}

# -----------------------------------------------------------------------------
# screen_interactions(): add each two-way interaction ONE AT A TIME to a
# main-effects model, and test it with a partial F-test.
#   vars     variables to pair up (usually the selected main effects plus any
#            variable you have a specific interaction hypothesis about)
#   Main effects needed by an interaction are added with it, so the model always
#   respects hierarchy (Week 5).
#   p_adj    Bonferroni-adjusted p-value: testing many pairs means some will look
#            significant by chance, so use p_adj (or d_BIC < 0) to decide.
# -----------------------------------------------------------------------------
screen_interactions <- function(data, response, main_terms, vars) {
  base  <- lm(make_formula(response, main_terms), data = data)
  pairs <- combn(vars, 2, simplify = FALSE)

  res <- map_dfr(pairs, function(v) {
    inter <- paste(v, collapse = ":")
    needed <- setdiff(v, attr(terms(base), "term.labels"))   # hierarchy: add missing main effects
    m0 <- if (length(needed)) lm(make_formula(response, c(main_terms, needed)), data = data) else base
    m1 <- lm(make_formula(response, c(main_terms, needed, inter)), data = data)
    a  <- anova(m0, m1)
    tibble(interaction = inter,
           main_effects_added = paste(needed, collapse = ", "),
           df = a$Df[2], F = a$F[2], p_value = a$`Pr(>F)`[2],
           d_adj_r2 = summary(m1)$adj.r.squared - summary(m0)$adj.r.squared,
           d_BIC = BIC(m1) - BIC(m0))
  })

  res |>
    mutate(p_adj = pmin(1, p_value * n())) |>             # Bonferroni across all pairs tested
    arrange(p_value)
}
