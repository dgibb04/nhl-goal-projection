# =============================================================================
# model_log.R
# A simple model log for step-by-step model building.
# Load with: source(here::here("R/model_log.R"))
#
# Every model you want to keep a record of goes through log_model(). The log
#   - keeps each model in memory so later steps can compare against it,
#   - saves each model to output/models/<name>.rds,
#   - keeps one row per model in output/model_log.csv: step, parent, formula,
#     fit statistics, and the partial F-test against its parent model.
# Re-running a chunk replaces that model's entry, so knitting twice never
# creates duplicates.
#
# Use on TRAINING rows only. The 2025-26 holdout is scored separately, once.
# =============================================================================

library(dplyr)
library(purrr)
library(tibble)
library(readr)
library(broom)

log_dir <- here::here("output")
dir.create(file.path(log_dir, "models"), recursive = TRUE, showWarnings = FALSE)

.model_log <- new.env()
.model_log$models <- list()
.model_log$table  <- tibble()

# Leave-one-out residuals, computed exactly from the hat values (Week 7 leverage)
loo_resid <- function(m) resid(m) / (1 - hatvalues(m))

# Is `small` nested in `big`? (same rows, and every term of small is in big)
is_nested <- function(small, big) {
  nobs(small) == nobs(big) &&
    all(attr(terms(small), "term.labels") %in% attr(terms(big), "term.labels"))
}

# -----------------------------------------------------------------------------
# log_model(): record a model
#   name   short unique label, e.g. "m3_age"
#   model  the fitted lm
#   step   which workflow step it belongs to, e.g. "3 main effects"
#   parent name of the model it builds on (for the F-test); NULL for the baseline
#   note   one line on why you fitted it
# -----------------------------------------------------------------------------
log_model <- function(name, model, step = NA_character_, parent = NULL, note = "") {
  s <- summary(model)

  f_stat <- NA_real_; f_df <- NA_real_; f_p <- NA_real_
  if (!is.null(parent)) {
    pm <- .model_log$models[[parent]]
    if (is.null(pm)) stop("Parent model '", parent, "' has not been logged yet")
    if (is_nested(pm, model)) {
      a <- anova(pm, model)
      f_stat <- a$F[2]; f_df <- a$Df[2]; f_p <- a$`Pr(>F)`[2]
    }
  }

  row <- tibble(
    name       = name,
    step       = step,
    parent     = if (is.null(parent)) NA_character_ else parent,
    formula    = deparse1(formula(model)),
    n          = nobs(model),
    n_coef     = length(coef(model)),
    r2         = s$r.squared,
    adj_r2     = s$adj.r.squared,
    sigma      = s$sigma,
    AIC        = AIC(model),
    BIC        = BIC(model),
    loo_rmse   = sqrt(mean(loo_resid(model)^2)),   # leave-one-out prediction error
    F_vs_parent  = f_stat,
    df_vs_parent = f_df,
    p_vs_parent  = f_p,
    note       = note,
    logged_at  = format(Sys.time(), "%Y-%m-%d %H:%M")
  )

  .model_log$models[[name]] <- model
  old <- .model_log$table
  if (nrow(old) > 0) old <- old[old$name != name, ]   # replace if re-run
  .model_log$table <- bind_rows(old, row)

  saveRDS(model, file.path(log_dir, "models", paste0(name, ".rds")))
  write_csv(.model_log$table, file.path(log_dir, "model_log.csv"))
  invisible(model)
}

# -----------------------------------------------------------------------------
# model_table(): the log so far, with changes vs the baseline and vs the parent
# -----------------------------------------------------------------------------
model_table <- function(baseline = NULL) {
  t <- .model_log$table
  if (nrow(t) == 0) return(t)
  if (is.null(baseline)) baseline <- t$name[1]
  b <- filter(t, name == baseline)

  t |>
    left_join(select(t, parent = name, parent_adj_r2 = adj_r2, parent_BIC = BIC),
              by = "parent") |>
    mutate(d_adj_r2_vs_base   = adj_r2 - b$adj_r2,
           d_BIC_vs_base      = BIC    - b$BIC,
           d_adj_r2_vs_parent = adj_r2 - parent_adj_r2,
           d_BIC_vs_parent    = BIC    - parent_BIC) |>
    select(name, step, parent, n_coef, adj_r2, BIC, loo_rmse,
           d_adj_r2_vs_parent, d_BIC_vs_parent, F_vs_parent, p_vs_parent,
           d_adj_r2_vs_base, d_BIC_vs_base, note)
}

# Get a logged model back by name (also works in a new session, from the .rds file)
get_model <- function(name) {
  m <- .model_log$models[[name]]
  if (is.null(m)) m <- readRDS(file.path(log_dir, "models", paste0(name, ".rds")))
  m
}

# Reload the log from disk at the start of a new session
load_model_log <- function() {
  path <- file.path(log_dir, "model_log.csv")
  if (!file.exists(path)) return(invisible(NULL))
  # Read logged_at as text, as log_model() writes it; otherwise readr parses it as a
  # date-time and bind_rows() fails when the next model is logged
  .model_log$table  <- read_csv(path, show_col_types = FALSE,
                                col_types = cols(logged_at = col_character()))
  .model_log$models <- set_names(map(.model_log$table$name, get_model), .model_log$table$name)
  invisible(.model_log$table)
}

# -----------------------------------------------------------------------------
# compare_two(): any two logged models, nested or not
#   - partial F-test if one is nested in the other (Week 4)
#   - paired t-test on squared leave-one-out errors, player by player:
#     "does model B predict the same players better than model A?"
# -----------------------------------------------------------------------------
compare_two <- function(a, b) {
  ma <- get_model(a); mb <- get_model(b)
  stopifnot(nobs(ma) == nobs(mb))

  f <- if (is_nested(ma, mb)) anova(ma, mb) else if (is_nested(mb, ma)) anova(mb, ma) else NULL

  sq_a <- loo_resid(ma)^2; sq_b <- loo_resid(mb)^2
  tt <- t.test(sq_a, sq_b, paired = TRUE)

  list(
    summary = tibble(
      model = c(a, b),
      adj_r2 = c(summary(ma)$adj.r.squared, summary(mb)$adj.r.squared),
      BIC = c(BIC(ma), BIC(mb)),
      loo_rmse = c(sqrt(mean(sq_a)), sqrt(mean(sq_b)))
    ),
    F_test = if (is.null(f)) "Not nested: use BIC / adj R2 / the paired t-test" else f,
    paired_t_test = tibble(
      mean_sq_error_diff = unname(tt$estimate),   # > 0 means b predicts better
      ci_low = tt$conf.int[1], ci_high = tt$conf.int[2],
      t = unname(tt$statistic), p_value = tt$p.value
    )
  )
}

# -----------------------------------------------------------------------------
# coef_path(): how one coefficient changes as the model grows
#   e.g. coef_path("gs_lag1") shows whether last season's weight shrinks when
#   other predictors come in (a sign of overlap / multicollinearity)
# -----------------------------------------------------------------------------
coef_path <- function(pattern) {
  imap_dfr(.model_log$models, function(m, nm) {
    tidy(m, conf.int = TRUE) |>
      filter(grepl(pattern, term)) |>
      mutate(model = nm, .before = 1)
  }) |>
    select(model, term, estimate, std.error, conf.low, conf.high, statistic, p.value)
}
