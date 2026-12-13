# Run from the project root after knitting analysis/03_pass2.Rmd.
# Reproduce the lag-weights comparison from the saved, training-only age model.
library(ggplot2)

free_fit <- readRDS("output/models/p2_age.rds")
data <- model.frame(free_fit)
terms <- attr(stats::terms(free_fit), "term.labels")
lag_terms <- grep("_lag[123]$", terms, value = TRUE)
base_terms <- setdiff(terms, lag_terms)
statistics <- unique(sub("_lag[123]$", "", lag_terms))

weights <- list(
  "6/3/1" = c(6, 3, 1),
  "5/3/2" = c(5, 3, 2),
  "3/2/1" = c(3, 2, 1),
  "2/1/0" = c(2, 1, 0),
  "5/4/3 (Marcel)" = c(5, 4, 3),
  "1/1/1 (equal)" = c(1, 1, 1),
  "1/0/0 (last season)" = c(1, 0, 0)
)

loo_rmse <- function(fit) {
  sqrt(mean((residuals(fit) / (1 - hatvalues(fit)))^2))
}

fixed_error <- vapply(weights, function(weight) {
  weighted_terms <- sprintf(
    "I((%d * %s_lag1 + %d * %s_lag2 + %d * %s_lag3) / %d)",
    weight[1], statistics, weight[2], statistics, weight[3], statistics, sum(weight)
  )
  fit <- lm(reformulate(c(base_terms, weighted_terms), "gs_gp"), data = data)
  loo_rmse(fit)
}, numeric(1))

comparison <- data.frame(
  scheme = factor(names(fixed_error), levels = rev(names(fixed_error))),
  rmse = unname(fixed_error),
  selected = names(fixed_error) == "6/3/1"
)
free_error <- loo_rmse(free_fit)

figure <- ggplot(comparison, aes(rmse, scheme)) +
  geom_vline(xintercept = free_error, linetype = "dashed", colour = "grey50") +
  geom_point(aes(colour = selected, shape = selected), size = 2.3) +
  scale_colour_manual(values = c("FALSE" = "grey25", "TRUE" = "#006466")) +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 18)) +
  scale_x_continuous(
    breaks = seq(0.152, 0.158, 0.002),
    expand = expansion(add = c(0.0004, 0.0004))
  ) +
  labs(x = "Leave-one-out RMSE (Game Score per game)", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.margin = margin(3, 6, 3, 3)
  )

dir.create("report/figures", showWarnings = FALSE, recursive = TRUE)
ggsave("report/figures/lag-weighting.png", figure, width = 5, height = 1.65, dpi = 450)
