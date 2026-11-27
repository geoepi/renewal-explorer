# Focused background-state verification. Run from the repository root with Rscript.
source(file.path("R", "renewal_model.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

# A zero background rate is exactly the existing pure-renewal path.
pure_a <- run_demo_analysis(seed = 2026L, n_sim = 6L, background_rate = 0)
pure_b <- run_demo_analysis(seed = 2026L, n_sim = 6L)
assert(identical(pure_a$rolling$paths, pure_b$rolling$paths),
       "background rate zero changed multiplier paths")
assert(identical(pure_a$forecast$paths, pure_b$forecast$paths),
       "background rate zero changed forecast paths")

# Positive-background quadrature is finite and approaches the conjugate
# pure-renewal reference as q approaches zero.
prior <- gamma_from_mean_sd(1, 1)
counts <- c(2, 1, 3)
exposure <- c(1.5, 2, 1)
pure_reference <- pure_renewal_posterior(counts, exposure, prior)
near_zero <- positive_background_posterior(
  counts, exposure, prior, background_rate = 1e-8, grid_size = 384L
)
assert(near_zero$status == "estimated", "near-zero background fit failed")
assert(all(is.finite(near_zero$quantiles)), "quadrature quantiles are not finite")
pure_quantiles <- stats::qgamma(c(0.025, 0.25, 0.50, 0.75, 0.975),
                                shape = pure_reference$shape,
                                rate = pure_reference$rate)
assert(max(abs(near_zero$quantiles - pure_quantiles)) < 0.05,
       "near-zero background does not agree with pure-renewal reference")

# A quiet, completely reported history is structurally zero under pure renewal,
# while a positive background can restart the process from the same history.
quiet_zero <- run_demo_analysis(seed = 2026L, n_sim = 20L,
                                scenario = "quiet_restart", background_rate = 0)
quiet_background <- run_demo_analysis(seed = 2026L, n_sim = 20L,
                                      scenario = "quiet_restart", background_rate = 0.08)
assert("structural-zero" %in% quiet_zero$forecast$summary$status,
       "pure renewal quiet-period forecast was not labelled structural-zero")
assert(any(quiet_background$forecast$paths > 0, na.rm = TRUE),
       "positive background did not permit restart after a quiet period")
assert("prior-only" %in% quiet_background$forecast$summary$status,
       "quiet-period background forecast did not expose prior-only state")

# A single incompatible trajectory withholds only its affected window; a later
# compatible origin remains available.
weights <- data.frame(renewal_lag = 1L, probability = 1)
dates <- as.Date("2026-01-01") + 0:2
completed <- matrix(c(0, 1, 0), nrow = 1L)
rolling <- estimate_rolling_multiplier(
  completed, dates, weights, window_days = 1L,
  prior_mean = 1, prior_sd = 1, seed = 4L, background_rate = 0
)
assert(rolling$status$summary_withheld[1], "incompatible window was not withheld")
assert(!rolling$status$summary_withheld[2], "later compatible window was incorrectly withheld")
forecast <- forecast_from_origin(
  completed, dates, weights, rolling$paths, horizon = 2L,
  as_of = dates[3], origin_status = rolling$status[2, , drop = FALSE], seed = 4L
)
assert(all(is.finite(forecast$paths)), "compatible later origin did not forecast")

# Diagnostic columns are explicit even when no failures occur in this fixture.
assert(all(c("n_numerical_failure", "fraction_numerical_failure",
             "summary_withheld") %in% names(rolling$status)),
       "numerical-failure diagnostics are missing")
assert(is.logical(rolling$numerical_failure),
       "numerical-failure trajectory state is not retained")

cat("Background-state verification passed\n")
cat("pure_windows:", nrow(pure_a$rolling$summary),
    "quiet_background_nonzero_forecasts:", sum(quiet_background$forecast$paths > 0, na.rm = TRUE),
    "incompatible_window_count:", sum(rolling$status$summary_withheld), "\n")
