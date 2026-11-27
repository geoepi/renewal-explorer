# Numerical characterization only. Run from the repository root.
# This script intentionally does not benchmark the full application; it compares
# the existing one-dimensional inference implementation with independent
# references and records seeded result-state behavior.
source(file.path("R", "renewal_model.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

probabilities <- c(0.025, 0.25, 0.50, 0.75, 0.975)

finite_mixture_reference <- function(counts, exposure, prior, background_rate,
                                     probabilities = c(0.025, 0.25, 0.50, 0.75, 0.975)) {
  stopifnot(background_rate > 0, all(counts >= 0), all(counts == floor(counts)))
  coefficients <- 1
  for (i in seq_along(counts)) {
    powers <- 0:as.integer(counts[[i]])
    terms <- choose(counts[[i]], powers) *
      background_rate^(counts[[i]] - powers) * exposure[[i]]^powers
    updated <- numeric(length(coefficients) + length(terms) - 1L)
    for (j in seq_along(coefficients)) {
      for (k in seq_along(terms)) updated[[j + k - 1L]] <- updated[[j + k - 1L]] + coefficients[[j]] * terms[[k]]
    }
    coefficients <- updated
  }
  keep <- is.finite(coefficients) & coefficients > 0
  indices <- which(keep) - 1L
  rate <- prior$rate + sum(exposure)
  log_weights <- log(coefficients[keep]) + lgamma(prior$shape + indices) -
    (prior$shape + indices) * log(rate)
  weights <- exp(log_weights - max(log_weights))
  weights <- weights / sum(weights)
  cdf <- function(value) sum(weights * stats::pgamma(
    value, shape = prior$shape + indices, rate = rate
  ))
  quantile_one <- function(probability) {
    upper <- max(1, stats::qgamma(0.999999, shape = prior$shape + max(indices), rate = rate))
    while (cdf(upper) < probability) upper <- upper * 2
    stats::uniroot(function(value) cdf(value) - probability,
                   interval = c(0, upper), tol = 1e-12)$root
  }
  list(quantiles = vapply(probabilities, quantile_one, numeric(1)),
       indices = indices, weights = weights)
}

high_precision_reference <- function(counts, exposure, prior, background_rate,
                                     probabilities = c(0.025, 0.25, 0.50, 0.75, 0.975)) {
  lower <- -45
  upper <- log(max(10, 40 * (sum(counts) + prior$shape) /
    (sum(exposure) + prior$rate), 40 * prior$shape / prior$rate))
  log_density <- function(z) {
    log_background_posterior_z(z, counts, exposure, prior, background_rate)
  }
  mode <- stats::optimize(function(z) -log_density(z), c(lower, upper))
  peak <- -mode$objective
  density <- function(z) exp(log_density(z) - peak)
  normalizer <- stats::integrate(density, lower = lower, upper = upper,
                                 subdivisions = 2000L, rel.tol = 1e-12,
                                 stop.on.error = FALSE)$value
  cdf <- function(z) stats::integrate(density, lower = lower, upper = z,
                                      subdivisions = 2000L, rel.tol = 1e-12,
                                      stop.on.error = FALSE)$value / normalizer
  quantile_one <- function(probability) exp(stats::uniroot(
    function(z) cdf(z) - probability, interval = c(lower, upper), tol = 1e-10
  )$root)
  vapply(probabilities, quantile_one, numeric(1))
}

prior_a <- gamma_from_mean_sd(1, 1)
prior_b <- gamma_from_mean_sd(0.5, 0.25)
fixtures <- list(
  sparse = list(counts = c(0, 1, 0, 2), exposure = c(0.5, 1.2, 0.2, 0.8), prior = prior_a),
  high_count = list(counts = c(20, 35, 15), exposure = c(12, 14, 10), prior = prior_a),
  shaped_prior = list(counts = c(2, 0, 1), exposure = c(1, 0.5, 1.5), prior = prior_b),
  background_dominant = list(counts = c(5, 4, 7), exposure = c(0.1, 0.2, 0.05), prior = prior_a)
)
backgrounds <- c(near_zero = 1e-8, moderate = 0.2, dominant = 10)
rows <- list()
row_index <- 0L
for (fixture_name in names(fixtures)) {
  fixture <- fixtures[[fixture_name]]
  for (background_name in names(backgrounds)) {
    background_rate <- backgrounds[[background_name]]
    reference <- finite_mixture_reference(
      fixture$counts, fixture$exposure, fixture$prior, background_rate
    )
    fitted <- positive_background_posterior(
      fixture$counts, fixture$exposure, fixture$prior,
      background_rate = background_rate, grid_size = 1024L
    )
    row_index <- row_index + 1L
    rows[[row_index]] <- data.frame(
      fixture = fixture_name,
      background = background_name,
      status = fitted$status,
      max_abs_quantile_error = max(abs(fitted$quantiles - reference$quantiles)),
      mean_abs_quantile_error = mean(abs(fitted$quantiles - reference$quantiles)),
      stringsAsFactors = FALSE
    )
  }
}
mixture_results <- do.call(rbind, rows)
assert(all(is.finite(mixture_results$max_abs_quantile_error)),
       "finite-mixture comparison produced nonfinite errors")

# Independent higher-precision quadrature checks on representative small-count
# and background-dominant fixtures.
high_precision_cases <- list(
  sparse_moderate = list(fixture = fixtures$sparse, background = 0.2),
  shaped_near_zero = list(fixture = fixtures$shaped_prior, background = 1e-8),
  dominant_background = list(fixture = fixtures$background_dominant, background = 10)
)
precision_rows <- lapply(names(high_precision_cases), function(name) {
  case <- high_precision_cases[[name]]
  fitted <- positive_background_posterior(
    case$fixture$counts, case$fixture$exposure, case$fixture$prior,
    background_rate = case$background, grid_size = 1024L
  )
  reference <- high_precision_reference(
    case$fixture$counts, case$fixture$exposure, case$fixture$prior,
    background_rate = case$background
  )
  data.frame(case = name, status = fitted$status,
             max_abs_quantile_error = max(abs(fitted$quantiles - reference)),
             stringsAsFactors = FALSE)
})
precision_results <- do.call(rbind, precision_rows)
assert(all(is.finite(precision_results$max_abs_quantile_error)),
       "higher-precision comparison produced nonfinite errors")

# Pure-renewal analytical reference and the zero-exposure/prior-only state.
pure_counts <- c(2, 1, 3)
pure_exposure <- c(1.5, 2, 1)
pure_posterior <- pure_renewal_posterior(pure_counts, pure_exposure, prior_a)
pure_quantiles <- stats::qgamma(probabilities, pure_posterior$shape, pure_posterior$rate)
assert(pure_posterior$status == "estimated", "pure-renewal reference was not estimated")
assert(isTRUE(all.equal(pure_posterior$shape, prior_a$shape + sum(pure_counts))),
       "pure-renewal analytical shape changed")
assert(isTRUE(all.equal(pure_posterior$rate, prior_a$rate + sum(pure_exposure))),
       "pure-renewal analytical rate changed")
prior_only <- positive_background_posterior(c(0, 0), c(0, 0), prior_a, 0.2)
assert(prior_only$status == "prior-only", "positive-background prior-only state changed")

# Seeded Monte Carlo result-state checks at several simulation sizes. These are
# stability/state checks, not elapsed-time benchmarks.
state_rows <- list()
state_index <- 0L
for (n_sim in c(20L, 50L, 100L)) {
  pure_run <- run_demo_analysis(seed = 2026L, n_sim = n_sim, background_rate = 0)
  state_index <- state_index + 1L
  state_rows[[state_index]] <- data.frame(
    scenario = "renewal", n_sim = n_sim,
    incompatible_trajectories = sum(pure_run$rolling$status$n_incompatible),
    withheld_windows = sum(pure_run$rolling$status$summary_withheld),
    withheld_forecast = any(pure_run$forecast$summary$status == "withheld"),
    stringsAsFactors = FALSE
  )
  quiet_run <- run_demo_analysis(seed = 2026L, n_sim = n_sim,
                                 scenario = "quiet_restart", background_rate = 0.08)
  state_index <- state_index + 1L
  state_rows[[state_index]] <- data.frame(
    scenario = "quiet_restart_background", n_sim = n_sim,
    incompatible_trajectories = sum(quiet_run$rolling$status$n_incompatible),
    withheld_windows = sum(quiet_run$rolling$status$summary_withheld),
    withheld_forecast = any(quiet_run$forecast$summary$status == "withheld"),
    stringsAsFactors = FALSE
  )
}
state_results <- do.call(rbind, state_rows)

cat("Numerical characterization passed\n")
cat("software: R", as.character(getRversion()), "\n")
cat("finite-mixture comparisons:\n")
print(mixture_results, row.names = FALSE)
cat("higher-precision comparisons:\n")
print(precision_results, row.names = FALSE)
cat("pure-renewal analytical quantiles:", paste(format(pure_quantiles, digits = 8), collapse = ", "), "\n")
cat("Monte Carlo result-state checks:\n")
print(state_results, row.names = FALSE)
