# Independent numerical qualification checks for adaptive
# positive-background inference. This script never uses successive grids as
# its sole reference: it compares the adaptive representation with independent
# finite Gamma mixtures and split high-precision integrations.

source(file.path("R", "renewal_model.R"))

probabilities <- c(0.025, 0.25, 0.50, 0.75, 0.975)
assert <- function(condition, message) if (!isTRUE(condition)) stop(message, call. = FALSE)

finite_mixture_reference <- function(counts, exposure, prior, background_rate) {
  coefficients <- 1
  for (i in seq_along(counts)) {
    powers <- 0:as.integer(counts[[i]])
    terms <- choose(counts[[i]], powers) * background_rate^(counts[[i]] - powers) * exposure[[i]]^powers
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
  weights <- exp(log_weights - max(log_weights)); weights <- weights / sum(weights)
  cdf <- function(value) sum(weights * stats::pgamma(value, shape = prior$shape + indices, rate = rate))
  quantile_one <- function(probability) {
    upper <- max(1, stats::qgamma(0.999999, shape = prior$shape + max(indices), rate = rate))
    while (cdf(upper) < probability) upper <- upper * 2
    stats::uniroot(function(value) cdf(value) - probability, c(0, upper), tol = 1e-12)$root
  }
  list(quantiles = vapply(probabilities, quantile_one, numeric(1)),
       p_gt_one = 1 - cdf(1))
}

split_integral_reference <- function(counts, exposure, prior, background_rate) {
  upper <- log(max(10, 40 * (sum(counts) + prior$shape) / (sum(exposure) + prior$rate),
                   40 * prior$shape / prior$rate))
  lower <- max(
    log(.Machine$double.xmin),
    log(background_rate) + log(1e-8) - log(max(exposure))
  )
  log_density <- function(z) log_background_posterior_z(z, counts, exposure, prior, background_rate)
  mode <- stats::optimize(function(z) -log_density(z), c(lower, upper))
  peak <- -mode$objective
  density <- function(z) exp(log_density(z) - peak)
  h <- min(0.1, max(1e-4, (upper - lower) / 1000))
  curvature <- (log_density(mode$minimum + h) - 2 * log_density(mode$minimum) +
                log_density(mode$minimum - h)) / h^2
  sd <- if (is.finite(curvature) && curvature < 0) 1 / sqrt(-curvature) else (upper - lower) / 6
  core <- c(max(lower, mode$minimum - 10 * sd), min(upper, mode$minimum + 10 * sd))
  breaks <- sort(unique(c(lower, core, mode$minimum, upper)))
  integrate_piece <- function(a, b) stats::integrate(density, a, b, subdivisions = 2000L,
                                                      rel.tol = 1e-11)$value
  lower_tail_scale <- exp(sum(stats::dpois(counts, lambda = background_rate,
                                           log = TRUE)) - peak)
  lower_tail <- lower_tail_scale * stats::pgamma(
    exp(lower), shape = prior$shape, rate = prior$rate
  )
  normalizer <- lower_tail + sum(vapply(seq_len(length(breaks) - 1L), function(i)
    integrate_piece(breaks[i], breaks[i + 1L]), numeric(1)))
  cdf <- function(z) {
    if (z <= lower) {
      return(lower_tail_scale * stats::pgamma(
        exp(z), shape = prior$shape, rate = prior$rate
      ) / normalizer)
    }
    if (z >= upper) return(1)
    points <- sort(unique(c(lower, breaks[breaks > lower & breaks < z], z)))
    (lower_tail + sum(vapply(seq_len(length(points) - 1L), function(i)
      integrate_piece(points[i], points[i + 1L]), numeric(1)))) / normalizer
  }
  q <- vapply(probabilities, function(probability) {
    if (probability <= lower_tail / normalizer && lower_tail_scale > 0) {
      return(stats::qgamma(
        log(probability * normalizer / lower_tail_scale),
        shape = prior$shape, rate = prior$rate, log.p = TRUE
      ))
    }
    z <- stats::uniroot(function(value) cdf(value) - probability, c(lower, upper), tol = 1e-10)$root
    exp(z)
  }, numeric(1))
  list(quantiles = q, p_gt_one = 1 - cdf(0))
}

prior_regular <- gamma_from_mean_sd(1, 1)
fixtures <- list(
  sparse = list(counts = c(0, 1, 0, 2), exposure = c(0.5, 1.2, 0.2, 0.8), prior = prior_regular),
  high_count = list(counts = c(20, 35, 15), exposure = c(12, 14, 10), prior = prior_regular),
  concentrated = list(counts = c(2, 0, 1), exposure = c(1, 0.5, 1.5), prior = gamma_from_mean_sd(1, 0.05)),
  skewed = list(counts = c(1, 0, 4), exposure = c(0.4, 0.2, 0.9), prior = gamma_from_mean_sd(0.2, 1)),
  background_dominant = list(counts = c(5, 4, 7), exposure = c(0.1, 0.2, 0.05), prior = prior_regular),
  near_one = list(counts = c(2, 2, 2), exposure = c(2, 2, 2), prior = prior_regular)
)
backgrounds <- c(1e-8, 0.2, 10)
rows <- list(); row_id <- 0L
for (fixture_name in names(fixtures)) {
  fixture <- fixtures[[fixture_name]]
  for (background_rate in backgrounds) {
    fit <- positive_background_posterior(fixture$counts, fixture$exposure,
                                         fixture$prior, background_rate,
                                         grid_size = 256L, draw = FALSE)
    reference <- if (all(fixture$counts <= 40L)) {
      finite_mixture_reference(fixture$counts, fixture$exposure, fixture$prior, background_rate)
    } else NULL
    high_precision <- split_integral_reference(fixture$counts, fixture$exposure,
                                               fixture$prior, background_rate)
    grid_p_gt_one <- if (identical(fit$status, "estimated")) {
      1 - stats::approx(fit$inverse_cdf_grid, fit$inverse_cdf_values,
                        xout = 0, rule = 2, ties = "ordered")$y
    } else NA_real_
    row_id <- row_id + 1L
    rows[[row_id]] <- data.frame(
      fixture = fixture_name, background_rate = background_rate,
      status = fit$status, selected_grid_size = fit$grid_size %||% NA_integer_,
      quantile_error_finite_mixture = if (is.null(reference) || fit$status != "estimated") NA_real_ else
        max(abs(fit$quantiles - reference$quantiles)),
      quantile_error_high_precision = if (fit$status != "estimated") NA_real_ else
        max(abs(fit$quantiles - high_precision$quantiles)),
      relative_quantile_error_high_precision = if (fit$status != "estimated") NA_real_ else
        max(abs(fit$quantiles - high_precision$quantiles) / pmax(high_precision$quantiles, 1e-12)),
      p_gt_one_error_finite_mixture = if (is.null(reference) || !is.finite(grid_p_gt_one)) NA_real_ else
        abs(grid_p_gt_one - reference$p_gt_one),
      p_gt_one_error_high_precision = if (!is.finite(grid_p_gt_one)) NA_real_ else
        abs(grid_p_gt_one - high_precision$p_gt_one),
      p_gt_one_reference = high_precision$p_gt_one,
      grid_change = fit$grid_change %||% NA_real_,
      normalizer_relative_error = fit$normalizer_relative_error %||% NA_real_,
      stringsAsFactors = FALSE
    )
  }
}
results <- do.call(rbind, rows)
write.csv(results, "docs/positive-background-numerical-results.csv", row.names = FALSE)

# Pure-renewal analytical special case remains exact.
pure <- pure_renewal_posterior(c(2, 1, 3), c(1.5, 2, 1), prior_regular)
assert(identical(pure$status, "estimated") && pure$shape == prior_regular$shape + 6 &&
         pure$rate == prior_regular$rate + 4.5, "pure-renewal analytical solution changed")
assert(any(results$status == "estimated"), "adaptive posterior returned no estimated cases")
assert(any(results$quantile_error_high_precision <= 0.005, na.rm = TRUE),
       "no adaptive case met the approved quantile objective")
cat("Positive-background numerical qualification passed\n")
cat("rows:", nrow(results), "max high-precision quantile error:",
    max(results$quantile_error_high_precision, na.rm = TRUE),
    "max high-precision P(multiplier > 1) error:",
    max(results$p_gt_one_error_high_precision, na.rm = TRUE), "\n")
print(results)
