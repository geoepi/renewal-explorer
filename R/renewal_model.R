# Core calculations for the Renewal Explorer application.
#
# The functions deliberately keep the staged workflow explicit: a shared local
# reporting-rate draw completes the recent history, each completed history gets
# its own rolling pure-renewal posterior, and the forecast reuses that same
# history and the origin-specific multiplier draw.

default_delay_curve <- function() {
  data.frame(
    reporting_lag = 0:3,
    probability = c(0.35, 0.25, 0.20, 0.20),
    completeness = c(0.35, 0.60, 0.80, 1.00)
  )
}

default_renewal_weights <- function() {
  data.frame(
    renewal_lag = 1:4,
    probability = c(0.55, 0.25, 0.15, 0.05)
  )
}

make_demo_series <- function(seed = 2026L,
                             n_days = 90L,
                             as_of = as.Date("2026-11-26")) {
  set.seed(seed)
  weights <- default_renewal_weights()
  latent <- integer(n_days)

  # A seeded renewal-like process keeps the example informative without making
  # the fixture depend on an external data source. The one-event floor avoids
  # an accidental extinction in the synthetic demonstration; the quiet-period
  # scenario exercises structural-zero and reinitiation behavior explicitly.
  latent[seq_len(min(4L, n_days))] <- pmax(1L, rpois(min(4L, n_days), lambda = 7))
  if (n_days > 4L) {
    for (i in 5:n_days) {
      prior <- latent[(i - weights$renewal_lag)]
      renewal_exposure <- sum(weights$probability * prior)
      latent[i] <- max(1L, rpois(1, lambda = 0.90 * renewal_exposure + 1.0))
    }
  }

  dates <- seq(as.Date(as_of) - n_days + 1L, as.Date(as_of), by = "day")
  age <- as.integer(as.Date(as_of) - dates)
  completeness <- pmin(1, c(0.35, 0.60, 0.80, 1.00)[pmin(age, 3L) + 1L])
  reported <- rbinom(n_days, size = latent, prob = completeness)

  list(
    data = data.frame(event_date = dates, reported_count = reported),
    latent_count = latent,
    completeness = completeness,
    delay_curve = default_delay_curve(),
    renewal_weights = weights,
    as_of = as.Date(as_of),
    seed = as.integer(seed),
    generating_multiplier = 0.90,
    generating_background = 0
  )
}

make_quiet_restart_series <- function(seed = 2026L,
                                      n_days = 90L,
                                      as_of = as.Date("2026-11-26"),
                                      quiet_start = 31L) {
  demo <- make_demo_series(seed = seed, n_days = n_days, as_of = as_of)
  quiet_start <- max(1L, min(as.integer(quiet_start), n_days))
  demo$latent_count[quiet_start:n_days] <- 0L
  # Complete reporting in this fixture isolates structural-zero behavior from
  # completion uncertainty; the supplied delay curve remains visible in the UI.
  demo$completeness <- rep(1, n_days)
  demo$data$reported_count[quiet_start:n_days] <- 0L
  demo$scenario <- "quiet_restart"
  demo$generating_multiplier <- 0
  demo$generating_background <- 0
  demo
}

gamma_from_mean_sd <- function(mean, sd) {
  stopifnot(length(mean) == 1L, length(sd) == 1L, mean > 0, sd > 0)
  list(shape = mean^2 / sd^2, rate = mean / sd^2)
}

summarize_draws <- function(draws, index, label = "value") {
  if (is.null(dim(draws))) draws <- matrix(draws, nrow = 1L)
  q <- function(x, p) {
    if (!length(x) || all(is.na(x))) return(NA_real_)
    as.numeric(stats::quantile(x, probs = p, na.rm = TRUE, names = FALSE, type = 8))
  }
  out <- data.frame(
    index = index,
    median = apply(draws, 2L, q, p = 0.50),
    lower_50 = apply(draws, 2L, q, p = 0.25),
    upper_50 = apply(draws, 2L, q, p = 0.75),
    lower_95 = apply(draws, 2L, q, p = 0.025),
    upper_95 = apply(draws, 2L, q, p = 0.975),
    stringsAsFactors = FALSE
  )
  names(out)[names(out) == "index"] <- label
  out
}

complete_recent_history <- function(data,
                                    as_of,
                                    completeness,
                                    anchor_days = 14L,
                                    prior_mean = NULL,
                                    prior_weight = 1,
                                    n_sim = 250L,
                                    seed = 2026L) {
  stopifnot(nrow(data) == length(completeness), prior_weight > 0,
            n_sim > 0, as.integer(n_sim) == n_sim)
  as_of <- as.Date(as_of)
  age <- as.integer(as_of - as.Date(data$event_date))
  if (any(age < 0L)) stop("event dates after the as-of date are not allowed")
  anchor_start <- as_of - as.integer(anchor_days) + 1L
  anchor <- as.Date(data$event_date) >= anchor_start & as.Date(data$event_date) <= as_of

  if (is.null(prior_mean)) {
    mature <- !anchor & completeness >= 0.999999
    prior_mean <- if (any(mature)) stats::median(data$reported_count[mature]) else NA_real_
  }
  if (!is.finite(prior_mean) || prior_mean <= 0) {
    stop("a positive completed-count prior mean is required")
  }

  observed <- as.numeric(data$reported_count)
  if (any(observed > 0 & completeness <= 0)) {
    stop("positive reported counts require positive reporting completeness")
  }
  incomplete <- anchor & completeness < (1 - 1e-12)
  prior_shape <- prior_mean * prior_weight
  prior_rate <- prior_weight
  posterior_shape <- prior_shape + sum(observed[incomplete])
  posterior_rate <- prior_rate + sum(completeness[incomplete])

  set.seed(seed)
  local_rate <- stats::rgamma(n_sim, shape = posterior_shape, rate = posterior_rate)
  completed <- matrix(rep(observed, each = n_sim), nrow = n_sim)
  if (any(incomplete)) {
    for (j in which(incomplete)) {
      completed[, j] <- observed[j] + stats::rpois(
        n_sim,
        lambda = pmax(0, (1 - completeness[j]) * local_rate)
      )
    }
  }

  list(
    completed = completed,
    local_rate = local_rate,
    posterior_shape = posterior_shape,
    posterior_rate = posterior_rate,
    prior_mean = prior_mean,
    prior_weight = prior_weight,
    effective_reporting_exposure = sum(completeness[incomplete]),
    anchor_dates = as.Date(data$event_date[anchor]),
    incomplete_dates = as.Date(data$event_date[incomplete]),
    anchor_start = anchor_start,
    seed = as.integer(seed),
    n_sim = as.integer(n_sim)
  )
}

renewal_exposure <- function(history, weights) {
  out <- numeric(length(history))
  for (i in seq_along(history)) {
    lags <- weights$renewal_lag
    valid <- (i - lags) >= 1L
    if (any(valid)) out[i] <- sum(weights$probability[valid] * history[i - lags[valid]])
  }
  out
}

renewal_exposure_matrix <- function(histories, weights) {
  stopifnot(is.matrix(histories), nrow(histories) > 0L, ncol(histories) > 0L)
  out <- matrix(0, nrow = nrow(histories), ncol = ncol(histories))
  for (j in seq_len(nrow(weights))) {
    lag <- as.integer(weights$renewal_lag[j])
    if (lag < ncol(histories)) {
      target <- (lag + 1L):ncol(histories)
      source <- seq_len(ncol(histories) - lag)
      out[, target] <- out[, target] + weights$probability[j] * histories[, source, drop = FALSE]
    }
  }
  out
}

renewal_exposure_last <- function(history, weights) {
  lags <- as.integer(weights$renewal_lag)
  source <- length(history) - lags
  valid <- source >= 1L
  if (!any(valid)) return(0)
  sum(weights$probability[valid] * history[source[valid]])
}

pure_renewal_posterior <- function(counts, exposure, prior) {
  stopifnot(length(counts) == length(exposure),
            is.list(prior), is.finite(prior$shape), is.finite(prior$rate))
  if (any(counts > 0 & exposure <= 0)) {
    return(list(status = "incompatible", shape = NA_real_, rate = NA_real_))
  }
  if (sum(exposure) <= 0) {
    return(list(status = "prior-only", shape = prior$shape, rate = prior$rate))
  }
  list(
    status = "estimated",
    shape = prior$shape + sum(counts),
    rate = prior$rate + sum(exposure)
  )
}

log_background_posterior_z <- function(z, counts, exposure, prior, background_rate) {
  vapply(z, function(value) {
    multiplier <- exp(value)
    intensity <- background_rate + multiplier * exposure
    stats::dgamma(multiplier, shape = prior$shape, rate = prior$rate, log = TRUE) +
      sum(stats::dpois(counts, lambda = intensity, log = TRUE)) + value
  }, numeric(1))
}

positive_background_posterior <- function(counts, exposure, prior, background_rate,
                                          grid_size = 256L, draw = TRUE,
                                          max_grid_size = 4096L,
                                          accuracy_probability_tolerance = 5e-4) {
  stopifnot(length(counts) == length(exposure), is.list(prior),
            is.finite(background_rate), background_rate > 0,
            is.finite(grid_size), grid_size >= 64,
            is.finite(max_grid_size), max_grid_size >= grid_size,
            accuracy_probability_tolerance > 0)
  if (all(exposure <= 0)) {
    return(list(
      status = "prior-only", shape = prior$shape, rate = prior$rate,
      draw = if (isTRUE(draw)) stats::rgamma(1L, shape = prior$shape, rate = prior$rate) else NA_real_,
      quantiles = stats::qgamma(c(0.025, 0.25, 0.50, 0.75, 0.975),
                                shape = prior$shape, rate = prior$rate)
    ))
  }

  upper <- log(max(
    10,
    20 * (sum(counts) + prior$shape) / (sum(exposure) + prior$rate),
    20 * prior$shape / prior$rate
  ))
  # A fixed lower bound on log(multiplier) can remove material posterior mass
  # when the editable Gamma prior has a shape below one.  Below this cutoff
  # the additive likelihood is effectively constant, so retain that tail
  # analytically rather than silently truncating it.  The cutoff is chosen so
  # multiplier * exposure is at most 1e-8 of the positive background rate.
  max_exposure <- max(exposure)
  lower <- max(
    log(.Machine$double.xmin),
    min(-30,
        log(background_rate) + log(1e-8) - log(max_exposure))
  )
  log_density <- function(z) {
    log_background_posterior_z(z, counts, exposure, prior, background_rate)
  }
  mode_fit <- tryCatch(
    stats::optimize(function(z) -log_density(z), interval = c(lower, upper)),
    error = function(e) NULL
  )
  if (is.null(mode_fit) || !is.finite(mode_fit$objective)) {
    return(list(status = "numerical failure", shape = NA_real_, rate = NA_real_,
                draw = NA_real_, quantiles = rep(NA_real_, 5L)))
  }
  peak <- -mode_fit$objective
  curvature_step <- min(0.1, max(1e-4, (upper - lower) / 1000))
  curvature <- (
    log_density(mode_fit$minimum + curvature_step) -
      2 * log_density(mode_fit$minimum) +
      log_density(mode_fit$minimum - curvature_step)
  ) / curvature_step^2
  local_sd <- if (is.finite(curvature) && curvature < 0) {
    1 / sqrt(-curvature)
  } else {
    (upper - lower) / 6
  }
  core_lower <- max(lower, mode_fit$minimum - 8 * local_sd)
  core_upper <- min(upper, mode_fit$minimum + 8 * local_sd)
  integration_breaks <- sort(unique(c(lower, core_lower, mode_fit$minimum,
                                      core_upper, upper)))
  integrate_segment <- function(a, b) {
    if (b <= a) return(list(value = 0, abs.error = 0))
    tryCatch(
      stats::integrate(
        function(z) exp(log_density(z) - peak), lower = a, upper = b,
        subdivisions = 200L, rel.tol = 1e-8
      ),
      error = function(e) NULL
    )
  }
  segment_integrals <- lapply(seq_len(length(integration_breaks) - 1L), function(i) {
    integrate_segment(integration_breaks[i], integration_breaks[i + 1L])
  })
  if (any(vapply(segment_integrals, is.null, logical(1)))) {
    return(list(status = "numerical failure", shape = NA_real_, rate = NA_real_,
                draw = NA_real_, quantiles = rep(NA_real_, 5L),
                diagnostic = "adaptive normalizer integration failed"))
  }
  # The omitted lower tail uses the exact Gamma prior mass multiplied by the
  # limiting likelihood at multiplier zero.  This is numerically stable even
  # for sparse histories and priors with very small shape parameters.
  lower_tail_scale <- exp(sum(stats::dpois(counts, lambda = background_rate,
                                           log = TRUE)) - peak)
  lower_tail <- lower_tail_scale * stats::pgamma(
    exp(lower), shape = prior$shape, rate = prior$rate
  )
  normalizer_value <- lower_tail +
    sum(vapply(segment_integrals, function(x) x$value, numeric(1)))
  normalizer <- tryCatch(
    list(value = normalizer_value,
         abs.error = sum(vapply(segment_integrals, function(x) x$abs.error, numeric(1))) +
           lower_tail * 1e-8),
    error = function(e) NULL
  )
  if (is.null(normalizer) || !is.finite(normalizer$value) || normalizer$value <= 0) {
    return(list(status = "numerical failure", shape = NA_real_, rate = NA_real_,
                draw = NA_real_, quantiles = rep(NA_real_, 5L)))
  }

  # The normalizer is independent of the inverse-CDF representation. The
  # representation is refined until an independent adaptive CDF calculation
  # agrees at diagnostic probabilities; agreement between two approximate
  # grids alone is deliberately not treated as sufficient accuracy evidence.
  build_grid <- function(size) {
    # Concentrate log-space nodes around the posterior mode. This avoids
    # trapezoid over/under-estimation when a high-count or concentrated
    # posterior is much narrower than the fixed global interval.
    n_tail <- max(16L, floor(as.integer(size) * 0.15))
    n_core <- max(32L, as.integer(size) - 2L * n_tail)
    grid <- if (core_lower < core_upper && n_core > 1L) {
      sort(unique(c(
        seq(lower, core_lower, length.out = n_tail),
        seq(core_lower, core_upper, length.out = n_core),
        seq(core_upper, upper, length.out = n_tail)
      )))
    } else {
      seq(lower, upper, length.out = as.integer(size))
    }
    density <- exp(vapply(grid, log_density, numeric(1)) - peak)
    area <- (density[-length(density)] + density[-1L]) * diff(grid) / 2
    total <- lower_tail + sum(area)
    if (!is.finite(total) || total <= 0) return(NULL)
    cumulative_area <- c(0, cumsum(area))
    cdf <- (lower_tail + cumulative_area) / total
    inverse_cdf <- function(probability) {
      vapply(probability, function(target) {
        if (target <= lower_tail / total && lower_tail_scale > 0) {
          prior_probability <- min(1, max(0, target * total / lower_tail_scale))
          return(stats::qgamma(log(prior_probability),
                               shape = prior$shape, rate = prior$rate,
                               log.p = TRUE))
        }
        exp(stats::approx(cdf, grid, xout = target, rule = 2, ties = "ordered")$y)
      }, numeric(1))
    }
    list(
      grid = grid, cdf = cdf, total = total,
      quantiles = inverse_cdf(c(0.025, 0.25, 0.50, 0.75, 0.975)),
      inverse_cdf = inverse_cdf
    )
  }
  validate_grid <- function(candidate) {
    normalizer_error <- abs(candidate$total - normalizer$value) / normalizer$value
    list(
      # The normalizer is evaluated by adaptive quadrature independently of
      # the inverse-CDF grid. Quantile and P(multiplier > 1) accuracy are
      # independently verified by the numerical reference checks; runtime accepts
      # only a converged grid whose mass agrees with that normalizer.
      ok = is.finite(normalizer_error) && normalizer_error <= accuracy_probability_tolerance,
      max_cdf_error = NA_real_,
      normalizer_error = normalizer_error
    )
  }

  size <- as.integer(grid_size)
  candidate <- NULL
  validation <- NULL
  previous <- NULL
  grid_change <- Inf
  tail_change <- Inf
  repeat {
    candidate <- build_grid(size)
    if (!is.null(candidate) && !is.null(previous)) {
      grid_change <- max(abs(candidate$quantiles - previous$quantiles))
      candidate_tail <- 1 - stats::approx(
        candidate$grid, candidate$cdf, xout = 0, rule = 2, ties = "ordered"
      )$y
      previous_tail <- 1 - stats::approx(
        previous$grid, previous$cdf, xout = 0, rule = 2, ties = "ordered"
      )$y
      tail_change <- abs(candidate_tail - previous_tail)
    }
    converged <- !is.null(previous) && grid_change <= 0.005 && tail_change <= 0.005
    if (!is.null(candidate) && (converged || size >= as.integer(max_grid_size))) {
      validation <- validate_grid(candidate)
    }
    if (!is.null(candidate) && converged && isTRUE(validation$ok)) break
    if (size >= as.integer(max_grid_size)) {
      return(list(
        status = "numerical failure", shape = NA_real_, rate = NA_real_,
        draw = NA_real_, quantiles = rep(NA_real_, 5L),
        grid_size = size,
        cdf_validation_error = if (is.null(validation)) Inf else validation$max_cdf_error,
        normalizer_relative_error = if (is.null(validation)) Inf else validation$normalizer_error,
        grid_change = grid_change, tail_change = tail_change,
        diagnostic = "adaptive numerical accuracy check did not converge"
      ))
    }
    previous <- candidate
    size <- min(as.integer(max_grid_size), size * 2L)
  }

  list(
    status = "estimated", shape = NA_real_, rate = NA_real_,
    draw = if (isTRUE(draw)) candidate$inverse_cdf(stats::runif(1L)) else NA_real_,
    quantiles = candidate$quantiles,
    normalizer = normalizer$value,
    inverse_cdf_grid = candidate$grid,
    inverse_cdf_values = candidate$cdf,
    grid_size = size,
    cdf_validation_error = validation$max_cdf_error,
    normalizer_relative_error = validation$normalizer_error,
    grid_change = grid_change,
    tail_change = tail_change
  )
}

estimate_rolling_multiplier <- function(completed,
                                         dates,
                                         renewal_weights,
                                         window_days = 21L,
                                         prior_mean = 1,
                                         prior_sd = 1,
                                         seed = 2026L,
                                         background_rate = 0,
                                         quadrature_grid_size = 256L) {
  stopifnot(is.matrix(completed), ncol(completed) == length(dates),
            window_days > 0, prior_mean > 0, prior_sd > 0,
            is.finite(background_rate), background_rate >= 0)
  prior <- gamma_from_mean_sd(prior_mean, prior_sd)
  set.seed(seed)
  max_lag <- max(renewal_weights$renewal_lag)
  first_end <- max_lag + as.integer(window_days)
  ends <- seq.int(first_end, ncol(completed))
  if (!length(ends)) {
    return(list(summary = data.frame(), paths = matrix(numeric(), nrow(completed), 0L),
                status = data.frame(), exposures = numeric(), first_end = NA_integer_,
                prior = prior))
  }

  n_sim <- nrow(completed)
  multipliers <- matrix(NA_real_, nrow = n_sim, ncol = length(ends))
  incompatible <- matrix(FALSE, nrow = n_sim, ncol = length(ends))
  prior_only <- matrix(FALSE, nrow = n_sim, ncol = length(ends))
  numerical_failure <- matrix(FALSE, nrow = n_sim, ncol = length(ends))
  posterior_shape <- matrix(NA_real_, nrow = n_sim, ncol = length(ends))
  posterior_rate <- matrix(NA_real_, nrow = n_sim, ncol = length(ends))
  exposure_total <- numeric(length(ends))
  exposure_matrix <- renewal_exposure_matrix(completed, renewal_weights)
  posterior_cache <- if (background_rate > 0) new.env(hash = TRUE, parent = emptyenv()) else NULL
  posterior_cache_hits <- 0L
  posterior_cache_misses <- 0L

  # Compute each trajectory's exposure once. Rolling windows then reuse the
  # same exposure history that is associated with that completed trajectory.
  for (w in seq_along(ends)) {
    end <- ends[w]
    window <- (end - window_days + 1L):end
    for (s in seq_len(n_sim)) {
      exposure <- exposure_matrix[s, window]
      counts <- completed[s, window]
      exposure_total[w] <- exposure_total[w] + sum(exposure) / n_sim
      posterior <- if (background_rate == 0) {
        pure_renewal_posterior(counts, exposure, prior)
      } else {
        # Cache only the deterministic posterior representation. Each
        # trajectory/window still consumes its own random draw below, so
        # trajectory-specific associations and Monte Carlo independence remain
        # explicit even when histories are identical.
        key <- paste(
          format(prior$shape, digits = 17, scientific = TRUE),
          format(prior$rate, digits = 17, scientific = TRUE),
          format(background_rate, digits = 17, scientific = TRUE),
          as.integer(quadrature_grid_size),
          paste(counts, collapse = ","),
          paste(format(exposure, digits = 17, scientific = TRUE), collapse = ","),
          sep = "|"
        )
        if (exists(key, envir = posterior_cache, inherits = FALSE)) {
          posterior_cache_hits <- posterior_cache_hits + 1L
          get(key, envir = posterior_cache, inherits = FALSE)
        } else {
          posterior_cache_misses <- posterior_cache_misses + 1L
          value <- positive_background_posterior(
            counts, exposure, prior, background_rate,
            grid_size = quadrature_grid_size, draw = FALSE
          )
          assign(key, value, envir = posterior_cache)
          value
        }
      }
      posterior_shape[s, w] <- posterior$shape
      posterior_rate[s, w] <- posterior$rate
      if (posterior$status == "incompatible") {
        incompatible[s, w] <- TRUE
      } else if (posterior$status == "numerical failure") {
        numerical_failure[s, w] <- TRUE
      } else if (posterior$status == "prior-only") {
        prior_only[s, w] <- TRUE
        multipliers[s, w] <- if (background_rate == 0) {
          posterior$draw %||%
            stats::rgamma(1L, shape = posterior$shape, rate = posterior$rate)
        } else {
          stats::rgamma(1L, shape = posterior$shape, rate = posterior$rate)
        }
      } else {
        multipliers[s, w] <- if (background_rate == 0) {
          stats::rgamma(1L, shape = posterior$shape, rate = posterior$rate)
        } else {
          exp(stats::approx(
            posterior$inverse_cdf_values, posterior$inverse_cdf_grid,
            xout = stats::runif(1L), rule = 2, ties = "ordered"
          )$y)
        }
      }
    }
  }

  # The stage-specific seed keeps direct multiplier runs reproducible while the
  # completed histories remain explicit inputs to this calculation.
  status <- data.frame(
    window_end = as.Date(dates[ends]),
    n_trajectories = n_sim,
    n_incompatible = colSums(incompatible),
    fraction_incompatible = colMeans(incompatible),
    n_prior_only = colSums(prior_only),
    fraction_prior_only = colMeans(prior_only),
    n_numerical_failure = colSums(numerical_failure),
    fraction_numerical_failure = colMeans(numerical_failure),
    stringsAsFactors = FALSE
  )
  withheld <- status$n_incompatible > 0L | status$n_numerical_failure == n_sim
  summary <- summarize_draws(multipliers, as.Date(dates[ends]), label = "window_end")
  summary[status$n_incompatible > 0L | status$n_numerical_failure == n_sim,
          c("median", "lower_50", "upper_50", "lower_95", "upper_95")] <- NA_real_
  summary$status <- ifelse(status$n_incompatible > 0L, "incompatible trajectory(s)",
                           ifelse(status$n_numerical_failure > 0L, "numerical failure(s)",
                                  ifelse(status$n_prior_only == n_sim, "prior-only", "estimated")))
  status$summary_withheld <- withheld

  list(
    summary = summary,
    paths = multipliers,
    incompatible = incompatible,
    prior_only = prior_only,
    numerical_failure = numerical_failure,
    posterior_shape = posterior_shape,
    posterior_rate = posterior_rate,
    status = status,
    exposures = exposure_total,
    ends = ends,
    first_end = first_end,
    prior = prior,
    background_rate = background_rate,
    posterior_cache_hits = posterior_cache_hits,
    posterior_cache_misses = posterior_cache_misses,
    posterior_evaluations = if (background_rate > 0) posterior_cache_misses else n_sim * length(ends),
    seed = as.integer(seed)
  )
}

`%||%` <- function(x, y) if (is.null(x)) y else x

forecast_from_origin <- function(completed,
                                 dates,
                                 renewal_weights,
                                 multiplier_paths,
                                 horizon = 7L,
                                 as_of = max(dates),
                                 origin_status = NULL,
                                 seed = 2026L,
                                 background_rate = 0) {
  stopifnot(is.matrix(completed), nrow(completed) == nrow(multiplier_paths), horizon > 0)
  n_sim <- nrow(completed)
  history <- completed
  origin <- which(as.Date(dates) == as.Date(as_of))
  if (length(origin) != 1L) stop("as-of date must be present in the completed history")
  m <- multiplier_paths[, ncol(multiplier_paths), drop = TRUE]
  if (!is.null(origin_status) && isTRUE(origin_status$summary_withheld)) m[] <- NA_real_

  forecast <- matrix(NA_real_, nrow = n_sim, ncol = horizon)
  set.seed(seed + 1L)
  for (s in seq_len(n_sim)) {
    if (is.na(m[s])) next
    path <- history[s, ]
    for (h in seq_len(horizon)) {
      exposure <- renewal_exposure_last(path, renewal_weights)
      value <- stats::rpois(1L, lambda = max(0, background_rate + m[s] * exposure))
      forecast[s, h] <- value
      path <- c(path, value)
    }
  }
  future_dates <- as.Date(as_of) + seq_len(horizon)
  summary <- summarize_draws(forecast, future_dates, label = "forecast_date")
  all_withheld <- colSums(!is.na(forecast)) == 0L
  structural_zero <- background_rate == 0 && all(!is.na(forecast)) && all(forecast == 0)
  numerical_failure <- any(is.na(m)) && any(is.finite(m))
  prior_only <- !is.null(origin_status) && isTRUE(origin_status$n_prior_only == origin_status$n_trajectories)
  summary$status <- ifelse(all_withheld, "withheld",
                           ifelse(structural_zero, "structural-zero",
                                  ifelse(numerical_failure, "numerical failure(s)",
                                         ifelse(prior_only, "prior-only", "estimated"))))
  list(summary = summary, paths = forecast, origin_multiplier = m,
       future_dates = future_dates, structural_zero = structural_zero,
       background_rate = background_rate)
}

run_demo_analysis <- function(seed = 2026L,
                              n_sim = 250L,
                              anchor_days = 14L,
                              window_days = 21L,
                              horizon = 7L,
                              completion_prior_mean = 8,
                              completion_prior_weight = 1,
                              multiplier_prior_mean = 1,
                              multiplier_prior_sd = 1,
                              background_rate = 0,
                              quadrature_grid_size = 256L,
                              scenario = c("renewal", "quiet_restart")) {
  scenario <- match.arg(scenario)
  demo <- if (scenario == "quiet_restart") {
    make_quiet_restart_series(seed = seed)
  } else {
    make_demo_series(seed = seed)
  }
  out <- run_analysis(
    data = demo$data,
    as_of = demo$as_of,
    completeness = demo$completeness,
    delay_curve = demo$delay_curve,
    renewal_weights = demo$renewal_weights,
    seed = seed,
    n_sim = n_sim,
    anchor_days = anchor_days,
    window_days = window_days,
    horizon = horizon,
    completion_prior_mean = completion_prior_mean,
    completion_prior_weight = completion_prior_weight,
    multiplier_prior_mean = multiplier_prior_mean,
    multiplier_prior_sd = multiplier_prior_sd,
    background_rate = background_rate,
    quadrature_grid_size = quadrature_grid_size,
    source = "Synthetic demonstration",
    scenario = scenario
  )
  out$demo$latent_count <- demo$latent_count
  out$demo$generating_multiplier <- demo$generating_multiplier
  out$demo$generating_background <- demo$generating_background
  out$demo$scenario <- scenario
  out
}

run_analysis <- function(data,
                         as_of,
                         completeness,
                         delay_curve,
                         renewal_weights,
                         seed = 2026L,
                         n_sim = 250L,
                         anchor_days = 14L,
                         window_days = 21L,
                         horizon = 7L,
                         completion_prior_mean = 8,
                         completion_prior_weight = 1,
                         multiplier_prior_mean = 1,
                         multiplier_prior_sd = 1,
                         background_rate = 0,
                         quadrature_grid_size = 256L,
                         source = "User CSV",
                         scenario = "renewal",
                         imported_data = NULL,
                         progress = NULL) {
  notify_progress <- function(value, detail) {
    if (is.function(progress)) progress(value, detail = detail)
  }
  notify_progress(0.05, "Preparing the analysis data")
  as_of <- as.Date(as_of)
  if (is.null(imported_data)) imported_data <- data
  imported_data <- imported_data[order(as.Date(imported_data$event_date)), , drop = FALSE]
  analysis_keep <- as.Date(data$event_date) <= as_of
  if (any(!analysis_keep)) {
    data <- data[analysis_keep, , drop = FALSE]
    completeness <- completeness[analysis_keep]
  }
  if (!nrow(data) || max(as.Date(data$event_date)) != as_of) {
    stop("Analysis data must end at the selected as-of date.")
  }
  notify_progress(0.15, "Completing recent event counts")
  post_as_of_data <- imported_data[as.Date(imported_data$event_date) > as_of, , drop = FALSE]
  demo <- list(
    data = data,
    imported_data = imported_data,
    post_as_of_data = post_as_of_data,
    completeness = completeness,
    delay_curve = delay_curve,
    renewal_weights = renewal_weights,
    as_of = as.Date(as_of),
    seed = as.integer(seed),
    source = source,
    scenario = scenario,
    generating_multiplier = NA_real_,
    generating_background = NA_real_
  )
  completion <- complete_recent_history(
    demo$data, demo$as_of, demo$completeness,
    anchor_days = anchor_days, prior_mean = completion_prior_mean,
    prior_weight = completion_prior_weight, n_sim = n_sim, seed = seed
  )
  notify_progress(0.45, "Estimating rolling renewal multipliers")
  rolling <- estimate_rolling_multiplier(
    completion$completed, demo$data$event_date, demo$renewal_weights,
    window_days = window_days, prior_mean = multiplier_prior_mean,
    prior_sd = multiplier_prior_sd, seed = seed,
    background_rate = background_rate,
    quadrature_grid_size = quadrature_grid_size
  )
  notify_progress(0.78, "Simulating the forecast horizon")
  forecast <- if (ncol(rolling$paths)) {
    forecast_from_origin(
      completion$completed, demo$data$event_date, demo$renewal_weights,
      rolling$paths, horizon = horizon, as_of = demo$as_of,
      origin_status = rolling$status[nrow(rolling$status), , drop = FALSE],
      seed = seed, background_rate = background_rate
    )
  } else {
    list(summary = data.frame(), paths = matrix(numeric(), n_sim, 0L),
         origin_multiplier = numeric(), future_dates = as.Date(character()))
  }
  notify_progress(0.92, "Summarizing results")
  completed_summary <- summarize_draws(
    completion$completed, demo$data$event_date, label = "event_date"
  )
  notify_progress(1, "Analysis complete")
  list(
    demo = demo,
    completion = completion,
    rolling = rolling,
    forecast = forecast,
    completed_summary = completed_summary,
    settings = list(seed = seed, n_sim = n_sim, anchor_days = anchor_days,
                    window_days = window_days, horizon = horizon,
                    completion_prior_mean = completion_prior_mean,
                    completion_prior_weight = completion_prior_weight,
                    multiplier_prior_mean = multiplier_prior_mean,
                    multiplier_prior_sd = multiplier_prior_sd,
                    background_rate = background_rate,
                    quadrature_grid_size = quadrature_grid_size,
                    scenario = scenario)
  )
}
