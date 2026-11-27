# Bounded characterization of forecast availability versus Monte Carlo size.
# Fixtures, reporting snapshots, and assumptions match the retained retrospective
# qualification script; this script varies only n_sim and records availability.
source(file.path("R", "renewal_model.R"))
source(file.path("R", "data_validation.R"))

weights <- data.frame(renewal_lag = 1:4,
                     probability = c(0.55, 0.25, 0.15, 0.05))
delay_default <- data.frame(reporting_lag = 0:3,
                            probability = c(0.35, 0.25, 0.20, 0.20))
delay_slow <- data.frame(reporting_lag = 0:4,
                         probability = c(0.05, 0.10, 0.20, 0.30, 0.35))
delay_default$completeness <- cumsum(delay_default$probability)
delay_slow$completeness <- cumsum(delay_slow$probability)

multiplier_for <- function(profile, day, n_days) {
  if (profile == "stationary") return(1)
  if (profile == "subcritical") return(0.6)
  if (profile == "quiet_restart") return(0)
  stop("unsupported characterization profile")
}

simulate_latent <- function(seed, n_days, profile, background_rate = 0,
                            initial_mean = 5) {
  set.seed(seed)
  latent <- integer(n_days)
  if (initial_mean > 0) latent[seq_len(min(4L, n_days))] <-
    stats::rpois(min(4L, n_days), initial_mean)
  for (day in seq_len(n_days)) {
    if (day <= 4L) next
    if (profile == "quiet_restart") {
      latent[day] <- if (day <= floor(n_days * 0.50)) 0L else
        stats::rpois(1L, background_rate)
      next
    }
    exposure <- renewal_exposure_last(latent[seq_len(day - 1L)], weights)
    lambda <- background_rate + multiplier_for(profile, day, n_days) * exposure
    latent[day] <- stats::rpois(1L, max(0, lambda))
  }
  latent
}

simulate_reporting <- function(latent, delay_curve, seed) {
  set.seed(seed)
  lag_counts <- matrix(0L, nrow = length(latent), ncol = nrow(delay_curve))
  for (day in seq_along(latent)) {
    if (latent[day] <= 0) next
    sampled <- sample(delay_curve$reporting_lag, latent[day], replace = TRUE,
                      prob = delay_curve$probability)
    lag_counts[day, ] <- tabulate(
      match(sampled, delay_curve$reporting_lag), nbins = nrow(delay_curve)
    )
  }
  lag_counts
}

reported_snapshot <- function(lag_counts, origin, delay_curve) {
  dates <- seq_len(origin)
  counts <- vapply(dates, function(day) {
    age <- origin - day
    sum(lag_counts[day, delay_curve$reporting_lag <= age])
  }, numeric(1))
  data.frame(event_date = as.Date("2026-01-01") + dates - 1L,
             reported_count = as.integer(counts))
}

fixture_table <- data.frame(
  fixture = c("stationary", "sparse", "low_completeness", "quiet_restart"),
  profile = c("stationary", "subcritical", "stationary", "quiet_restart"),
  latent_background = c(0, 0, 0, 0.25),
  model_background = c(0, 0, 0, 0.25),
  initial_mean = c(5, 1, 5, 0),
  delay_profile = c("default", "default", "slow", "default"),
  stringsAsFactors = FALSE
)

n_sim_values <- c(50L, 100L, 250L, 500L, 1000L)
origins <- c(70L, 85L)
n_replicates <- 2L
n_days <- 100L
rows <- list()
row_id <- 0L

for (s in seq_len(nrow(fixture_table))) {
  spec <- fixture_table[s, , drop = FALSE]
  delay <- if (spec$delay_profile == "slow") delay_slow else delay_default
  for (replicate in seq_len(n_replicates)) {
    latent <- simulate_latent(202600L + s * 100L + replicate, n_days,
                              spec$profile, spec$latent_background,
                              spec$initial_mean)
    lag_counts <- simulate_reporting(latent, delay, 203000L + s * 100L + replicate)
    for (origin in origins) {
      snapshot <- reported_snapshot(lag_counts, origin, delay)
      as_of <- max(snapshot$event_date)
      completeness <- completeness_from_delay(snapshot$event_date, as_of, delay)
      suggestion <- suggest_completed_count_prior(snapshot, as_of, completeness, 14L)
      prior_mean <- if (is.finite(suggestion$mean) && suggestion$mean > 0) suggestion$mean else 1
      for (n_sim in n_sim_values) {
        seed <- 510000L + s * 10000L + replicate * 100L + origin
        started <- proc.time()[["elapsed"]]
        fit <- run_analysis(
          data = snapshot, as_of = as_of, completeness = completeness,
          delay_curve = delay, renewal_weights = weights, seed = seed,
          n_sim = n_sim, anchor_days = 14L, window_days = 21L, horizon = 7L,
          completion_prior_mean = prior_mean, completion_prior_weight = 1,
          multiplier_prior_mean = 1, multiplier_prior_sd = 1,
          background_rate = spec$model_background,
          source = "withholding characterization", scenario = spec$fixture
        )
        elapsed <- proc.time()[["elapsed"]] - started
        rolling_status <- fit$rolling$status
        forecast <- fit$forecast$summary
        numerical_failure <- forecast$status == "numerical failure(s)"
        valid <- is.finite(forecast$median) &
          !(forecast$status %in% c("withheld", "numerical failure(s)"))
        withheld <- !valid & !numerical_failure
        row_id <- row_id + 1L
        rows[[row_id]] <- data.frame(
          fixture = spec$fixture, model_path = if (spec$model_background > 0) "positive-background" else "pure-renewal",
          replicate = replicate, origin = origin, n_sim = n_sim,
          prior_mean = prior_mean,
          trajectory_incompatibility_fraction_mean = mean(rolling_status$fraction_incompatible),
          trajectory_incompatibility_fraction_max = max(rolling_status$fraction_incompatible),
          origin_forecast_availability = mean(valid),
          withholding_frequency = mean(withheld),
          numerical_failure_frequency = mean(numerical_failure),
          prior_only_window_fraction = mean(rolling_status$fraction_prior_only),
          valid_leads = sum(valid), withheld_leads = sum(withheld),
          numerical_failure_leads = sum(numerical_failure), attempted_leads = length(valid),
          elapsed_seconds = elapsed, stringsAsFactors = FALSE
        )
      }
    }
  }
}

results <- do.call(rbind, rows)
summary_rows <- do.call(rbind, lapply(split(results, interaction(results$fixture, results$n_sim, drop = TRUE)), function(x) {
  data.frame(
    fixture = x$fixture[[1]], model_path = x$model_path[[1]], n_sim = x$n_sim[[1]],
    n_runs = nrow(x),
    incompatibility_mean = mean(x$trajectory_incompatibility_fraction_mean),
    incompatibility_sd = stats::sd(x$trajectory_incompatibility_fraction_mean),
    availability_mean = mean(x$origin_forecast_availability),
    availability_sd = stats::sd(x$origin_forecast_availability),
    withholding_mean = mean(x$withholding_frequency),
    withholding_sd = stats::sd(x$withholding_frequency),
    numerical_failure_mean = mean(x$numerical_failure_frequency),
    prior_only_window_mean = mean(x$prior_only_window_fraction),
    elapsed_mean_seconds = mean(x$elapsed_seconds),
    stringsAsFactors = FALSE
  )
}))

write.csv(results, "docs/withholding-characterization.csv", row.names = FALSE)
write.csv(summary_rows, "docs/withholding-summary.csv", row.names = FALSE)
writeLines(c(
  paste("Generated:", format(Sys.time(), tz = "UTC")),
  paste("Fixtures:", paste(fixture_table$fixture, collapse = ", ")),
  paste("Simulation sizes:", paste(n_sim_values, collapse = ", ")),
  paste("Origins:", paste(origins, collapse = ", "), "replicates:", n_replicates),
  capture.output(sessionInfo())
), "docs/withholding-session-info.txt")

cat("Withholding characterization passed\n")
cat("runs:", nrow(results), "fixtures:", nrow(fixture_table),
    "simulation_sizes:", length(n_sim_values), "\n")
