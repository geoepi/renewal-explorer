# Bounded retrospective synthetic qualification for the local exploratory
# release. Every origin is rebuilt from reports available by that origin;
# eventual latent counts are used only for scoring.
source(file.path("R", "renewal_model.R"))
source(file.path("R", "data_validation.R"))

assert <- function(condition, message) if (!isTRUE(condition)) stop(message, call. = FALSE)

weights <- data.frame(
  renewal_lag = 1:4,
  probability = c(0.55, 0.25, 0.15, 0.05)
)
delay_default <- data.frame(
  reporting_lag = 0:3,
  probability = c(0.35, 0.25, 0.20, 0.20)
)
delay_slow <- data.frame(
  reporting_lag = 0:4,
  probability = c(0.05, 0.10, 0.20, 0.30, 0.35)
)
delay_default$completeness <- cumsum(delay_default$probability)
delay_slow$completeness <- cumsum(delay_slow$probability)

multiplier_for <- function(profile, day, n_days) {
  if (profile == "stationary") return(1)
  if (profile == "subcritical") return(0.6)
  if (profile == "critical") return(1)
  if (profile == "supercritical") return(1.3)
  if (profile == "increasing") return(0.75 + 0.5 * (day - 1) / (n_days - 1))
  if (profile == "decreasing") return(1.25 - 0.5 * (day - 1) / (n_days - 1))
  if (profile == "abrupt") return(if (day <= n_days / 2) 0.6 else 1.4)
  if (profile == "quiet_restart") return(0)
  stop("unknown latent profile")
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
  data.frame(
    event_date = as.Date("2026-01-01") + dates - 1L,
    reported_count = as.integer(counts),
    stringsAsFactors = FALSE
  )
}

scenario_table <- data.frame(
  scenario = c("stationary", "increasing", "decreasing", "abrupt",
               "sparse", "high_count", "low_completeness", "prior_misspec",
               "subcritical", "critical", "supercritical", "quiet_restart"),
  profile = c("stationary", "increasing", "decreasing", "abrupt",
              "subcritical", "stationary", "stationary", "subcritical",
              "subcritical", "critical", "supercritical", "quiet_restart"),
  latent_background = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0.25),
  model_background = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0.25),
  initial_mean = c(5, 5, 5, 5, 1, 30, 5, 5, 5, 5, 5, 0),
  delay_profile = c(rep("default", 6), "slow", rep("default", 5)),
  multiplier_prior_mean = c(rep(1, 7), 1, 1, 1, 1, 1),
  multiplier_prior_sd = rep(1, 12),
  stringsAsFactors = FALSE
)

n_days <- 100L
origins <- c(70L, 85L)
n_replicates <- 3L
origin_rows <- list(); score_rows <- list(); origin_id <- 0L; score_id <- 0L
perturb_rows <- list(); perturb_id <- 0L

for (s in seq_len(nrow(scenario_table))) {
  spec <- scenario_table[s, , drop = FALSE]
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
      prior_mean <- if (is.finite(suggestion$mean) && suggestion$mean > 0) {
        suggestion$mean
      } else 1
      prior_method <- if (prior_mean == suggestion$mean) suggestion$method else
        "Explicit positive fallback because no credible positive mature baseline was available."
      n_sim <- if (spec$model_background > 0) 25L else 50L
      fit <- tryCatch(run_analysis(
        data = snapshot, as_of = as_of, completeness = completeness,
        delay_curve = delay, renewal_weights = weights,
        seed = 300000L + s * 1000L + replicate * 10L + origin,
        n_sim = n_sim, anchor_days = 14L, window_days = 21L, horizon = 7L,
        completion_prior_mean = prior_mean, completion_prior_weight = 1,
        multiplier_prior_mean = spec$multiplier_prior_mean,
        multiplier_prior_sd = spec$multiplier_prior_sd,
        background_rate = spec$model_background,
        source = "retrospective synthetic", scenario = spec$scenario
      ), error = function(e) e)
      origin_id <- origin_id + 1L
      if (inherits(fit, "error")) {
        origin_rows[[origin_id]] <- data.frame(
          scenario = spec$scenario, replicate = replicate, origin = origin,
          n_sim = n_sim, model_background = spec$model_background,
          prior_mean = prior_mean, prior_method = prior_method,
          status = "implementation error", attempted_forecasts = 7L,
          valid_forecasts = 0L, withheld_forecasts = 0L,
          numerical_failures = 0L, incompatible_trajectory_fraction = NA_real_,
          error = conditionMessage(fit), stringsAsFactors = FALSE
        )
        next
      }
      forecast <- fit$forecast$summary
      origin_status <- fit$rolling$status[nrow(fit$rolling$status), , drop = FALSE]
      numerical_failure <- forecast$status == "numerical failure(s)"
      valid <- is.finite(forecast$median) &
        !(forecast$status %in% c("withheld", "numerical failure(s)"))
      withheld <- (forecast$status == "withheld" | !is.finite(forecast$median)) &
        !numerical_failure
      future_truth <- latent[origin + seq_len(7L)]
      origin_rows[[origin_id]] <- data.frame(
        scenario = spec$scenario, replicate = replicate, origin = origin,
        n_sim = n_sim, model_background = spec$model_background,
        prior_mean = prior_mean, prior_method = prior_method,
        status = if (any(forecast$status == "numerical failure(s)")) "numerical failure" else "completed",
        attempted_forecasts = length(valid), valid_forecasts = sum(valid),
        withheld_forecasts = sum(withheld), numerical_failures = sum(forecast$status == "numerical failure(s)"),
        incompatible_trajectory_fraction = origin_status$fraction_incompatible,
        error = NA_character_, stringsAsFactors = FALSE
      )
      for (lead in seq_len(7L)) {
        score_id <- score_id + 1L
        available <- valid[lead] && is.finite(forecast$lower_50[lead]) &&
          is.finite(forecast$upper_95[lead])
        score_rows[[score_id]] <- data.frame(
          scenario = spec$scenario, replicate = replicate, origin = origin,
          lead = lead, n_sim = n_sim, model_background = spec$model_background,
          valid = available, truth = future_truth[lead],
          median = if (available) forecast$median[lead] else NA_real_,
          lower_50 = if (available) forecast$lower_50[lead] else NA_real_,
          upper_50 = if (available) forecast$upper_50[lead] else NA_real_,
          lower_95 = if (available) forecast$lower_95[lead] else NA_real_,
          upper_95 = if (available) forecast$upper_95[lead] else NA_real_,
          status = forecast$status[lead], stringsAsFactors = FALSE
        )
      }

      # Post-origin perturbation: only imported comparison observations differ.
      future_dates <- as.Date("2026-01-01") + origin + seq_len(7L) - 1L
      comparison <- data.frame(event_date = future_dates,
                               reported_count = latent[origin + seq_len(7L)])
      comparison_changed <- comparison
      comparison_changed$reported_count <- comparison_changed$reported_count + 99L
      fit_full <- run_analysis(
        data = snapshot, as_of = as_of, completeness = completeness,
        delay_curve = delay, renewal_weights = weights,
        seed = 300000L + s * 1000L + replicate * 10L + origin,
        n_sim = n_sim, anchor_days = 14L, window_days = 21L, horizon = 7L,
        completion_prior_mean = prior_mean, completion_prior_weight = 1,
        multiplier_prior_mean = spec$multiplier_prior_mean,
        multiplier_prior_sd = spec$multiplier_prior_sd,
        background_rate = spec$model_background, source = "retrospective synthetic",
        scenario = spec$scenario, imported_data = rbind(snapshot, comparison)
      )
      fit_changed <- run_analysis(
        data = snapshot, as_of = as_of, completeness = completeness,
        delay_curve = delay, renewal_weights = weights,
        seed = 300000L + s * 1000L + replicate * 10L + origin,
        n_sim = n_sim, anchor_days = 14L, window_days = 21L, horizon = 7L,
        completion_prior_mean = prior_mean, completion_prior_weight = 1,
        multiplier_prior_mean = spec$multiplier_prior_mean,
        multiplier_prior_sd = spec$multiplier_prior_sd,
        background_rate = spec$model_background, source = "retrospective synthetic",
        scenario = spec$scenario, imported_data = rbind(snapshot, comparison_changed)
      )
      perturb_id <- perturb_id + 1L
      perturb_rows[[perturb_id]] <- data.frame(
        scenario = spec$scenario, replicate = replicate, origin = origin,
        unchanged_after_future_perturbation = identical(fit$completion$completed, fit_changed$completion$completed) &&
          identical(fit$rolling$paths, fit_changed$rolling$paths) &&
          identical(fit$forecast$paths, fit_changed$forecast$paths),
        comparison_rows = nrow(fit_full$demo$post_as_of_data),
        stringsAsFactors = FALSE
      )
    }
  }
}

origin_table <- do.call(rbind, origin_rows)
score_table <- do.call(rbind, score_rows)
perturb_table <- do.call(rbind, perturb_rows)
summary_table <- do.call(rbind, lapply(split(score_table, score_table$scenario), function(x) {
  valid <- x$valid
  numerical_failure <- x$status == "numerical failure(s)"
  withheld <- !valid & !numerical_failure
  data.frame(
    scenario = x$scenario[[1]], lead = seq_len(7L),
    attempted = tabulate(x$lead, nbins = 7L),
    valid_forecasts = vapply(seq_len(7L), function(i) sum(x$lead == i & valid), integer(1)),
    bias = vapply(seq_len(7L), function(i) {
      z <- x[x$lead == i & valid, , drop = FALSE]
      if (!nrow(z)) NA_real_ else mean(z$median - z$truth)
    }, numeric(1)),
    coverage_50 = vapply(seq_len(7L), function(i) {
      z <- x[x$lead == i & valid, , drop = FALSE]
      if (!nrow(z)) NA_real_ else mean(z$truth >= z$lower_50 & z$truth <= z$upper_50)
    }, numeric(1)),
    coverage_95 = vapply(seq_len(7L), function(i) {
      z <- x[x$lead == i & valid, , drop = FALSE]
      if (!nrow(z)) NA_real_ else mean(z$truth >= z$lower_95 & z$truth <= z$upper_95)
    }, numeric(1)),
    mean_width_50 = vapply(seq_len(7L), function(i) {
      z <- x[x$lead == i & valid, , drop = FALSE]
      if (!nrow(z)) NA_real_ else mean(z$upper_50 - z$lower_50)
    }, numeric(1)),
    mean_width_95 = vapply(seq_len(7L), function(i) {
      z <- x[x$lead == i & valid, , drop = FALSE]
      if (!nrow(z)) NA_real_ else mean(z$upper_95 - z$lower_95)
    }, numeric(1)),
    withheld = vapply(seq_len(7L), function(i) sum(x$lead == i & withheld), integer(1)),
    numerical_failures = vapply(seq_len(7L), function(i) sum(x$lead == i & numerical_failure), integer(1)),
    stringsAsFactors = FALSE
  )
}))

write.csv(origin_table, "docs/retrospective-origins.csv", row.names = FALSE)
write.csv(score_table, "docs/retrospective-scores.csv", row.names = FALSE)
write.csv(summary_table, "docs/retrospective-summary.csv", row.names = FALSE)
write.csv(perturb_table, "docs/post-origin-perturbation.csv", row.names = FALSE)
writeLines(c(
  paste("Generated:", format(Sys.time(), tz = "UTC")),
  paste("R:", R.version.string),
  paste("Origins:", paste(origins, collapse = ", "), "replicates per scenario:", n_replicates),
  capture.output(sessionInfo())
), "docs/retrospective-session-info.txt")

assert(all(perturb_table$unchanged_after_future_perturbation),
       "post-origin perturbation changed origin-specific analytical results")
assert(!any(origin_table$status == "implementation error"),
       "retrospective workflow raised an implementation error")
cat("Retrospective characterization passed\n")
cat("origins:", nrow(origin_table), "score_rows:", nrow(score_table),
    "valid_forecasts:", sum(score_table$valid),
    "withheld_forecasts:", sum(!score_table$valid & score_table$status != "numerical failure(s)"),
    "numerical_failures:", sum(score_table$status == "numerical failure(s)"),
    "perturbation_checks:", nrow(perturb_table), "\n")
