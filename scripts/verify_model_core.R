# Focused model-core verification. Run from the repository root with Rscript.
source(file.path("R", "renewal_model.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

# Seeded fixture and end-to-end run are reproducible.
a <- run_demo_analysis(seed = 2026L, n_sim = 120L)
b <- run_demo_analysis(seed = 2026L, n_sim = 120L)
assert(identical(a$demo$data, b$demo$data), "synthetic fixture is not reproducible")
assert(identical(a$completion$completed, b$completion$completed), "completion trajectories are not reproducible")
assert(identical(a$rolling$paths, b$rolling$paths), "rolling multiplier paths are not reproducible")
assert(identical(a$forecast$paths, b$forecast$paths), "forecast paths are not reproducible")

# Complete reports pass through exactly, while recent incomplete dates can vary.
complete <- complete_recent_history(
  a$demo$data, a$demo$as_of, rep(1, nrow(a$demo$data)),
  anchor_days = 14L, prior_mean = 8, prior_weight = 1,
  n_sim = 20L, seed = 11L
)
assert(all(complete$completed == rep(a$demo$data$reported_count, each = 20L)),
       "complete reports did not pass through unchanged")

# Deterministic pure-renewal posterior reference: two scored days with
# lag-one exposure 2 + 3 and counts 3 + 4 under Gamma(1, 1).
prior <- gamma_from_mean_sd(1, 1)
posterior <- pure_renewal_posterior(
  counts = c(3, 4), exposure = c(2, 3), prior = prior
)
assert(posterior$status == "estimated", "reference posterior was not estimated")
assert(isTRUE(all.equal(posterior$shape, 8)), "posterior shape is incorrect")
assert(isTRUE(all.equal(posterior$rate, 6)), "posterior rate is incorrect")

# The same completed trajectory is the input to rolling estimation and forecast.
history <- a$completion$completed[1, ]
expected_exposure <- renewal_exposure(history, a$demo$renewal_weights)
assert(length(expected_exposure) == ncol(a$completion$completed),
       "renewal exposure does not span the completed history")
assert(nrow(a$rolling$paths) == nrow(a$completion$completed),
       "rolling paths do not preserve completion trajectories")
assert(nrow(a$forecast$paths) == nrow(a$completion$completed),
       "forecast paths do not preserve completion trajectories")
assert(nrow(a$forecast$summary) == a$settings$horizon, "forecast horizon is incorrect")
assert(nrow(a$rolling$summary) > 0, "no rolling multiplier estimates were produced")
assert(all(a$rolling$status$n_incompatible == 0),
       "the documented fixture should be compatible with pure renewal")

cat("Model-core verification passed\n")
cat("rows:", nrow(a$demo$data),
    "eligible_windows:", nrow(a$rolling$summary),
    "forecast_days:", nrow(a$forecast$summary),
    "simulations:", a$settings$n_sim, "\n")
