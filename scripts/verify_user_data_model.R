# Focused user-data model verification. Run from the repository root.
source(file.path("R", "renewal_model.R"))
source(file.path("R", "data_validation.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

demo <- make_demo_series(seed = 2026L)
valid <- validate_event_series(demo$data, demo$as_of)
assert(valid$ok, "the bundled demonstration should satisfy the CSV contract")
assert(nrow(valid$data) == 90L, "validated demonstration row count changed")

bad_missing <- demo$data[-10, , drop = FALSE]
assert(!validate_event_series(bad_missing, demo$as_of)$ok,
       "missing dates were not rejected")
bad_duplicate <- rbind(demo$data, demo$data[1, , drop = FALSE])
assert(!validate_event_series(bad_duplicate, demo$as_of)$ok,
       "duplicate dates were not rejected")
bad_count <- demo$data
bad_count$reported_count[1] <- -1
assert(!validate_event_series(bad_count, demo$as_of)$ok,
       "negative counts were not rejected")
post_origin <- rbind(
  demo$data,
  data.frame(event_date = demo$as_of + 1, reported_count = 2L)
)
post_valid <- validate_event_series(post_origin, demo$as_of)
assert(post_valid$ok, "valid post-as-of records were not retained")

delay <- parse_probability_table("0,0.35\n1,0.25\n2,0.20\n3,0.20", "delay")
renewal <- parse_probability_table("1,0.55\n2,0.25\n3,0.15\n4,0.05", "renewal")
delay_curve <- delay_curve_from_table(delay)
assert(abs(sum(delay$probability) - 1) < 1e-12, "delay probabilities were not normalized")
assert(abs(sum(renewal$probability) - 1) < 1e-12, "renewal probabilities were not normalized")
assert(all(completeness_from_delay(demo$data$event_date, demo$as_of, delay_curve) >= 0),
       "completeness calculation returned invalid values")

dataset <- prepare_user_dataset(valid, demo$as_of, delay_curve, renewal)
analysis <- run_analysis(
  data = dataset$data, as_of = dataset$as_of, completeness = dataset$completeness,
  delay_curve = dataset$delay_curve, renewal_weights = dataset$renewal_weights,
  seed = 2026L, n_sim = 60L, anchor_days = 14L, window_days = 21L,
  horizon = 7L, completion_prior_mean = 8, completion_prior_weight = 1,
  multiplier_prior_mean = 1, multiplier_prior_sd = 1, source = "User CSV"
)
assert(analysis$demo$source == "User CSV", "user source was not retained")
assert(nrow(analysis$demo$data) == 90L, "user workflow changed the input rows")
assert(nrow(analysis$rolling$summary) == 66L, "user workflow did not estimate rolling windows")
assert(nrow(analysis$forecast$summary) == 7L, "user workflow did not forecast the requested horizon")
assert(is.finite(dataset$prior_suggestion$mean), "mature prior suggestion was not produced")

# The existing interpolated empirical quantile convention remains type 8.
draws <- matrix(1:10, nrow = 10, ncol = 1)
summary <- summarize_draws(draws, as.Date("2026-01-01"), label = "date")
assert(isTRUE(all.equal(summary$median, as.numeric(stats::quantile(1:10, 0.5, type = 8)))),
       "quantile convention changed unexpectedly")

cat("User-data model verification passed\n")
cat("validated_rows:", nrow(valid$data), "rolling_windows:", nrow(analysis$rolling$summary),
    "forecast_days:", nrow(analysis$forecast$summary), "\n")
