# Focused invalid-input and explicit-result-state checks.
source(file.path("R", "renewal_model.R"))

assert <- function(condition, message) if (!isTRUE(condition)) stop(message, call. = FALSE)
demo <- make_demo_series(seed = 2026L, n_days = 45L)
bad_completeness <- demo$completeness
bad_completeness[length(bad_completeness)] <- 0
demo$data$reported_count[nrow(demo$data)] <- 1L
bad <- tryCatch(
  complete_recent_history(demo$data, demo$as_of, bad_completeness,
                          anchor_days = 14L, prior_mean = 8,
                          prior_weight = 1, n_sim = 50L, seed = 2026L),
  error = function(e) e
)
assert(inherits(bad, "error") && grepl("positive reported counts", conditionMessage(bad)),
       "positive reports at zero completeness were not rejected")

quiet <- run_demo_analysis(seed = 2026L, n_sim = 50L, scenario = "quiet_restart",
                           background_rate = 0)
assert(any(quiet$forecast$summary$status == "structural-zero" | all(quiet$forecast$summary$median == 0)),
       "structural-zero behavior was not retained")
cat("Input/result-state verification passed\n")
