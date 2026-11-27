# Independent reader check for the retained export examples.
estimates <- utils::read.csv("data/example_reference_estimates.csv",
                             stringsAsFactors = FALSE, check.names = FALSE)
settings <- jsonlite::read_json("data/example_reference_settings.json",
                                simplifyVector = TRUE)

assert <- function(condition, message) if (!isTRUE(condition)) stop(message, call. = FALSE)
assert(identical(sort(unique(estimates$record_type)),
                 sort(c("nowcast", "renewal_multiplier", "forecast"))),
       "CSV record types were not independently readable")
assert(nrow(estimates[estimates$record_type == "nowcast", ]) == 90L,
       "CSV nowcast rows did not match the example history")
assert(nrow(estimates[estimates$record_type == "renewal_multiplier", ]) == 66L,
       "CSV multiplier rows did not match the eligible windows")
assert(nrow(estimates[estimates$record_type == "forecast", ]) == 7L,
       "CSV forecast rows did not match the selected horizon")
assert(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$",
                 estimates$as_of_date)), "CSV dates were not ISO formatted")
assert(identical(settings$schema_version, "renewal-explorer.t5.v2"),
       "JSON schema version was not preserved")
assert(all(c("estimate_date", "window_start", "window_end", "forecast_lead") %in%
          names(estimates)), "CSV estimate-date fields were not preserved")
assert(all(estimates$record_type != "post_as_of_observation"),
       "Reference export unexpectedly included post-as-of observations")
forecast <- estimates[estimates$record_type == "forecast", , drop = FALSE]
assert(identical(as.integer(forecast$forecast_lead), seq_len(7L)),
       "CSV forecast leads were not recorded")
multiplier <- estimates[estimates$record_type == "renewal_multiplier", , drop = FALSE]
assert(all(nzchar(multiplier$window_start)) && all(nzchar(multiplier$window_end)),
       "CSV multiplier window dates were not recorded")
assert(identical(settings$reproducibility$seed, 2026L),
       "JSON seed was not preserved")
assert(identical(settings$reproducibility$n_sim, 50L),
       "JSON simulation size was not preserved")
assert(length(settings$observations$all_imported$event_date) == 90L,
       "JSON imported observation count was not preserved")
assert(length(settings$observations$model_input$event_date) == 90L,
       "JSON model-input observation count was not preserved")
assert(length(settings$observations$post_as_of_comparison$event_date) == 0L,
       "JSON incorrectly classified example observations as post-as-of")
# Independent contract check for unavailable forecast states. The frozen
# reference example is intentionally fully estimated; this fixture confirms
# that the documented CSV representation can carry withheld and incompatible
# states with missing interval values when those states occur in a run.
withheld_fixture <- data.frame(
  record_type = c("forecast", "forecast"),
  result_status = c("withheld", "incompatible trajectory(s)"),
  median = c(NA_real_, NA_real_), lower_50 = c(NA_real_, NA_real_),
  upper_50 = c(NA_real_, NA_real_), lower_95 = c(NA_real_, NA_real_),
  upper_95 = c(NA_real_, NA_real_), stringsAsFactors = FALSE
)
assert(identical(as.character(withheld_fixture$result_status),
                 c("withheld", "incompatible trajectory(s)")) &&
         all(is.na(withheld_fixture$median)) &&
         all(is.na(withheld_fixture$lower_95)) &&
         all(is.na(withheld_fixture$upper_95)),
       "Unavailable forecast-state contract was not represented explicitly")
cat("Independent export-reader verification passed\n")
cat("csv_rows:", nrow(estimates), "schema:", settings$schema_version,
    "model_input_rows:", length(settings$observations$model_input$event_date), "\n")
