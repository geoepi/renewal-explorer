# Focused scenario/export verification.

source(file.path("app.R"))

demo <- make_demo_series(seed = 2026L, n_days = 90L)
reference <- run_demo_analysis(seed = 2026L, n_sim = 50L, background_rate = 0)
reference$settings$scenario_id <- "reference"
reference$settings$scenario_label <- "Reference scenario"
edited <- run_demo_analysis(seed = 2026L, n_sim = 50L, background_rate = 0.08)
edited$settings$scenario_id <- "edited"
edited$settings$scenario_label <- "Alternative scenario"

estimates <- scenario_estimate_export(reference)
settings <- scenario_settings_export(reference)
comparison <- scenario_comparison_table(reference, edited)

stopifnot(
  all(c("nowcast", "renewal_multiplier", "forecast") %in% unique(estimates$record_type)),
  nrow(estimates) == nrow(reference$demo$imported_data) +
    nrow(reference$rolling$summary) + nrow(reference$forecast$summary),
  all(c("scenario_id", "event_date", "window_end", "median", "lower_50",
        "upper_50", "lower_95", "upper_95", "result_status", "as_of_date",
        "seed", "n_sim") %in% names(estimates)),
  identical(settings$schema_version, "renewal-explorer.t5.v2"),
  nrow(settings$observations$all_imported) == nrow(reference$demo$imported_data),
  nrow(settings$observations$model_input) == nrow(reference$demo$data),
  nrow(comparison) == nrow(reference$forecast$summary)
)

future <- data.frame(
  event_date = demo$as_of + seq_len(7L),
  reported_count = c(4L, 3L, 5L, 2L, 6L, 4L, 1L)
)
extended <- rbind(demo$data, future)
extended_result <- run_analysis(
  data = demo$data, as_of = demo$as_of, completeness = demo$completeness,
  delay_curve = demo$delay_curve, renewal_weights = demo$renewal_weights,
  seed = 2026L, n_sim = 50L, background_rate = 0,
  imported_data = extended
)
extended_result$settings$scenario_id <- "reference"
extended_result$settings$scenario_label <- "Reference scenario"
extended_json <- scenario_settings_export(extended_result)
extended_estimates <- scenario_estimate_export(extended_result)
stopifnot(
  nrow(extended_json$observations$all_imported) == 97L,
  nrow(extended_json$observations$post_as_of_comparison) == 7L,
  sum(extended_estimates$record_type == "post_as_of_observation") == 7L,
  all(extended_estimates$observation_use[extended_estimates$record_type == "post_as_of_observation"] ==
        "post-as-of comparison observation")
)

# Export-state regression: withheld and incompatible forecast states retain
# explicit statuses and missing interval values rather than being silently
# converted to ordinary estimates.
withheld_result <- reference
withheld_result$forecast$summary$status[1:2] <- c("withheld", "incompatible trajectory(s)")
withheld_result$forecast$summary[1:2, c("median", "lower_50", "upper_50",
                                        "lower_95", "upper_95")] <- NA_real_
withheld_export <- scenario_estimate_export(withheld_result)
withheld_rows <- withheld_export[withheld_export$record_type == "forecast" &
                                   withheld_export$forecast_lead %in% 1:2, , drop = FALSE]
stopifnot(nrow(withheld_rows) == 2L,
          identical(as.character(withheld_rows$result_status),
                    c("withheld", "incompatible trajectory(s)")),
          all(is.na(withheld_rows$median)), all(is.na(withheld_rows$lower_95)),
          all(is.na(withheld_rows$upper_95)))

# Comparison regression checks: align on dates, and refuse incompatible origins,
# input datasets, or non-overlapping forecast horizons.
same_origin <- scenario_comparison_table(reference, edited)
different_origin <- reference
different_origin$demo$as_of <- as.Date(reference$demo$as_of) - 1L
different_origin$settings$scenario_label <- "Alternative scenario"
different_origin_table <- scenario_comparison_table(reference, different_origin)
stopifnot(any(grepl("Forecast date", names(same_origin), fixed = TRUE)),
          all(same_origin$`Forecast date` == fmt_date(edited$forecast$summary$forecast_date)),
          grepl("Not comparable", different_origin_table$`Comparison status`[[1]], fixed = TRUE))

different_horizon <- edited
different_horizon$forecast$summary <- edited$forecast$summary[seq_len(3L), , drop = FALSE]
horizon_table <- scenario_comparison_table(reference, different_horizon)
stopifnot(nrow(horizon_table) == 3L,
          grepl("horizons", horizon_table$`Comparison status`[[1]], fixed = TRUE))

no_overlap <- edited
no_overlap$forecast$summary$forecast_date <- as.Date(no_overlap$forecast$summary$forecast_date) + 100L
no_overlap_table <- scenario_comparison_table(reference, no_overlap)
stopifnot(grepl("do not overlap", no_overlap_table$`Comparison status`[[1]], fixed = TRUE))

shifted_dates <- edited
shifted_dates$forecast$summary$forecast_date <-
  as.Date(shifted_dates$forecast$summary$forecast_date) + 1L
shifted_table <- scenario_comparison_table(reference, shifted_dates)
stopifnot(nrow(shifted_table) == 6L,
          grepl("date sets differ", shifted_table$`Comparison status`[[1]], fixed = TRUE))

different_data <- edited
different_data$demo$data$reported_count[1] <- different_data$demo$data$reported_count[1] + 1L
different_data$demo$imported_data$reported_count[1] <- different_data$demo$imported_data$reported_count[1] + 1L
different_data_table <- scenario_comparison_table(reference, different_data)
stopifnot(grepl("datasets differ", different_data_table$`Comparison status`[[1]], fixed = TRUE))

shiny::testServer(server, {
  session$setInputs(
    data_source = "demo", scenario_role = "reference",
    scenario_label = "Reference scenario", n_sim = 50L, seed = 2026L,
    anchor_days = 14L, window_days = 21L, horizon = 7L,
    delay_text = "0,0.35\n1,0.25\n2,0.20\n3,0.20",
    renewal_text = "1,0.55\n2,0.25\n3,0.15\n4,0.05",
    completion_prior_mean = 8, completion_prior_weight = 1,
    multiplier_prior_mean = 1, multiplier_prior_sd = 1,
    background_rate = 0, scenario = "renewal"
  )
  session$setInputs(run = 1L)
  invisible(output$scenario_status)
  session$setInputs(
    scenario_role = "edited", scenario_label = "Alternative scenario",
    background_rate = 0.08, run = 2L
  )
  status_text <- output$scenario_status
  comparison_table <- output$scenario_comparison
  settings_html <- output$scenario_settings
  stopifnot(grepl("Reference scenario", status_text),
            grepl("Alternative scenario", status_text),
            nrow(comparison_table) == 7L,
            grepl("Changed", settings_html, fixed = TRUE),
            grepl("TRUE", settings_html, fixed = TRUE))
  try(session$setInputs(
    scenario_role = "edited", scenario_label = "Alternative scenario",
    renewal_text = "1,not-a-probability", run = 3L
  ), silent = TRUE)
  failed_status <- output$scenario_status
  stopifnot(grepl("Reference baseline: stored", failed_status, fixed = TRUE),
            grepl("Alternative scenario: stored", failed_status, fixed = TRUE))
})

cat("Scenario/export verification passed\n")
cat("estimate_rows:", nrow(estimates),
    "comparison_rows:", nrow(comparison),
    "post_as_of_export_rows:", nrow(extended_json$observations$post_as_of_comparison), "\n")
