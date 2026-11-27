# Focused verification for retained post-as-of observations.
source(file.path("app.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

demo <- make_demo_series(seed = 2026L)
future_dates <- demo$as_of + seq_len(7L)
future_counts <- c(4L, 3L, 5L, 2L, 6L, 4L, 1L)
extended <- rbind(
  demo$data,
  data.frame(event_date = future_dates, reported_count = future_counts)
)

validated <- validate_event_series(extended, demo$as_of)
assert(isTRUE(validated$ok), paste(validated$messages, collapse = " "))
assert(nrow(validated$data) == 97L, "post-as-of rows were not retained")

delay <- delay_curve_from_table(parse_probability_table(
  "0,0.35\n1,0.25\n2,0.20\n3,0.20", "delay"
))
renewal <- parse_probability_table("1,0.55\n2,0.25\n3,0.15\n4,0.05", "renewal")
dataset <- prepare_user_dataset(validated, demo$as_of, delay, renewal)
assert(nrow(dataset$imported_data) == 97L, "prepared data lost imported rows")
assert(nrow(dataset$data) == 90L, "analysis subset does not end at the as-of date")
assert(nrow(dataset$post_as_of_data) == 7L, "post-as-of comparison subset is incorrect")
assert(max(dataset$data$event_date) == demo$as_of, "analysis subset extends past the as-of date")

run_settings <- list(
  seed = 2026L, n_sim = 60L, anchor_days = 14L, window_days = 21L,
  horizon = 7L, completion_prior_mean = 8, completion_prior_weight = 1,
  multiplier_prior_mean = 1, multiplier_prior_sd = 1,
  background_rate = 0, source = "User CSV", scenario = "renewal"
)
analysis_full <- do.call(run_analysis, c(
  list(data = dataset$data, as_of = dataset$as_of,
       completeness = dataset$completeness, delay_curve = dataset$delay_curve,
       renewal_weights = dataset$renewal_weights, imported_data = dataset$imported_data),
  run_settings
))
truncated <- extended[as.Date(extended$event_date) <= demo$as_of, , drop = FALSE]
truncated_valid <- validate_event_series(truncated, demo$as_of)
truncated_dataset <- prepare_user_dataset(truncated_valid, demo$as_of, delay, renewal)
analysis_truncated <- do.call(run_analysis, c(
  list(data = truncated_dataset$data, as_of = truncated_dataset$as_of,
       completeness = truncated_dataset$completeness, delay_curve = truncated_dataset$delay_curve,
       renewal_weights = truncated_dataset$renewal_weights, imported_data = truncated_dataset$imported_data),
  run_settings
))
assert(identical(analysis_full$completion$completed, analysis_truncated$completion$completed),
       "post-as-of observations changed completion trajectories")
assert(identical(analysis_full$rolling$paths, analysis_truncated$rolling$paths),
       "post-as-of observations changed multiplier trajectories")
assert(identical(analysis_full$forecast$paths, analysis_truncated$forecast$paths),
       "post-as-of observations changed forecast trajectories")
assert(identical(analysis_full$forecast$future_dates, demo$as_of + seq_len(7L)),
       "forecast horizon did not begin immediately after the as-of date")

changed_future <- extended
changed_future$reported_count[as.Date(changed_future$event_date) > demo$as_of] <- 99L
changed_valid <- validate_event_series(changed_future, demo$as_of)
changed_dataset <- prepare_user_dataset(changed_valid, demo$as_of, delay, renewal)
analysis_changed <- do.call(run_analysis, c(
  list(data = changed_dataset$data, as_of = changed_dataset$as_of,
       completeness = changed_dataset$completeness, delay_curve = changed_dataset$delay_curve,
       renewal_weights = changed_dataset$renewal_weights, imported_data = changed_dataset$imported_data),
  run_settings
))
assert(identical(analysis_full$completion$completed, analysis_changed$completion$completed),
       "changing only post-as-of counts changed completion trajectories")
assert(identical(analysis_full$rolling$paths, analysis_changed$rolling$paths),
       "changing only post-as-of counts changed multiplier trajectories")
assert(identical(analysis_full$forecast$paths, analysis_changed$forecast$paths),
       "changing only post-as-of counts changed forecast trajectories")

earlier_as_of <- demo$as_of - 7L
earlier_full_valid <- validate_event_series(extended, earlier_as_of)
earlier_full <- prepare_user_dataset(earlier_full_valid, earlier_as_of, delay, renewal)
earlier_truncated_data <- extended[as.Date(extended$event_date) <= earlier_as_of, , drop = FALSE]
earlier_truncated_valid <- validate_event_series(earlier_truncated_data, earlier_as_of)
earlier_truncated <- prepare_user_dataset(earlier_truncated_valid, earlier_as_of, delay, renewal)
earlier_full_run <- do.call(run_analysis, c(
  list(data = earlier_full$data, as_of = earlier_full$as_of,
       completeness = earlier_full$completeness, delay_curve = earlier_full$delay_curve,
       renewal_weights = earlier_full$renewal_weights, imported_data = earlier_full$imported_data),
  run_settings
))
earlier_truncated_run <- do.call(run_analysis, c(
  list(data = earlier_truncated$data, as_of = earlier_truncated$as_of,
       completeness = earlier_truncated$completeness, delay_curve = earlier_truncated$delay_curve,
       renewal_weights = earlier_truncated$renewal_weights, imported_data = earlier_truncated$imported_data),
  run_settings
))
assert(identical(earlier_full_run$forecast$paths, earlier_truncated_run$forecast$paths),
       "earlier-origin analysis differs between full and truncated inputs")
assert(max(earlier_full_run$demo$data$event_date) == earlier_as_of,
       "earlier-origin analysis did not end at the selected date")

count_table <- counts_for_display(counts_for_result_display(analysis_full))
forecast_table <- forecast_for_display(analysis_full$forecast$summary,
                                       imported_data_for_result(analysis_full))
assert(nrow(count_table) == 97L, "counts table omitted imported observations")
assert(any(count_table$`Observation use` == "Post-as-of comparison"),
       "counts table did not distinguish post-as-of observations")
assert("Imported observed count" %in% names(forecast_table),
       "forecast table lacks imported observed count")
assert(any(forecast_table$`Imported observed count` != "—"),
       "forecast table did not show observations overlapping the horizon")
plot_data <- forecast_plot_data(analysis_full)
assert(max(plot_data$observed$event_date) == max(future_dates),
       "forecast plot omitted observations overlapping the forecast horizon")
assert(length(plot_data$plot_forecast_dates) == nrow(analysis_full$forecast$summary) + 1L,
       "visual anchor changed the analytical forecast row count")

app_source <- paste(readLines("app.R", warn = FALSE), collapse = "\n")
plot_start <- regexpr("plot_recent_forecast <-", app_source)[[1]]
plot_source <- substring(app_source, plot_start)
segment_pos <- regexpr("segments\\(", plot_source)
ribbon_pos <- regexpr("plot_segmented_ribbon", plot_source)
assert(segment_pos[[1]] > 0L && ribbon_pos[[1]] > segment_pos[[1]],
       "observed bars are not drawn before uncertainty ribbons")

path <- tempfile(fileext = ".csv")
utils::write.csv(extended, path, row.names = FALSE)
on.exit(unlink(path), add = TRUE)
shiny::testServer(server, {
  session$setInputs(
    data_source = "csv",
    csv_file = list(datapath = path, name = "extended.csv", type = "text/csv",
                    size = file.info(path)$size),
    as_of_date = demo$as_of, n_sim = 50L, seed = 2026L,
    anchor_days = 14L, window_days = 21L, horizon = 7L,
    background_rate = 0, scenario = "renewal",
    scenario_role = "reference", scenario_label = "Reference scenario",
    delay_text = "0,0.35\n1,0.25\n2,0.20\n3,0.20",
    renewal_text = "1,0.55\n2,0.25\n3,0.15\n4,0.05",
    completion_prior_mean = 8, completion_prior_weight = 1,
    multiplier_prior_mean = 1, multiplier_prior_sd = 1
  )
  session$setInputs(load_csv = 1L)
  session$setInputs(run = 1L)
  assert(grepl("post-as-of comparison observations: 7", output$run_info, fixed = TRUE),
         "run metadata did not retain the imported comparison rows")
  assert(grepl("2026-12-03", output$data_preview, fixed = TRUE),
         "data preview omitted the final imported observation")
  assert(grepl("Post-as-of comparison", output$count_table, fixed = TRUE),
         "counts table omitted post-as-of status")
  assert(grepl("Imported observed count", output$forecast_table, fixed = TRUE),
         "forecast table omitted imported observations")
  assert(!is.null(output$count_plot) && !is.null(output$forecast_plot),
         "updated plots did not render")

  session$setInputs(as_of_date = earlier_as_of, run = 2L)
  assert(grepl(fmt_date(earlier_as_of), output$run_info, fixed = TRUE),
         "changing the as-of date did not rebase the applied analysis")
  assert(grepl("2026-12-03", output$data_preview, fixed = TRUE),
         "changing the as-of date discarded imported observations")
})

cat("Post-as-of retention verification passed\n")
cat("imported_rows:", nrow(dataset$imported_data),
    "analysis_rows:", nrow(dataset$data),
    "comparison_rows:", nrow(dataset$post_as_of_data),
    "forecast_days:", nrow(analysis_full$forecast$summary), "\n")
