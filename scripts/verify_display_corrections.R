# Focused verification for the accepted display and usability corrections.
source(file.path("app.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

example_path <- file.path("data", "example_event_counts.csv")
assert(file.exists(example_path), "example CSV is missing")
raw_example <- read_event_count_csv(example_path)
assert(isTRUE(raw_example$ok), paste(raw_example$messages, collapse = " "))
validated_example <- validate_event_series(raw_example$data, as.Date("2026-11-26"))
assert(isTRUE(validated_example$ok), paste(validated_example$messages, collapse = " "))
assert(nrow(validated_example$data) >= 35L, "example CSV does not provide sufficient history")
assert(all(validated_example$data$reported_count >= 0L), "example has negative counts")
assert(all(validated_example$data$reported_count == floor(validated_example$data$reported_count)),
       "example counts are not integers")
assert(max(validated_example$data$event_date) == as.Date("2026-11-26"),
       "example does not end at the declared as-of date")

guidance <- paste(csv_guidance_lines, collapse = "\n")
guidance_terms <- c(
  "event_date", "reported_count", "YYYY-MM-DD", "nonnegative integer",
  "one record for every calendar day", "explicit 0", "analysis/as-of date",
  "event-date counts rather than report-date counts"
)
assert(all(vapply(guidance_terms, grepl, logical(1), x = guidance, fixed = TRUE)),
       "upload guidance does not cover the input contract")
rendered_ui <- htmltools::renderTags(ui)$html
assert(grepl("Download example CSV", rendered_ui, fixed = TRUE),
       "download example control is not visible in the CSV UI")
assert(grepl("Validate and load CSV", rendered_ui, fixed = TRUE),
       "CSV load control is not visible")

delay <- delay_curve_from_table(parse_probability_table(
  "0,0.35\n1,0.25\n2,0.20\n3,0.20", "delay"
))
renewal <- parse_probability_table("1,0.55\n2,0.25\n3,0.15\n4,0.05", "renewal")
completeness <- completeness_from_delay(
  validated_example$data$event_date, validated_example$as_of, delay
)
analysis_a <- run_analysis(
  data = validated_example$data, as_of = validated_example$as_of,
  completeness = completeness, delay_curve = delay,
  renewal_weights = renewal, seed = 2026L, n_sim = 50L,
  anchor_days = 14L, window_days = 21L, horizon = 7L,
  completion_prior_mean = 8, completion_prior_weight = 1,
  multiplier_prior_mean = 1, multiplier_prior_sd = 1,
  background_rate = 0, source = "User CSV", scenario = "renewal"
)
analysis_b <- run_analysis(
  data = validated_example$data, as_of = validated_example$as_of,
  completeness = completeness, delay_curve = delay,
  renewal_weights = renewal, seed = 2026L, n_sim = 50L,
  anchor_days = 14L, window_days = 21L, horizon = 7L,
  completion_prior_mean = 8, completion_prior_weight = 1,
  multiplier_prior_mean = 1, multiplier_prior_sd = 1,
  background_rate = 0, source = "User CSV", scenario = "renewal"
)
assert(identical(analysis_a$completion$completed, analysis_b$completion$completed),
       "completed-count trajectories changed under identical settings")
assert(identical(analysis_a$rolling$paths, analysis_b$rolling$paths),
       "multiplier trajectories changed under identical settings")
assert(identical(analysis_a$forecast$paths, analysis_b$forecast$paths),
       "forecast trajectories changed under identical settings")

plot_data <- forecast_plot_data(analysis_a)
assert(isTRUE(plot_data$anchor_used), "valid forecast did not receive a nowcast anchor")
assert(length(plot_data$plot_forecast_dates) == nrow(analysis_a$forecast$summary) + 1L,
       "plot anchor changed the analytical forecast record count")
assert(nrow(analysis_a$forecast$summary) == length(analysis_a$forecast$future_dates),
       "analytical forecast horizon changed")

path <- tempfile(fileext = ".csv")
utils::write.csv(validated_example$data, path, row.names = FALSE)
on.exit(unlink(path), add = TRUE)
shiny::testServer(server, {
  session$setInputs(
    data_source = "csv",
    csv_file = list(datapath = path, name = "example_event_counts.csv", type = "text/csv",
                    size = file.info(path)$size),
    as_of_date = as.Date("2026-11-26"),
    n_sim = 50L, seed = 2026L, anchor_days = 14L,
    window_days = 21L, horizon = 7L, background_rate = 0,
    scenario = "renewal", scenario_role = "reference",
    scenario_label = "Reference scenario",
    delay_text = "0,0.35\n1,0.25\n2,0.20\n3,0.20",
    renewal_text = "1,0.55\n2,0.25\n3,0.15\n4,0.05",
    completion_prior_mean = 8, completion_prior_weight = 1,
    multiplier_prior_mean = 1, multiplier_prior_sd = 1
  )
  session$setInputs(load_csv = 1L)
  session$setInputs(run = 1L)
  assert(grepl("User CSV", output$run_info, fixed = TRUE),
         "example CSV did not reach the applied analysis")
  assert(!is.null(output$forecast_plot), "forecast plot did not render")
  assert(grepl("Forecast date", output$forecast_table, fixed = TRUE),
         "forecast table did not render")
})

cat("Correction verification passed\n")
cat("example_rows:", nrow(validated_example$data),
    "forecast_rows:", nrow(analysis_a$forecast$summary),
    "plot_anchor_rows:", length(plot_data$plot_forecast_dates), "\n")
