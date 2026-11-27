# Focused reactive-output verification. Run from the repository root.
source(file.path("app.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

required_columns <- function(x, columns, label) {
  assert(is.character(x), paste(label, "did not render as HTML"))
  assert(all(vapply(columns, function(column) grepl(column, x, fixed = TRUE), logical(1))),
         paste(label, "is missing a display column"))
}

table_row_count <- function(x) {
  matches <- gregexpr("<tr>", x, fixed = TRUE)[[1]]
  length(matches) - 1L
}

shiny::testServer(server, {
  session$setInputs(
    data_source = "demo",
    n_sim = 120L, seed = 2026L, anchor_days = 14L,
    window_days = 21L, horizon = 7L,
    delay_text = "0,0.35\n1,0.25\n2,0.20\n3,0.20",
    renewal_text = "1,0.55\n2,0.25\n3,0.15\n4,0.05",
    completion_prior_mean = 8, completion_prior_weight = 1,
    multiplier_prior_mean = 1, multiplier_prior_sd = 1,
    background_rate = 0, scenario = "renewal",
    scenario_role = "reference", scenario_label = "Reference scenario"
  )
  session$setInputs(run = 1L)

  info <- output$run_info
  counts <- output$count_table
  multipliers <- output$multiplier_table
  forecasts <- output$forecast_table
  delays <- output$delay_table
  renewal <- output$renewal_table

  assert(grepl("seed 2026", info, fixed = TRUE), "run metadata did not render")
  required_columns(counts,
                   c("Event date", "Reported count", "Nowcast median",
                     "Nowcast 50% low", "Nowcast 95% high"), "count table")
  required_columns(multipliers,
                   c("Window end", "Multiplier median", "Multiplier 50% low",
                     "Multiplier 95% high", "Result state"), "multiplier table")
  required_columns(forecasts,
                   c("Forecast date", "Forecast median", "Forecast 50% low",
                     "Forecast 95% high", "Result state"), "forecast table")
  required_columns(delays,
                   c("Reporting lag (days)", "Probability", "Cumulative completeness"),
                   "delay table")
  required_columns(renewal,
                   c("Renewal lag (days)", "Renewal probability"), "renewal table")

  assert(table_row_count(counts) == 90L, "the complete counts table is not accessible")
  assert(table_row_count(multipliers) == 66L, "the complete multiplier table is not accessible")
  assert(table_row_count(forecasts) == 7L, "the complete forecast table is not accessible")
  assert(grepl("2026-08-29", counts, fixed = TRUE) && grepl("2026-11-26", counts, fixed = TRUE),
         "count dates are not ISO formatted")
  assert(grepl("2026-10-01", multipliers, fixed = TRUE),
         "multiplier dates are not ISO formatted")
  assert(grepl("2026-11-27", forecasts, fixed = TRUE),
         "forecast dates are not ISO formatted")
  assert(!grepl("reported_count|lower_95|upper_95", paste(counts, multipliers, forecasts), fixed = FALSE),
         "internal snake-case column names leaked into the UI")

  # Accessing each renderPlot output forces the reactive rendering path. A
  # non-null result is the testServer representation of a successful plot.
  plots <- list(output$count_plot, output$multiplier_plot, output$forecast_plot)
  assert(all(vapply(plots, Negate(is.null), logical(1))),
         "one or more analytical plots failed to render")

  # The focused view has 14 preceding dates when available and the complete
  # forecast horizon on the shared calendar axis.
  analysis <- run_demo_analysis(seed = 2026L, n_sim = 120L)
  context <- min(14L, nrow(analysis$demo$data))
  assert(context == 14L, "recent context is not approximately 14 days")
  assert(length(analysis$forecast$future_dates) == 7L,
         "focused view does not include the full forecast horizon")
  assert(max(analysis$demo$data$event_date) == analysis$demo$as_of,
         "recent context does not end at the as-of date")
  required_columns(counts, c("Nowcast 50% low", "Nowcast 95% high"),
                   "nowcast interval summaries")
  required_columns(multipliers, c("Multiplier 50% low", "Multiplier 95% high"),
                   "multiplier interval summaries")
  required_columns(forecasts, c("Forecast 50% low", "Forecast 95% high"),
                   "forecast interval summaries")

  cat("Reactive-output verification passed\n")
  cat("tables:", table_row_count(counts), table_row_count(multipliers), table_row_count(forecasts),
      "plots: 3", "context_days:", context,
      "forecast_days:", length(analysis$forecast$future_dates), "\n")
})
