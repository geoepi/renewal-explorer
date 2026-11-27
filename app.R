library(shiny)

source(file.path("R", "renewal_model.R"))
source(file.path("R", "data_validation.R"))

fmt_date <- function(x) format(as.Date(x), "%Y-%m-%d")
fmt_number <- function(x, digits = 3) {
  ifelse(is.na(x), "—", formatC(x, format = "fg", digits = digits, flag = "#"))
}
fmt_count <- function(x) {
  ifelse(is.na(x), "—", formatC(as.integer(round(x)), format = "d"))
}
fmt_fraction <- function(x) ifelse(is.na(x), "—", sprintf("%.1f%%", 100 * x))

counts_for_display <- function(x) {
  observation_use <- if ("observation_use" %in% names(x)) {
    x$observation_use
  } else {
    rep("Model-input observation", nrow(x))
  }
  data.frame(
    `Event date` = fmt_date(x$event_date),
    `Observation use` = observation_use,
    `Reported count` = fmt_count(x$reported_count),
    `Nowcast median` = fmt_number(x$median),
    `Nowcast 50% low` = fmt_number(x$lower_50),
    `Nowcast 50% high` = fmt_number(x$upper_50),
    `Nowcast 95% low` = fmt_number(x$lower_95),
    `Nowcast 95% high` = fmt_number(x$upper_95),
    check.names = FALSE
  )
}

multiplier_for_display <- function(summary, status) {
  data.frame(
    `Window end` = fmt_date(summary$window_end),
    `Multiplier median` = fmt_number(summary$median),
    `Multiplier 50% low` = fmt_number(summary$lower_50),
    `Multiplier 50% high` = fmt_number(summary$upper_50),
    `Multiplier 95% low` = fmt_number(summary$lower_95),
    `Multiplier 95% high` = fmt_number(summary$upper_95),
    `Incompatible trajectories` = fmt_count(status$n_incompatible),
    `Incompatible fraction` = fmt_fraction(status$fraction_incompatible),
    `Numerical failures` = fmt_count(status$n_numerical_failure),
    `Numerical failure fraction` = fmt_fraction(status$fraction_numerical_failure),
    `Result state` = summary$status,
    check.names = FALSE
  )
}

forecast_for_display <- function(x, imported_data = NULL) {
  imported_count <- rep(NA_real_, nrow(x))
  if (!is.null(imported_data) && nrow(x)) {
    matched <- match(as.Date(x$forecast_date), as.Date(imported_data$event_date))
    imported_count <- imported_data$reported_count[matched]
  }
  data.frame(
    `Forecast date` = fmt_date(x$forecast_date),
    `Imported observed count` = fmt_count(imported_count),
    `Forecast median` = fmt_number(x$median),
    `Forecast 50% low` = fmt_number(x$lower_50),
    `Forecast 50% high` = fmt_number(x$upper_50),
    `Forecast 95% low` = fmt_number(x$lower_95),
    `Forecast 95% high` = fmt_number(x$upper_95),
    `Result state` = x$status,
    check.names = FALSE
  )
}

imported_data_for_result <- function(x) {
  if (!is.null(x$demo$imported_data)) x$demo$imported_data else x$demo$data
}

scenario_label_for_result <- function(x) {
  if (!is.null(x$settings$scenario_label) && nzchar(x$settings$scenario_label)) {
    x$settings$scenario_label
  } else {
    x$settings$scenario_id %||% "Scenario"
  }
}

scenario_id_for_result <- function(x) {
  if (!is.null(x$settings$scenario_id) && nzchar(x$settings$scenario_id)) {
    x$settings$scenario_id
  } else {
    "reference"
  }
}

export_observations <- function(x, subset = c("all", "model_input", "post_as_of")) {
  subset <- match.arg(subset)
  imported <- imported_data_for_result(x)
  dates <- as.Date(imported$event_date)
  if (subset == "model_input") imported <- imported[dates <= as.Date(x$demo$as_of), , drop = FALSE]
  if (subset == "post_as_of") imported <- imported[dates > as.Date(x$demo$as_of), , drop = FALSE]
  data.frame(
    event_date = fmt_date(imported$event_date),
    reported_count = as.numeric(imported$reported_count),
    observation_use = ifelse(as.Date(imported$event_date) <= as.Date(x$demo$as_of),
                             "model-input observation", "post-as-of comparison"),
    stringsAsFactors = FALSE
  )
}

scenario_estimate_export <- function(x) {
  scenario_id <- scenario_id_for_result(x)
  scenario_label <- scenario_label_for_result(x)
  settings <- x$settings
  base <- function(record_type, estimate_date = NA_character_, event_date = NA_character_,
                   window_start = NA_character_, window_end = NA_character_,
                   forecast_lead = NA_integer_,
                   observation_use = NA_character_, reported_count = NA_real_,
                   median = NA_real_, lower_50 = NA_real_, upper_50 = NA_real_,
                   lower_95 = NA_real_, upper_95 = NA_real_, status = NA_character_) {
    data.frame(
      scenario_id = scenario_id, scenario_label = scenario_label,
      record_type = record_type, estimate_date = estimate_date,
      event_date = event_date, window_start = window_start, window_end = window_end,
      forecast_lead = forecast_lead,
      observation_use = observation_use, reported_count = reported_count,
      median = median, lower_50 = lower_50, upper_50 = upper_50,
      lower_95 = lower_95, upper_95 = upper_95, result_status = status,
      as_of_date = fmt_date(x$demo$as_of), seed = as.integer(settings$seed),
      n_sim = as.integer(settings$n_sim), stringsAsFactors = FALSE
    )
  }
  imported <- imported_data_for_result(x)
  imported_dates <- as.Date(imported$event_date)
  nowcast <- x$completed_summary
  nowcast_match <- match(imported_dates, as.Date(nowcast$event_date))
  nowcast_type <- ifelse(imported_dates <= as.Date(x$demo$as_of),
                         "nowcast", "post_as_of_observation")
  nowcast_rows <- base(
    nowcast_type, estimate_date = fmt_date(imported$event_date),
    event_date = fmt_date(imported$event_date),
    observation_use = ifelse(imported_dates <= as.Date(x$demo$as_of),
                             "model-input observation", "post-as-of comparison observation"),
    reported_count = as.numeric(imported$reported_count),
    median = nowcast$median[nowcast_match], lower_50 = nowcast$lower_50[nowcast_match],
    upper_50 = nowcast$upper_50[nowcast_match], lower_95 = nowcast$lower_95[nowcast_match],
    upper_95 = nowcast$upper_95[nowcast_match],
    status = ifelse(imported_dates <= as.Date(x$demo$as_of), "estimated", "unavailable post-as-of")
  )
  rolling <- x$rolling$summary
  rolling_status <- x$rolling$status
  multiplier_rows <- base(
    "renewal_multiplier", estimate_date = fmt_date(rolling$window_end),
    window_start = fmt_date(as.Date(rolling$window_end) - as.integer(x$settings$window_days) + 1L),
    window_end = fmt_date(rolling$window_end),
    median = rolling$median, lower_50 = rolling$lower_50, upper_50 = rolling$upper_50,
    lower_95 = rolling$lower_95, upper_95 = rolling$upper_95,
    status = rolling$status
  )
  forecast <- x$forecast$summary
  forecast_dates <- as.Date(forecast$forecast_date)
  forecast_match <- match(forecast_dates, imported_dates)
  forecast_rows <- base(
    "forecast", estimate_date = fmt_date(forecast_dates), event_date = fmt_date(forecast_dates),
    forecast_lead = as.integer(forecast_dates - as.Date(x$demo$as_of)),
    observation_use = ifelse(is.na(forecast_match), "forecast horizon", "post-as-of comparison observation"),
    reported_count = imported$reported_count[forecast_match],
    median = forecast$median, lower_50 = forecast$lower_50, upper_50 = forecast$upper_50,
    lower_95 = forecast$lower_95, upper_95 = forecast$upper_95,
    status = forecast$status
  )
  nowcast_rows$window_start <- NA_character_
  nowcast_rows$window_end <- NA_character_
  multiplier_rows$event_date <- NA_character_
  multiplier_rows$forecast_lead <- NA_integer_
  forecast_rows$window_start <- NA_character_
  forecast_rows$window_end <- NA_character_
  out <- rbind(nowcast_rows, multiplier_rows, forecast_rows)
  out$record_type <- as.character(out$record_type)
  out
}

scenario_settings_export <- function(x) {
  imported <- export_observations(x, "all")
  list(
    schema_version = "renewal-explorer.t5.v2",
    scenario_id = scenario_id_for_result(x),
    scenario_label = scenario_label_for_result(x),
    applied_settings = x$settings,
    analysis_date = fmt_date(x$demo$as_of),
    as_of_date = fmt_date(x$demo$as_of),
    reproducibility = list(seed = as.integer(x$settings$seed), n_sim = as.integer(x$settings$n_sim)),
    assumptions = list(
      reporting_delay = x$demo$delay_curve,
      renewal_interval = x$demo$renewal_weights,
      completion_prior = list(mean = x$settings$completion_prior_mean,
                              weight = x$settings$completion_prior_weight),
      multiplier_prior = list(mean = x$settings$multiplier_prior_mean,
                              sd = x$settings$multiplier_prior_sd),
      background_rate = x$settings$background_rate,
      anchor_days = x$settings$anchor_days,
      window_days = x$settings$window_days,
      horizon = x$settings$horizon
    ),
    observations = list(
      all_imported = imported,
      model_input = export_observations(x, "model_input"),
      post_as_of_comparison = export_observations(x, "post_as_of")
    ),
    diagnostics = list(
      rolling_status = x$rolling$status,
      forecast_status = x$forecast$summary$status,
      forecast_withheld = all(is.na(x$forecast$summary$median))
    )
  )
}

scenario_model_input <- function(x) {
  imported <- imported_data_for_result(x)
  dates <- as.Date(imported$event_date)
  imported[dates <= as.Date(x$demo$as_of), c("event_date", "reported_count"), drop = FALSE]
}

scenario_input_equal <- function(reference, alternative, subset = c("model_input", "all")) {
  subset <- match.arg(subset)
  ref <- if (subset == "model_input") scenario_model_input(reference) else imported_data_for_result(reference)
  alt <- if (subset == "model_input") scenario_model_input(alternative) else imported_data_for_result(alternative)
  identical(as.Date(ref$event_date), as.Date(alt$event_date)) &&
    identical(as.numeric(ref$reported_count), as.numeric(alt$reported_count))
}

scenario_comparison_metadata <- function(reference, alternative) {
  ref_forecast <- reference$forecast$summary
  alt_forecast <- alternative$forecast$summary
  ref_dates <- as.Date(ref_forecast$forecast_date)
  alt_dates <- as.Date(alt_forecast$forecast_date)
  overlap <- sort(intersect(ref_dates, alt_dates))
  same_date_set <- identical(sort(ref_dates), sort(alt_dates))
  same_as_of <- identical(as.Date(reference$demo$as_of), as.Date(alternative$demo$as_of))
  same_model_input <- scenario_input_equal(reference, alternative, "model_input")
  same_imported <- scenario_input_equal(reference, alternative, "all")
  if (!same_model_input) {
    status <- "Not comparable: model-input datasets differ"
    comparable <- FALSE
  } else if (!same_as_of) {
    status <- "Not comparable: applied as-of dates differ"
    comparable <- FALSE
  } else if (!length(overlap)) {
    status <- "Not comparable: forecast dates do not overlap"
    comparable <- FALSE
  } else if (!same_date_set && length(ref_dates) != length(alt_dates)) {
    status <- "Comparable on overlapping dates; forecast horizons and date sets differ"
    comparable <- TRUE
  } else if (length(ref_dates) != length(alt_dates)) {
    status <- "Comparable on overlapping dates; forecast horizons differ"
    comparable <- TRUE
  } else if (!same_date_set) {
    status <- "Comparable on overlapping dates; forecast date sets differ"
    comparable <- TRUE
  } else if (!same_imported) {
    status <- "Comparable model inputs; post-as-of comparison observations differ"
    comparable <- TRUE
  } else {
    status <- "Comparable forecast dates and model inputs"
    comparable <- TRUE
  }
  list(
    comparable = comparable, status = status, overlap = overlap,
    reference_as_of = as.Date(reference$demo$as_of),
    alternative_as_of = as.Date(alternative$demo$as_of),
    reference_horizon = length(ref_dates), alternative_horizon = length(alt_dates)
  )
}

scenario_comparison_table <- function(reference, alternative) {
  if (is.null(reference) || is.null(alternative)) return(data.frame())
  metadata <- scenario_comparison_metadata(reference, alternative)
  if (!metadata$comparable) {
    return(data.frame(
      `Comparison status` = metadata$status,
      `Reference as-of` = fmt_date(metadata$reference_as_of),
      `Alternative as-of` = fmt_date(metadata$alternative_as_of),
      `Reference horizon (days)` = metadata$reference_horizon,
      `Alternative horizon (days)` = metadata$alternative_horizon,
      `Overlapping forecast dates` = length(metadata$overlap),
      check.names = FALSE, stringsAsFactors = FALSE
    ))
  }
  ref <- reference$forecast$summary
  alt <- alternative$forecast$summary
  ref_match <- match(metadata$overlap, as.Date(ref$forecast_date))
  alt_match <- match(metadata$overlap, as.Date(alt$forecast_date))
  data.frame(
    `Comparison status` = rep(metadata$status, length(metadata$overlap)),
    `Forecast date` = fmt_date(metadata$overlap),
    `Reference median` = fmt_number(ref$median[ref_match]),
    `Reference 95% interval` = paste(fmt_number(ref$lower_95[ref_match]),
                                     fmt_number(ref$upper_95[ref_match]), sep = " – "),
    `Alternative median` = fmt_number(alt$median[alt_match]),
    `Alternative 95% interval` = paste(fmt_number(alt$lower_95[alt_match]),
                                       fmt_number(alt$upper_95[alt_match]), sep = " – "),
    `Median difference` = fmt_number(alt$median[alt_match] - ref$median[ref_match]),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

scenario_comparison_note <- function(reference, alternative) {
  if (is.null(reference) || is.null(alternative)) {
    return("Run and store both the reference baseline and an alternative scenario to compare them.")
  }
  metadata <- scenario_comparison_metadata(reference, alternative)
  paste0(metadata$status, ". Reference as-of ", fmt_date(metadata$reference_as_of),
         "; alternative as-of ", fmt_date(metadata$alternative_as_of),
         "; overlapping forecast dates: ", length(metadata$overlap), ".")
}

scenario_settings_comparison_table <- function(reference, edited) {
  if (is.null(reference) || is.null(edited)) return(data.frame())
  keys <- c(
    "scenario_label", "seed", "n_sim", "anchor_days", "window_days", "horizon",
    "completion_prior_mean", "completion_prior_weight", "multiplier_prior_mean",
    "multiplier_prior_sd", "background_rate", "scenario"
  )
  labels <- c(
    scenario_label = "Scenario name", seed = "Random seed", n_sim = "Monte Carlo trajectories",
    anchor_days = "Nowcast anchoring window (days)", window_days = "Rolling multiplier window (days)",
    horizon = "Forecast horizon (days)", completion_prior_mean = "Completed-count prior mean",
    completion_prior_weight = "Completed-count prior weight", multiplier_prior_mean = "Multiplier prior mean",
    multiplier_prior_sd = "Multiplier prior SD", background_rate = "Background rate (events/day)",
    scenario = "Synthetic scenario"
  )
  value <- function(key, x) {
    v <- x$settings[[key]]
    if (length(v) == 0L || is.null(v)) return(NA_character_)
    if (is.numeric(v)) return(formatC(v, format = "fg", digits = 6, flag = "#"))
    as.character(v)
  }
  data.frame(
    `Setting` = unname(labels[keys]),
    `Reference (baseline)` = vapply(keys, value, character(1), x = reference),
    `Alternative scenario` = vapply(keys, value, character(1), x = edited),
    `Changed` = vapply(keys, function(key) !identical(value(key, reference), value(key, edited)), logical(1)),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

counts_for_result_display <- function(x) {
  imported <- imported_data_for_result(x)
  summary <- x$completed_summary
  out <- data.frame(
    event_date = as.Date(imported$event_date),
    reported_count = as.numeric(imported$reported_count),
    median = NA_real_, lower_50 = NA_real_, upper_50 = NA_real_,
    lower_95 = NA_real_, upper_95 = NA_real_,
    observation_use = ifelse(as.Date(imported$event_date) <= as.Date(x$demo$as_of),
                             "Model-input observation", "Post-as-of comparison"),
    stringsAsFactors = FALSE
  )
  matched <- match(as.Date(summary$event_date), out$event_date)
  out[matched, c("median", "lower_50", "upper_50", "lower_95", "upper_95")] <-
    summary[, c("median", "lower_50", "upper_50", "lower_95", "upper_95")]
  out
}

observations_for_display <- function(x, start_date = NULL, end_date = NULL) {
  imported <- imported_data_for_result(x)
  dates <- as.Date(imported$event_date)
  keep <- rep(TRUE, length(dates))
  if (!is.null(start_date)) keep <- keep & dates >= as.Date(start_date)
  if (!is.null(end_date)) keep <- keep & dates <= as.Date(end_date)
  imported[keep, , drop = FALSE]
}

contiguous_runs <- function(keep) {
  index <- which(!is.na(keep) & keep)
  if (!length(index)) return(list())
  split(index, cumsum(c(TRUE, diff(index) != 1L)))
}

plot_segmented_line <- function(x, y, ...) {
  keep <- !is.na(x) & is.finite(y)
  for (index in contiguous_runs(keep)) {
    lines(x[index], y[index], ...)
  }
}

plot_segmented_ribbon <- function(x, lower, upper, ...) {
  keep <- !is.na(x) & is.finite(lower) & is.finite(upper)
  for (index in contiguous_runs(keep)) {
    if (length(index) < 2L) next
    polygon(c(x[index], rev(x[index])), c(lower[index], rev(upper[index])), ...)
  }
}

forecast_plot_data <- function(x, context_days = 14L) {
  d <- x$demo$data
  nowcast <- x$completed_summary
  forecast <- x$forecast$summary
  recent_index <- seq.int(max(1L, nrow(d) - context_days + 1L), nrow(d))
  forecast_end <- if (length(x$forecast$future_dates)) {
    max(as.Date(x$forecast$future_dates))
  } else {
    as.Date(x$demo$as_of)
  }
  observed <- observations_for_display(
    x,
    start_date = as.Date(x$demo$as_of) - as.integer(context_days) + 1L,
    end_date = forecast_end
  )
  anchor_index <- match(as.Date(x$demo$as_of), as.Date(nowcast$event_date))
  anchor_values <- if (length(anchor_index) == 1L && !is.na(anchor_index)) {
    unname(unlist(nowcast[anchor_index, c("median", "lower_50", "upper_50", "lower_95", "upper_95")]))
  } else {
    rep(NA_real_, 5L)
  }
  forecast_columns <- c("median", "lower_50", "upper_50", "lower_95", "upper_95")
  first_forecast_valid <- nrow(forecast) > 0L &&
    all(is.finite(as.numeric(forecast[1, forecast_columns, drop = TRUE])))
  anchor_valid <- all(is.finite(anchor_values)) && isTRUE(first_forecast_valid)
  forecast_dates <- as.Date(forecast$forecast_date)
  plot_dates <- forecast_dates
  plot_values <- lapply(forecast_columns, function(column) forecast[[column]])
  names(plot_values) <- forecast_columns
  if (anchor_valid) {
    plot_dates <- c(as.Date(x$demo$as_of), plot_dates)
    plot_values <- lapply(seq_along(plot_values), function(i) c(anchor_values[[i]], plot_values[[i]]))
    names(plot_values) <- forecast_columns
  }
  list(
    recent_index = recent_index,
    recent_dates = as.Date(d$event_date[recent_index]),
    observed = observed,
    forecast_dates = forecast_dates,
    plot_forecast_dates = plot_dates,
    plot_forecast = plot_values,
    anchor_used = anchor_valid,
    anchor_values = anchor_values,
    forecast_table_rows = nrow(forecast)
  )
}

plot_recent_forecast <- function(x, context_days = 14L) {
  d <- x$demo$data
  nowcast <- x$completed_summary
  forecast <- x$forecast$summary
  plot_data <- forecast_plot_data(x, context_days)
  recent_index <- plot_data$recent_index
  recent_dates <- plot_data$recent_dates
  observed <- plot_data$observed
  all_dates <- c(observed$event_date, plot_data$forecast_dates)
  y_max <- max(c(observed$reported_count, nowcast$upper_95[recent_index],
                 forecast$upper_95, forecast$lower_95), na.rm = TRUE)
  y_max <- max(1, y_max) * 1.10
  plot(all_dates, c(observed$reported_count, rep(NA_real_, nrow(forecast))),
       type = "n", ylim = c(0, y_max), xlab = "Calendar date", ylab = "Events",
       main = "Recent counts, nowcast, and forecast")
  observed_colour <- ifelse(as.Date(observed$event_date) <= as.Date(x$demo$as_of),
                            "#777777", "#BDBDBD")
  segments(as.Date(observed$event_date), 0, as.Date(observed$event_date),
           observed$reported_count, col = observed_colour, lwd = 2)
  plot_segmented_ribbon(recent_dates, nowcast$lower_95[recent_index], nowcast$upper_95[recent_index],
                        col = grDevices::adjustcolor("#78A6D8", 0.25), border = NA)
  plot_segmented_ribbon(plot_data$plot_forecast_dates, plot_data$plot_forecast$lower_95,
                        plot_data$plot_forecast$upper_95,
                        col = grDevices::adjustcolor("#73A57A", 0.30), border = NA)
  plot_segmented_line(recent_dates, nowcast$median[recent_index], col = "#1F5A99", lwd = 2)
  plot_segmented_line(recent_dates, nowcast$lower_50[recent_index], col = "#1F5A99", lty = 2)
  plot_segmented_line(recent_dates, nowcast$upper_50[recent_index], col = "#1F5A99", lty = 2)
  plot_segmented_line(plot_data$plot_forecast_dates, plot_data$plot_forecast$median, col = "#2E6F40", lwd = 2)
  plot_segmented_line(plot_data$plot_forecast_dates, plot_data$plot_forecast$lower_50, col = "#2E6F40", lty = 2)
  plot_segmented_line(plot_data$plot_forecast_dates, plot_data$plot_forecast$upper_50, col = "#2E6F40", lty = 2)
  forecast_keep <- !is.na(plot_data$plot_forecast_dates) & is.finite(plot_data$plot_forecast$median)
  points(plot_data$plot_forecast_dates[forecast_keep], plot_data$plot_forecast$median[forecast_keep], pch = 16, col = "#2E6F40")
  if (isTRUE(plot_data$anchor_used)) {
    points(as.Date(x$demo$as_of), plot_data$anchor_values[[1]], pch = 21,
           bg = "white", col = "#2E6F40", lwd = 1.5)
  }
  abline(v = as.numeric(x$demo$as_of), col = "#B2182B", lty = 3, lwd = 2)
  observed_labels <- c("model-input observed count")
  observed_colours <- c("#777777")
  if (any(as.Date(observed$event_date) > as.Date(x$demo$as_of))) {
    observed_labels <- c(observed_labels, "post-as-of comparison count")
    observed_colours <- c(observed_colours, "#BDBDBD")
  }
  observed_ltys <- c(1, 1)
  if (any(forecast_keep)) {
    legend("topleft", bty = "n", lty = c(observed_ltys, 1, 1, 1, 3),
           pch = rep(NA, 6),
           col = c(observed_colours, "#1F5A99", "#2E6F40", "#2E6F40", "#B2182B"),
           legend = c(observed_labels, "nowcast median / 50% bounds / 95% ribbon",
                      if (isTRUE(plot_data$anchor_used)) "forecast (anchored at final nowcast)" else "forecast",
                      "forecast 50% bounds", "as-of date"))
  } else {
    legend("topleft", bty = "n", lty = c(observed_ltys, 1, 3), pch = rep(NA, 4),
           col = c(observed_colours, "#1F5A99", "#B2182B"),
           legend = c(observed_labels, "nowcast median / 50% bounds / 95% ribbon", "as-of date"))
    mtext("Forecast unavailable for the selected origin.", side = 3, line = 0.2, col = "#B2182B")
  }
}

demo_dataset <- make_demo_series()
demo_dataset$source <- "Synthetic demonstration"
demo_dataset$prior_suggestion <- suggest_completed_count_prior(
  demo_dataset$data, demo_dataset$as_of, demo_dataset$completeness
)

csv_guidance_lines <- c(
  "Required columns are event_date and reported_count.",
  "Use ISO calendar dates (YYYY-MM-DD) and nonnegative integer counts.",
  "Include exactly one record for every calendar day; an explicit 0 is different from a missing date.",
  "The series must extend through the declared analysis/as-of date.",
  "Use event-date counts rather than report-date counts."
)

ui <- fluidPage(
  tags$head(tags$style(HTML(
    ".scroll-table { max-height: 320px; overflow-y: auto; overflow-x: auto; margin-bottom: 16px; }\n",
    ".scroll-table table { white-space: nowrap; }\n",
    ".scroll-table thead th { position: sticky; top: 0; background: #ffffff; z-index: 1; }"
  ))),
  titlePanel("Renewal Explorer"),
  sidebarLayout(
    sidebarPanel(
      h4("Data source"),
      radioButtons("data_source", "Choose data", c(
        "Synthetic demonstration" = "demo", "User CSV" = "csv"
      ), selected = "demo"),
      conditionalPanel(
        "input.data_source == 'csv'",
        fileInput("csv_file", "CSV file", accept = c(".csv", "text/csv")),
        tags$div(
          h5("CSV format and workflow"),
          tags$ul(lapply(csv_guidance_lines, tags$li)),
          tags$p(tags$b("Example:"), tags$pre("event_date,reported_count\n2026-11-24,6\n2026-11-25,3\n2026-11-26,0")),
          downloadButton("example_csv", "Download example CSV"),
          tags$p("Choose a file, set its analysis/as-of date, validate and load it, adjust assumptions if needed, then select Run analysis."),
          tags$p(tags$b("Hosted-use note:"), "a hosted deployment processes uploaded event data on a remote server. Do not upload confidential, personally identifiable, restricted, or otherwise sensitive data; use the local app when data must remain on your workstation.")
        ),
        dateInput("as_of_date", "Analysis/as-of date", value = demo_dataset$as_of),
        helpText("After a user CSV is loaded, changing this date reuses the imported series. Run analysis applies the new origin without another upload."),
        actionButton("load_csv", "Validate and load CSV")
      ),
      actionButton("load_demo", "Load synthetic demonstration"),
      uiOutput("data_status"),
      hr(),
      h4("Analysis controls"),
      selectInput("scenario", "Synthetic scenario",
                  choices = c("Renewal-like series" = "renewal",
                              "Quiet period (restart with background)" = "quiet_restart"),
                  selected = "renewal"),
      selectInput("scenario_role", "Save this run as",
                  choices = c("Reference scenario" = "reference",
                              "Alternative scenario" = "edited"),
                  selected = "reference"),
      textInput("scenario_label", "Scenario name", value = "Reference scenario"),
      helpText("Run unchanged settings as the reference baseline. Select Alternative scenario to explore a changed assumption, name it, and run it explicitly."),
      sliderInput("anchor_days", "Nowcast anchoring window (days)",
                  min = 7, max = 28, value = 14, step = 1),
      sliderInput("window_days", "Rolling renewal window (days)",
                  min = 14, max = 35, value = 21, step = 1),
      sliderInput("horizon", "Forecast horizon (days)",
                  min = 1, max = 14, value = 7, step = 1),
      numericInput("n_sim", "Monte Carlo trajectories", value = 250,
                   min = 50, max = 2000, step = 50),
      numericInput("seed", "Random seed", value = 2026, min = 1, step = 1),
      h5("Editable model assumptions"),
      textAreaInput("delay_text", "Reporting delay probabilities (lag, probability)",
                    value = "0,0.35\n1,0.25\n2,0.20\n3,0.20", rows = 4),
      textAreaInput("renewal_text", "Renewal interval weights (lag, probability)",
                    value = "1,0.55\n2,0.25\n3,0.15\n4,0.05", rows = 4),
      numericInput("completion_prior_mean", "Completed-count prior mean (events/day)",
                   value = 8, min = 0.000001, step = 0.1),
      numericInput("completion_prior_weight", "Completed-count prior weight (equivalent days)",
                   value = 1, min = 0.000001, step = 0.1),
      numericInput("multiplier_prior_mean", "Multiplier prior mean", value = 1,
                   min = 0.000001, step = 0.1),
      numericInput("multiplier_prior_sd", "Multiplier prior SD", value = 1,
                   min = 0.000001, step = 0.1),
      helpText("Pointwise summaries retain the existing interpolated empirical quantile convention (R quantile type 8)."),
      numericInput("background_rate", "Fixed background rate (events/day)",
                   value = 0, min = 0, step = 0.05),
      actionButton("run", "Run analysis", class = "btn-primary"),
      helpText("Long positive-background analyses may require substantially more computation than pure-renewal analyses; progress is shown while an explicitly started run is active."),
      hr(),
      tags$ul(
        tags$li("Completion prior mean: 8 expected events/day"),
        tags$li("Completion prior weight: 1 equivalent fully reported day"),
        tags$li("Renewal multiplier prior: Gamma(mean 1, SD 1)"),
        tags$li("Background rate zero gives the exact pure-renewal path; positive values use numerical inference"),
        tags$li("Delay and renewal curves are shown in the assumptions tab")
      )
    ),
    mainPanel(
      verbatimTextOutput("run_info"),
      tabsetPanel(
        tabPanel("Data", h5("Data preview"),
                 div(class = "scroll-table", tableOutput("data_preview")),
                 verbatimTextOutput("data_validation")),
        tabPanel("Counts and nowcast", plotOutput("count_plot", height = "360px"),
                 div(class = "scroll-table", tableOutput("count_table"))),
        tabPanel("Rolling multiplier", plotOutput("multiplier_plot", height = "320px"),
                 div(class = "scroll-table", tableOutput("multiplier_table"))),
        tabPanel("Forecast", plotOutput("forecast_plot", height = "360px"),
                 div(class = "scroll-table", tableOutput("forecast_table"))),
        tabPanel("Scenario comparison and exports",
                 h5("Reference baseline versus alternative scenario"),
                 verbatimTextOutput("scenario_status"),
                 verbatimTextOutput("scenario_comparison_note"),
                 div(class = "scroll-table", tableOutput("scenario_comparison")),
                 h5("Applied settings"),
                 div(class = "scroll-table", tableOutput("scenario_settings")),
                 h5("Applied scenario exports"),
                 selectInput("export_scenario", "Scenario to export",
                             choices = c("Reference scenario" = "reference",
                                         "Alternative scenario" = "edited"),
                             selected = "reference"),
                 downloadButton("export_estimates", "Download estimates CSV"),
                 downloadButton("export_settings", "Download settings JSON"),
                 helpText("Downloaded CSV and JSON files are persistent exports. Stored scenarios are session-local and are not re-importable. Exports include applied dates, assumptions, uncertainty summaries, diagnostic states, reproducibility settings, and complete imported observations with post-as-of comparisons.")),
        tabPanel("Assumptions", h5("Applied reporting delay and completeness"),
                 plotOutput("delay_plot", height = "300px"),
                 div(class = "scroll-table", tableOutput("delay_table")),
                 h5("Applied renewal interval weights"),
                 plotOutput("renewal_plot", height = "260px"),
                 div(class = "scroll-table", tableOutput("renewal_table")),
                 verbatimTextOutput("assumption_text"))
      )
    )
  )
)

server <- function(input, output, session) {
  active_data <- reactiveVal(demo_dataset)
  scenario_store <- reactiveValues(reference = NULL, edited = NULL)
  observeEvent(input$scenario_role, {
    current <- trimws(input$scenario_label %||% "")
    if (current %in% c("", "Reference scenario", "Edited scenario", "Alternative scenario")) {
      updateTextInput(session, "scenario_label", value = if (identical(input$scenario_role, "reference")) {
        "Reference scenario"
      } else {
        "Alternative scenario"
      })
    }
  }, ignoreInit = TRUE)
  pending_csv <- reactive({
    if (is.null(input$csv_file)) return(NULL)
    first <- read_event_count_csv(input$csv_file$datapath)
    if (!isTRUE(first$ok)) return(first)
    validate_event_series(first$data, input$as_of_date)
  })

  observeEvent(input$load_demo, {
    active_data(demo_dataset)
    updateDateInput(session, "as_of_date", value = demo_dataset$as_of)
    updateTextAreaInput(session, "delay_text", value = "0,0.35\n1,0.25\n2,0.20\n3,0.20")
    updateTextAreaInput(session, "renewal_text", value = "1,0.55\n2,0.25\n3,0.15\n4,0.05")
    showNotification("Synthetic demonstration loaded.", type = "message")
  })

  output$data_status <- renderUI({
    active <- active_data()
    pending <- pending_csv()
    imported <- if (!is.null(active$imported_data)) active$imported_data else active$data
    status_as_of <- if (input$data_source == "csv" && !is.null(pending) && isTRUE(pending$ok)) {
      as.Date(input$as_of_date)
    } else {
      as.Date(active$as_of)
    }
    model_count <- sum(as.Date(imported$event_date) <= status_as_of)
    post_count <- sum(as.Date(imported$event_date) > status_as_of)
    tags$div(
      tags$p(tags$b("Applied data: "), active$source, " (", nrow(imported), " imported rows; ",
             model_count, " model-input rows; as-of ", fmt_date(status_as_of), ")"),
      if (post_count > 0L) tags$p(tags$b("Comparison observations: "), post_count,
                                  " imported rows after the as-of date; excluded from model fitting."),
      if (!is.null(pending)) tags$p(tags$b("Pending CSV: "),
                                    if (isTRUE(pending$ok)) "valid for selected as-of date" else
                                      paste(pending$messages, collapse = " "))
    )
  })

  output$example_csv <- downloadHandler(
    filename = function() "renewal-explorer-example.csv",
    content = function(file) {
      example_path <- file.path("data", "example_event_counts.csv")
      if (!file.copy(example_path, file, overwrite = TRUE)) {
        stop("The example CSV is not available in this checkout.")
      }
    },
    contentType = "text/csv"
  )

  output$data_preview <- renderTable({
    active <- active_data()
    pending <- pending_csv()
    preview <- if (input$data_source == "csv" && !is.null(pending) && isTRUE(pending$ok)) {
      pending$data
    } else if (!is.null(active$imported_data)) {
      active$imported_data
    } else {
      active$data
    }
    preview_as_of <- if (input$data_source == "csv" && !is.null(pending) && isTRUE(pending$ok)) {
      as.Date(input$as_of_date)
    } else {
      as.Date(active$as_of)
    }
    data.frame(`Event date` = fmt_date(preview$event_date),
               `Observation use` = ifelse(as.Date(preview$event_date) <= preview_as_of,
                                          "Model-input observation", "Post-as-of comparison"),
               `Reported count` = fmt_count(preview$reported_count), check.names = FALSE)
  })
  output$data_validation <- renderText({
    pending <- pending_csv()
    if (is.null(pending)) return("Choose User CSV to preview and validate a file. The synthetic demonstration is currently applied.")
    if (isTRUE(pending$ok)) {
      post_count <- sum(as.Date(pending$data$event_date) > as.Date(input$as_of_date))
      paste("Pending CSV is valid for the selected analysis date.",
            nrow(pending$data), "imported rows are retained;", post_count,
            "post-as-of comparison rows will be excluded from model fitting.",
            "Press 'Validate and load CSV' to apply it; Run analysis remains a separate action.")
    } else paste(pending$messages, collapse = "\n")
  })

  observeEvent(input$load_csv, {
    candidate <- pending_csv()
    if (is.null(candidate)) {
      showNotification("Choose a CSV file first.", type = "error")
      return()
    }
    if (!isTRUE(candidate$ok)) {
      showNotification(paste(candidate$messages, collapse = " "), type = "error", duration = NULL)
      return()
    }
    delay <- tryCatch(delay_curve_from_table(parse_probability_table(input$delay_text, "delay")), error = function(e) e)
    renewal <- tryCatch(parse_probability_table(input$renewal_text, "renewal"), error = function(e) e)
    if (inherits(delay, "error") || inherits(renewal, "error")) {
      showNotification("Correct the editable assumption tables before loading the CSV.", type = "error", duration = NULL)
      return()
    }
    dataset <- prepare_user_dataset(candidate, input$as_of_date, delay, renewal)
    active_data(dataset)
    if (is.finite(dataset$prior_suggestion$mean) && dataset$prior_suggestion$mean > 0) {
      updateNumericInput(session, "completion_prior_mean", value = dataset$prior_suggestion$mean)
    }
    showNotification("Validated user CSV loaded. Review the preview, then run the analysis.", type = "message")
  })

  result <- eventReactive(input$run, {
    withProgress(message = "Running analysis", value = 0, {
    active <- active_data()
    delay <- tryCatch(delay_curve_from_table(parse_probability_table(input$delay_text, "delay")), error = function(e) e)
    renewal <- tryCatch(parse_probability_table(input$renewal_text, "renewal"), error = function(e) e)
    delay_message <- if (inherits(delay, "error")) conditionMessage(delay) else TRUE
    renewal_message <- if (inherits(renewal, "error")) conditionMessage(renewal) else TRUE
    validate(
      need(!inherits(delay, "error"), delay_message),
      need(!inherits(renewal, "error"), renewal_message),
      need(input$n_sim >= 50, "Use at least 50 Monte Carlo trajectories."),
      need(input$seed >= 1, "The seed must be positive."),
      need(input$completion_prior_mean > 0, "Completed-count prior mean must be positive."),
      need(input$completion_prior_weight > 0, "Completed-count prior weight must be positive."),
      need(input$multiplier_prior_mean > 0, "Multiplier prior mean must be positive."),
      need(input$multiplier_prior_sd > 0, "Multiplier prior SD must be positive.")
    )
    delay <- delay_curve_from_table(parse_probability_table(input$delay_text, "delay"))
    if (identical(active$source, "User CSV") && !is.null(active$imported_data)) {
      rebased <- validate_event_series(active$imported_data, input$as_of_date)
      validate(need(isTRUE(rebased$ok), paste(rebased$messages, collapse = " ")))
      active <- prepare_user_dataset(rebased, input$as_of_date, delay, renewal)
    }
    completeness <- completeness_from_delay(active$data$event_date, active$as_of, delay)
    validate(need(!any(is.na(completeness)), "The applied delay curve is incompatible with the data dates."))
    validate(need(!any(active$data$reported_count > 0 & completeness <= 0),
                  "Positive reported counts require positive reporting completeness; adjust the delay curve or data."))
    out <- run_analysis(
      data = active$data, as_of = active$as_of, completeness = completeness,
      delay_curve = delay, renewal_weights = renewal, seed = as.integer(input$seed),
      n_sim = as.integer(input$n_sim), anchor_days = as.integer(input$anchor_days),
      window_days = as.integer(input$window_days), horizon = as.integer(input$horizon),
      completion_prior_mean = input$completion_prior_mean,
      completion_prior_weight = input$completion_prior_weight,
      multiplier_prior_mean = input$multiplier_prior_mean,
      multiplier_prior_sd = input$multiplier_prior_sd,
      background_rate = as.numeric(input$background_rate),
      source = active$source,
      scenario = input$scenario,
      imported_data = if (!is.null(active$imported_data)) active$imported_data else active$data,
      progress = function(value, detail) setProgress(value, detail = detail)
    )
    out$settings$scenario_id <- as.character(input$scenario_role)
    out$settings$scenario_label <- if (nzchar(trimws(input$scenario_label))) {
      trimws(input$scenario_label)
    } else {
      if (identical(input$scenario_role, "reference")) "Reference scenario" else "Alternative scenario"
    }
    out$demo$prior_suggestion <- suggest_completed_count_prior(active$data, active$as_of, completeness, input$anchor_days)
    out
    })
  }, ignoreNULL = FALSE)

  observeEvent(input$run, {
    out <- result()
    scenario_store[[out$settings$scenario_id]] <- out
    updateSelectInput(session, "export_scenario",
                      choices = c("Reference scenario" = "reference",
                                  "Alternative scenario" = "edited"),
                      selected = out$settings$scenario_id)
  }, ignoreInit = TRUE)

  output$run_info <- renderText({
    x <- result()
    rolling <- x$rolling
    first_window <- if (nrow(rolling$status)) fmt_date(rolling$status$window_end[1]) else "not available"
    paste0(
      "Applied run: ", x$demo$source, "; seed ", x$settings$seed,
      "; ", x$settings$n_sim, " trajectories; as-of ", fmt_date(x$demo$as_of), "\n",
      "Imported observations: ", nrow(imported_data_for_result(x)), "; model-input observations: ",
      nrow(x$demo$data), "; post-as-of comparison observations: ",
      sum(as.Date(imported_data_for_result(x)$event_date) > as.Date(x$demo$as_of)), "\n",
      "Conditioning period: through ", fmt_date(x$demo$data$event_date[max(x$demo$renewal_weights$renewal_lag)]),
      " (largest renewal lag = ", max(x$demo$renewal_weights$renewal_lag), ")\n",
      "First eligible rolling estimate: ", first_window,
      " (window = ", x$settings$window_days, " days)\n",
      "Scenario: ", x$settings$scenario,
      "; background rate: ", format(x$settings$background_rate, digits = 4), " events/day\n",
      "Recent reporting exposure: ", format(x$completion$effective_reporting_exposure, digits = 4),
      " equivalent fully reported days; posterior local-rate shape/rate = ",
      format(x$completion$posterior_shape, digits = 4), "/",
      format(x$completion$posterior_rate, digits = 4), "\n",
      "All displayed intervals are pointwise conditional summaries for this run."
    )
  })

  output$count_plot <- renderPlot({
    x <- result(); d <- x$demo$data; s <- x$completed_summary
    imported <- imported_data_for_result(x)
    imported_colours <- ifelse(as.Date(imported$event_date) <= as.Date(x$demo$as_of), "#777777", "#BDBDBD")
    y_max <- max(c(imported$reported_count, s$upper_95), na.rm = TRUE)
    plot(imported$event_date, imported$reported_count, type = "h", lwd = 2,
         col = imported_colours, ylim = c(0, max(1, y_max) * 1.10),
         xlab = "Event date", ylab = "Events", main = "Reported counts and completed-count nowcast")
    plot_segmented_ribbon(s$event_date, s$lower_95, s$upper_95,
                          col = grDevices::adjustcolor("#78A6D8", 0.25), border = NA)
    plot_segmented_line(s$event_date, s$median, col = "#1F5A99", lwd = 2)
    plot_segmented_line(s$event_date, s$lower_50, col = "#1F5A99", lty = 2)
    plot_segmented_line(s$event_date, s$upper_50, col = "#1F5A99", lty = 2)
    abline(v = as.numeric(x$demo$as_of), col = "#B2182B", lty = 3, lwd = 2)
    observed_labels <- c("model-input observed count")
    observed_colours <- c("#777777")
    if (any(as.Date(imported$event_date) > as.Date(x$demo$as_of))) {
      observed_labels <- c(observed_labels, "post-as-of comparison count")
      observed_colours <- c(observed_colours, "#BDBDBD")
    }
    legend("topleft", bty = "n", lty = c(rep(1, length(observed_labels)), 1, 2, 3),
           lwd = c(rep(2, length(observed_labels)), 2, 1, 2),
           col = c(observed_colours, "#1F5A99", "#1F5A99", "#B2182B"),
           legend = c(observed_labels, "nowcast median", "central 50% / 95% ribbon", "as-of date"))
  })
  output$count_table <- renderTable({ x <- result(); counts_for_display(counts_for_result_display(x)) })
  output$multiplier_plot <- renderPlot({
    x <- result(); s <- x$rolling$summary; validate(need(nrow(s) > 0, "The series is too short for this rolling window.")); keep <- !is.na(s$median); ylim <- if (any(keep)) range(c(s$lower_95[keep], s$upper_95[keep]), na.rm = TRUE) else c(0, 1)
    plot(s$window_end, s$median, type = "n", ylim = ylim, xlab = "Window end", ylab = "Renewal multiplier", main = "Rolling pure-renewal multiplier")
    if (any(keep)) { polygon(c(s$window_end[keep], rev(s$window_end[keep])), c(s$lower_95[keep], rev(s$upper_95[keep])), col = grDevices::adjustcolor("#F2A65A", 0.25), border = NA); lines(s$window_end[keep], s$median[keep], col = "#B35C00", lwd = 2); lines(s$window_end[keep], s$lower_50[keep], col = "#B35C00", lty = 2); lines(s$window_end[keep], s$upper_50[keep], col = "#B35C00", lty = 2) }
    abline(h = 1, col = "grey40", lty = 3)
    legend("topleft", bty = "n", lty = c(1, 2, 3), col = c("#B35C00", "#B35C00", "grey40"), legend = c("median / 95% ribbon", "central 50% bounds", "multiplier = 1"))
  })
  output$multiplier_table <- renderTable({ x <- result(); multiplier_for_display(x$rolling$summary, x$rolling$status) })
  output$forecast_plot <- renderPlot({ x <- result(); validate(need(nrow(x$forecast$summary) > 0, "No forecast is available.")); plot_recent_forecast(x, context_days = 14L) })
  output$forecast_table <- renderTable({ x <- result(); forecast_for_display(x$forecast$summary, imported_data_for_result(x)) })
  output$scenario_status <- renderText({
    reference <- scenario_store$reference
    edited <- scenario_store$edited
    paste0(
      "Reference baseline: ", if (is.null(reference)) "not yet stored" else
        paste0("stored as ", scenario_label_for_result(reference), " (", reference$settings$n_sim,
               " trajectories; applied as-of ", fmt_date(reference$demo$as_of), ")"),
      "\nAlternative scenario: ", if (is.null(edited)) "not yet stored" else
        paste0("stored as ", scenario_label_for_result(edited), " (", edited$settings$n_sim,
               " trajectories; applied as-of ", fmt_date(edited$demo$as_of), ")"),
      "\nA successful Run analysis stores or replaces the selected scenario in this session.",
      "\nComparison intervals are conditional on each scenario's applied settings."
    )
  })
  output$scenario_comparison <- renderTable({
    scenario_comparison_table(scenario_store$reference, scenario_store$edited)
  })
  output$scenario_comparison_note <- renderText({
    scenario_comparison_note(scenario_store$reference, scenario_store$edited)
  })
  output$scenario_settings <- renderTable({
    scenario_settings_comparison_table(scenario_store$reference, scenario_store$edited)
  })
  output$export_estimates <- downloadHandler(
    filename = function() {
      paste0("renewal-explorer-", input$export_scenario, "-estimates.csv")
    },
    content = function(file) {
      selected <- scenario_store[[input$export_scenario]]
      if (is.null(selected)) stop("Run and save the selected scenario before exporting.")
      utils::write.csv(scenario_estimate_export(selected), file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )
  output$export_settings <- downloadHandler(
    filename = function() {
      paste0("renewal-explorer-", input$export_scenario, "-settings.json")
    },
    content = function(file) {
      selected <- scenario_store[[input$export_scenario]]
      if (is.null(selected)) stop("Run and save the selected scenario before exporting.")
      jsonlite::write_json(scenario_settings_export(selected), file,
                           auto_unbox = TRUE, pretty = TRUE, na = "null")
    },
    contentType = "application/json"
  )
  output$delay_plot <- renderPlot({ x <- result()$demo$delay_curve; old <- par(mfrow = c(1, 2)); on.exit(par(old), add = TRUE); barplot(x$probability, names.arg = x$reporting_lag, col = "#78A6D8", xlab = "Reporting lag (days)", ylab = "Probability", main = "Delay distribution"); plot(x$reporting_lag, x$completeness, type = "s", lwd = 2, col = "#1F5A99", ylim = c(0, 1), xlab = "Reporting lag (days)", ylab = "Completeness", main = "Cumulative completeness") })
  output$renewal_plot <- renderPlot({ x <- result()$demo$renewal_weights; barplot(x$probability, names.arg = x$renewal_lag, col = "#F2A65A", xlab = "Renewal lag (days)", ylab = "Probability", main = "Renewal interval weights") })
  output$delay_table <- renderTable({ x <- result()$demo$delay_curve; data.frame(`Reporting lag (days)` = fmt_count(x$reporting_lag), Probability = fmt_number(x$probability), `Cumulative completeness` = fmt_number(x$completeness), check.names = FALSE) })
  output$renewal_table <- renderTable({ x <- result()$demo$renewal_weights; data.frame(`Renewal lag (days)` = fmt_count(x$renewal_lag), `Renewal probability` = fmt_number(x$probability), check.names = FALSE) })
  output$assumption_text <- renderText({
    x <- result()
    suggestion <- x$demo$prior_suggestion
    source_dates <- if (length(suggestion$dates)) paste(fmt_date(head(suggestion$dates, 3)), collapse = ", ") else "none"
    paste0(
      "Reporting completeness is supplied by the applied age-specific curve; it is not learned from a single series.\n",
      "Completion uses one shared local Gamma rate draw per trajectory. The reported count is retained and the unreported component is Poisson with mean (1 - completeness) * rate.\n",
      "Suggested completed-count prior: ", ifelse(is.finite(suggestion$mean), fmt_number(suggestion$mean), "none"),
      "; method: ", suggestion$method, "; example source dates: ", source_dates, "\n",
      "Pure renewal uses a Gamma(mean 1, SD 1) multiplier prior. A positive observed count with zero renewal exposure would be an incompatible trajectory and would withhold its affected result; this run has ",
      sum(x$rolling$status$n_incompatible), " incompatible window-trajectories.\n",
      "Positive background rates use adaptive quadrature and remove Gamma--Poisson conjugacy. Result states distinguish prior-only, structural-zero, incompatible, and numerical-failure paths.\n",
      "Imported observations after the as-of date are retained for comparison only and excluded from model fitting. An earlier as-of date in a finalized dataset does not reconstruct the historical reporting snapshot unless the supplied counts represent information available at that origin.\n",
      "Pointwise intervals use interpolated empirical quantiles (R type 8); count summaries retain this convention pending human review.\n",
      "The generating fixture used multiplier ", x$demo$generating_multiplier,
      " and background ", x$demo$generating_background,
      ", while the fitted model uses the selected scenario and background rate."
    )
  })
}

shinyApp(ui, server)
