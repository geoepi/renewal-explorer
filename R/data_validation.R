# Input validation and editable-assumption helpers for CSV analysis.

read_event_count_csv <- function(path) {
  raw <- tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) structure(list(message = conditionMessage(e)), class = "csv_read_error")
  )
  if (inherits(raw, "csv_read_error")) {
    return(list(ok = FALSE, messages = paste("Could not read CSV:", raw$message)))
  }
  validate_event_series(raw, as_of = NULL)
}

validate_event_series <- function(data, as_of = NULL) {
  messages <- character()
  required <- c("event_date", "reported_count")
  if (!all(required %in% names(data))) {
    return(list(ok = FALSE, messages = paste0(
      "CSV must contain columns: ", paste(required, collapse = ", ")
    )))
  }
  if (!nrow(data)) return(list(ok = FALSE, messages = "CSV contains no rows."))

  date_text <- as.character(data$event_date)
  parsed_dates <- as.Date(date_text, format = "%Y-%m-%d")
  bad_date <- is.na(parsed_dates) | !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date_text)
  if (any(bad_date)) messages <- c(messages, "event_date must use ISO YYYY-MM-DD dates.")

  counts <- suppressWarnings(as.numeric(data$reported_count))
  bad_count <- is.na(counts) | !is.finite(counts) | counts < 0 | counts != floor(counts)
  if (any(bad_count)) messages <- c(messages,
                                     "reported_count must contain nonnegative integer counts.")

  if (anyDuplicated(parsed_dates[!is.na(parsed_dates)])) {
    messages <- c(messages, "event_date contains duplicate dates.")
  }
  if (!is.null(as_of)) {
    as_of <- as.Date(as_of)
    if (is.na(as_of)) messages <- c(messages, "An explicit valid analysis/as-of date is required.")
    if (all(!is.na(parsed_dates)) && !is.na(as_of)) {
      if (!any(parsed_dates == as_of)) {
        messages <- c(messages, "The selected analysis/as-of date must have an event_date record.")
      }
      through_as_of <- parsed_dates[parsed_dates <= as_of]
      expected <- if (length(through_as_of)) seq(min(parsed_dates), as_of, by = "day") else as.Date(character())
      if (!length(through_as_of) || length(expected) != length(through_as_of) ||
          !isTRUE(all.equal(as.numeric(sort(through_as_of)), as.numeric(expected)))) {
        messages <- c(messages, "Dates must contain exactly one row per day through the as-of date.")
      }
    }
  }
  if (length(messages)) return(list(ok = FALSE, messages = unique(messages)))

  out <- data.frame(event_date = parsed_dates, reported_count = as.integer(counts))
  out <- out[order(out$event_date), , drop = FALSE]
  list(ok = TRUE, messages = "Valid event-count series.", data = out,
       as_of = as.Date(as_of %||% max(out$event_date)))
}

`%||%` <- function(x, y) if (is.null(x)) y else x

parse_probability_table <- function(text, type = c("delay", "renewal")) {
  type <- match.arg(type)
  lines <- trimws(unlist(strsplit(text %||% "", "\\r?\\n")))
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  if (!length(lines)) stop("Enter at least one lag, probability row.")
  rows <- lapply(lines, function(line) {
    fields <- trimws(unlist(strsplit(line, "[,[:space:]]+")))
    if (length(fields) != 2L) stop("Each assumption row must contain lag and probability.")
    as.numeric(fields)
  })
  if (any(vapply(rows, length, integer(1)) != 2L)) stop("Assumption rows are malformed.")
  values <- do.call(rbind, rows)
  out <- data.frame(lag = values[, 1], probability = values[, 2])
  if (any(!is.finite(out$lag)) || any(out$lag != floor(out$lag))) {
    stop("Lags must be finite integers.")
  }
  if (any(!is.finite(out$probability)) || any(out$probability < 0)) {
    stop("Probabilities must be finite and nonnegative.")
  }
  if (anyDuplicated(out$lag)) stop("Lags must be unique.")
  if (type == "delay" && min(out$lag) != 0) stop("Reporting delays must include lag 0.")
  if (type == "renewal" && min(out$lag) < 1) stop("Renewal lags must be strictly positive.")
  total <- sum(out$probability)
  if (!is.finite(total) || total <= 0) stop("Probabilities must have a positive total.")
  out$probability <- out$probability / total
  out <- out[order(out$lag), , drop = FALSE]
  names(out)[1] <- if (type == "delay") "reporting_lag" else "renewal_lag"
  out
}

delay_curve_from_table <- function(delay_table) {
  delay_table <- delay_table[order(delay_table$reporting_lag), , drop = FALSE]
  data.frame(
    reporting_lag = delay_table$reporting_lag,
    probability = delay_table$probability,
    completeness = cumsum(delay_table$probability)
  )
}

completeness_from_delay <- function(dates, as_of, delay_curve) {
  age <- as.integer(as.Date(as_of) - as.Date(dates))
  vapply(age, function(a) {
    if (a < 0) return(NA_real_)
    sum(delay_curve$probability[delay_curve$reporting_lag <= a])
  }, numeric(1))
}

suggest_completed_count_prior <- function(data, as_of, completeness, anchor_days = 14L) {
  anchor_start <- as.Date(as_of) - as.integer(anchor_days) + 1L
  mature <- as.Date(data$event_date) < anchor_start & completeness >= 1 - 1e-12
  if (!any(mature)) {
    return(list(mean = NA_real_, dates = as.Date(character()), method = "No mature fully reported dates outside the anchor."))
  }
  list(
    mean = stats::median(data$reported_count[mature]),
    dates = as.Date(data$event_date[mature]),
    method = "Median reported_count on mature fully reported dates outside the anchoring window."
  )
}

prepare_user_dataset <- function(validated, as_of, delay_curve, renewal_weights) {
  if (!isTRUE(validated$ok)) stop(paste(validated$messages, collapse = " "))
  imported_data <- validated$data
  analysis_data <- imported_data[as.Date(imported_data$event_date) <= as.Date(as_of), , drop = FALSE]
  post_as_of_data <- imported_data[as.Date(imported_data$event_date) > as.Date(as_of), , drop = FALSE]
  if (!nrow(analysis_data) || max(analysis_data$event_date) != as.Date(as_of)) {
    stop("The selected as-of date is not covered by the imported event series.")
  }
  completeness <- completeness_from_delay(analysis_data$event_date, as_of, delay_curve)
  if (any(is.na(completeness))) stop("The supplied as-of date precedes one or more event dates.")
  list(
    data = analysis_data,
    imported_data = imported_data,
    post_as_of_data = post_as_of_data,
    latent_count = NULL,
    completeness = completeness,
    delay_curve = delay_curve,
    renewal_weights = renewal_weights,
    as_of = as.Date(as_of),
    seed = NA_integer_,
    generating_multiplier = NA_real_,
    generating_background = NA_real_,
    source = "User CSV",
    prior_suggestion = suggest_completed_count_prior(
      analysis_data, as_of, completeness
    )
  )
}
