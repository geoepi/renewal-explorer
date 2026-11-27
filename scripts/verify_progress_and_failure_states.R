# Focused verification for the bounded Shiny progress enhancement.
source(file.path("app.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

demo <- make_demo_series(seed = 2026L, n_days = 90L)
events <- data.frame(value = numeric(), detail = character(), stringsAsFactors = FALSE)
delay <- demo$delay_curve
renewal <- demo$renewal_weights
progress <- function(value, detail) {
  events <<- rbind(events, data.frame(value = value, detail = detail,
                                       stringsAsFactors = FALSE))
}
run <- run_analysis(
  data = demo$data, as_of = demo$as_of, completeness = demo$completeness,
  delay_curve = delay, renewal_weights = renewal, seed = 2026L, n_sim = 50L,
  anchor_days = 14L, window_days = 21L, horizon = 7L,
  background_rate = 0, progress = progress
)
expected <- c(
  "Preparing the analysis data", "Completing recent event counts",
  "Estimating rolling renewal multipliers", "Simulating the forecast horizon",
  "Summarizing results", "Analysis complete"
)
assert(identical(events$detail, expected), "progress stages were incomplete or reordered")
assert(all(diff(events$value) >= 0) && tail(events$value, 1) == 1,
       "progress values were not monotone and complete")
assert(identical(run$settings$n_sim, 50L), "progress run changed applied settings")

shiny::testServer(server, {
  session$setInputs(
    data_source = "demo", scenario = "renewal",
    scenario_role = "reference", scenario_label = "Reference scenario",
    n_sim = 50L, seed = 2026L, anchor_days = 14L, window_days = 21L,
    horizon = 7L, background_rate = 0,
    delay_text = "0,0.35\n1,0.25\n2,0.20\n3,0.20",
    renewal_text = "1,0.55\n2,0.25\n3,0.15\n4,0.05",
    completion_prior_mean = 8, completion_prior_weight = 1,
    multiplier_prior_mean = 1, multiplier_prior_sd = 1
  )
  session$setInputs(run = 1L)
  status_before <- output$scenario_status
  info_before <- output$run_info
  assert(grepl("Reference scenario", status_before, fixed = TRUE),
         "successful run was not retained")
  assert(grepl("seed 2026", info_before, fixed = TRUE),
         "successful run output did not render")

  # A failed run must not overwrite the applied scenario. The invalid table is
  # deliberately introduced only after the successful reference run.
  session$setInputs(
    scenario_role = "edited", scenario_label = "Alternative scenario",
    renewal_text = "1,not-a-probability", background_rate = 0.08
  )
  try(session$setInputs(run = 2L), silent = TRUE)
  status_after <- output$scenario_status
  assert(grepl("Reference scenario", status_after, fixed = TRUE),
         "failed run removed the previously applied scenario")
  assert(!grepl("Alternative scenario (50 trajectories", status_after, fixed = TRUE),
         "failed run was incorrectly stored as an applied scenario")
})

cat("Progress verification passed\n")
cat("progress_stages:", paste(events$detail, collapse = " | "), "\n")
