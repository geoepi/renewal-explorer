# Generate the documented reference-scenario export examples.
source(file.path("app.R"))

result <- run_demo_analysis(seed = 2026L, n_sim = 50L, background_rate = 0)
result$settings$scenario_id <- "reference"
result$settings$scenario_label <- "Reference scenario"

dir.create("data", showWarnings = FALSE)
utils::write.csv(
  scenario_estimate_export(result),
  file.path("data", "example_reference_estimates.csv"),
  row.names = FALSE, na = ""
)
jsonlite::write_json(
  scenario_settings_export(result),
  file.path("data", "example_reference_settings.json"),
  auto_unbox = TRUE, pretty = TRUE, na = "null"
)
cat("Reference export examples generated\n")
