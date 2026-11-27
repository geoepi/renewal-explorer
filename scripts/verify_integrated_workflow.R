# Consolidated Shiny integration check. Run from the repository root.
source(file.path("app.R"))

assert <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

demo <- make_demo_series(seed = 2026L)
path <- tempfile(fileext = ".csv")
utils::write.csv(demo$data, path, row.names = FALSE)
on.exit(unlink(path), add = TRUE)

shiny::testServer(server, {
  session$setInputs(
    data_source = "csv",
    csv_file = list(datapath = path, name = "user-series.csv", type = "text/csv",
                    size = file.info(path)$size),
    as_of_date = demo$as_of,
    n_sim = 50L, seed = 2026L, anchor_days = 14L,
    window_days = 21L, horizon = 7L,
    delay_text = "0,0.35\n1,0.25\n2,0.20\n3,0.20",
    renewal_text = "1,0.55\n2,0.25\n3,0.15\n4,0.05",
    completion_prior_mean = 8, completion_prior_weight = 1,
    multiplier_prior_mean = 1, multiplier_prior_sd = 1,
    background_rate = 0.08, scenario = "renewal",
    scenario_role = "reference", scenario_label = "Reference scenario"
  )
  session$setInputs(load_csv = 1L, run = 1L)

  assert(grepl("User CSV", output$run_info, fixed = TRUE),
         "integrated run did not retain the user-data source")
  assert(grepl("0.08", output$run_info, fixed = TRUE),
         "integrated run did not retain the background rate")
  assert(grepl("Event date", output$data_preview, fixed = TRUE),
         "user preview did not render")
  assert(grepl("Forecast date", output$forecast_table, fixed = TRUE),
         "integrated forecast table did not render")
  plots <- list(output$count_plot, output$multiplier_plot, output$forecast_plot,
                output$delay_plot, output$renewal_plot)
  assert(all(vapply(plots, Negate(is.null), logical(1))),
         "one or more integrated plots failed to render")

  cat("Integrated Shiny workflow verification passed\n")
  cat("user_rows:", nrow(demo$data), "background_rate: 0.08",
      "plots: 5\n")
})
