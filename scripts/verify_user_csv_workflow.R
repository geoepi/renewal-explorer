# Focused Shiny integration check: validate/load a user CSV and run it.
source(file.path("app.R"))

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
    n_sim = 60L, seed = 2026L, anchor_days = 14L,
    window_days = 21L, horizon = 7L,
    background_rate = 0, scenario = "renewal",
    scenario_role = "reference", scenario_label = "Reference scenario",
    delay_text = "0,0.35\n1,0.25\n2,0.20\n3,0.20",
    renewal_text = "1,0.55\n2,0.25\n3,0.15\n4,0.05",
    completion_prior_mean = 8, completion_prior_weight = 1,
    multiplier_prior_mean = 1, multiplier_prior_sd = 1
  )
  session$setInputs(load_csv = 1L)
  session$setInputs(run = 1L)

  stopifnot(grepl("User CSV", output$run_info))
  stopifnot(grepl("2026-08-29", output$data_preview, fixed = TRUE))
  stopifnot(grepl("Event date", output$count_table, fixed = TRUE))
  stopifnot(grepl("Window end", output$multiplier_table, fixed = TRUE))
  stopifnot(grepl("Forecast date", output$forecast_table, fixed = TRUE))
  plots <- list(output$count_plot, output$multiplier_plot, output$forecast_plot,
                output$delay_plot, output$renewal_plot)
  stopifnot(all(vapply(plots, Negate(is.null), logical(1))))
  cat("Shiny user-data integration verification passed\n")
})
