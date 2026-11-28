# Renewal Explorer v0.1.0

An interactive, educational application for exploring univariate stochastic event-count time series with renewal-equation models.

**Hosted application:** [Open Renewal Explorer on Posit Connect Cloud](https://geoepi-renewal-explorer.share.connect.posit.cloud/)

## Objective

Help researchers explore how event-generation intervals, reporting delays, and temporal dynamics affect estimates of recent event counts and short-horizon probabilistic forecasts. The app is also intended as a teaching aid with synthetic demonstration datasets.

## Intended use and status

The local exploratory release has been reviewed with bounded numerical,
retrospective, and software evidence. Its `QUALIFIED_WITH_LIMITATIONS`
disposition applies only to the documented local workflow; hosted deployment
requires separate qualification. The initial nowcast uses either the bundled
synthetic demonstration or a validated daily event-date CSV with a supplied
reporting-delay or completeness curve. The renewal multiplier is constant
within each of a series of overlapping windows of adjustable width.

The initial model uses a Poisson renewal process for event counts, binomial reporting, and a local Gamma–Poisson model to complete partially reported counts. Users can adjust the nowcast anchoring window and the rolling renewal estimation window independently. Staged Monte Carlo simulation carries each completed history through multiplier estimation and recursive forecasting. The completion prior has an editable expected daily count and a provisional weight of one equivalent fully reported day. A suggested mean uses mature observations outside the anchoring window.

Pure renewal is the default. Users can optionally supply a fixed background event rate to explore events arising independently of past events and reinitiation after quiet periods. An editable Gamma prior is shared across the rolling multiplier windows.

Posit Connect Cloud is the primary hosted deployment for v0.1. The hosted
application was deployed from public baseline commit
`60fbe3d323e95a32987afa7a5bbb1372d71fd12a` on 2026-11-27, and the human
operator inspected its initial appearance and functionality. Formal hosted
qualification remains outstanding; see [hosting and qualification](docs/hosting.md).
Local R Shiny remains an alternative for private data, local inspection, and
reproducibility. A Shinylive/webR deployment on GitHub Pages remains outside
the current release.

This release preserves the exploratory and educational scope
and the `QUALIFIED_WITH_LIMITATIONS` local disposition. It is not an
operational forecasting service or a substitute for confirmatory scientific
inference. See [methods](docs/methods.md), [validation scope](docs/validation.md),
[exports](docs/exports.md), [hosting and privacy](docs/hosting.md), and
[licensing status](docs/licensing-citation.md).

## User CSV input

Select **User CSV** in the app to explore an event-count series. The file must:

- include the required columns `event_date` and `reported_count` (additional columns are ignored);
- use ISO calendar dates formatted as `YYYY-MM-DD`;
- contain nonnegative integer counts;
- contain exactly one record per calendar day through the declared analysis/as-of date, including explicit `0` values for known zero-count days rather than omitting those dates;
- may include additional valid observations after the declared analysis/as-of date; these are retained for comparison and excluded from model fitting; and
- represent event-date counts rather than report-date counts.

The app validates the file before loading it. Choose the CSV, declare its analysis/as-of date, select **Validate and load CSV**, review the preview and feedback, adjust assumptions if needed, and select **Run analysis**. Changing the as-of date reuses the retained imported file. Selecting an earlier date within a finalized dataset is exploratory and does not necessarily reconstruct the reporting snapshot that was available at that historical origin. A sufficient contract-valid example is available at [data/example_event_counts.csv](data/example_event_counts.csv) and from the app's **Download example CSV** button.

## Run locally

From the repository root in PowerShell, with R 4.5.0 and the `shiny` and `jsonlite` packages available:

```powershell
& 'C:\Program Files\R\R-4.5.0\bin\Rscript.exe' -e "shiny::runApp('app.R', launch.browser = TRUE)"
```

The app opens in a local browser. Select the synthetic demonstration or **User CSV**, validate and load a CSV when applicable, then use **Run analysis** after changing the windows, assumptions, simulation size, seed, or background rate. Stop the local server with `Ctrl+C` in the PowerShell window.

The hosted application processes uploaded CSV data remotely; do not upload
confidential or otherwise sensitive data. Use local execution when data must
remain on the workstation. See [CONTRIBUTING.md](CONTRIBUTING.md) for
maintenance and verification guidance.

## Citation

If you use Renewal Explorer, please cite this software as:

> Humphreys, John (2026). *Renewal Explorer* (Version 0.1.0).
> https://github.com/geoepi/renewal-explorer

The machine-readable citation is available in [CITATION.cff](CITATION.cff).
Renewal Explorer is released under the [MIT License](LICENSE).
