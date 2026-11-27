# Analytical exports

The Scenario comparison and exports tab provides persistent machine-readable
downloads for the selected stored scenario. Stored scenarios themselves are
session-local and are not re-importable. Full Monte Carlo trajectories and
automated reports are outside this release.

## CSV estimates

The long-format CSV uses schema `renewal-explorer.t5.v2`. It contains:

- scenario identifier and label;
- `record_type`: `nowcast`, `post_as_of_observation`,
  `renewal_multiplier`, or `forecast`;
- common `estimate_date`, event date where applicable, and multiplier
  `window_start`/`window_end`;
- `forecast_lead` for forecast rows;
- reported counts where applicable, median, central 50% and 95% bounds, and
  explicit `result_status` values;
- applied as-of date, random seed, and Monte Carlo size.

Unavailable estimates remain missing in the numeric fields. States such as
`withheld`, `incompatible trajectory(s)`, `numerical failure(s)`,
`prior-only`, and `structural-zero` are retained in `result_status`.

## JSON settings

The settings JSON records the schema version, scenario identity, applied
analysis settings, reporting-delay and renewal assumptions, prior controls,
reproducibility fields, diagnostics, and imported observations. Observations
are separated into all imported records, model-input records, and post-as-of
comparison records.

The committed synthetic reference files are
`data/example_reference_estimates.csv` and
`data/example_reference_settings.json`.
