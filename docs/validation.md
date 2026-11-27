# Verification and qualification scope

This release is derived from accepted private-development baseline
`1edb9feec991e80f515d71133f35430c6217cd05`. The local release disposition is
`QUALIFIED_WITH_LIMITATIONS` for exploratory and educational use.

## Evidence retained

The release retains the model source, reproducibility scripts, independent
export reader, numerical reference evidence, retrospective origin-bounded
characterization, and synthetic withholding tables. The verification scripts
in `scripts/` are intended to be run from the repository root with the
supported R installation. The retained machine-readable evidence includes
`docs/positive-background-numerical-results.csv`, the retrospective origin,
score, summary, and post-origin perturbation tables, and the withholding
characterization and summary tables.

Pure-renewal posterior updates match the analytical Gamma solution. Over the
bounded positive-background numerical envelope, the maximum absolute
multiplier-quantile error against an independent higher-precision reference
was `0.004581558`, and the maximum absolute error for the probability that the
multiplier exceeds one was `0.00006898621`. These are bounded numerical
results, not universal accuracy guarantees.

Focused checks cover reactive output rendering, CSV validation, post-as-of
separation, scenario comparison, exports, progress and failure-state handling,
and integrated workflow behavior. The synthetic retrospective uses only
information available at each forecast origin for construction, estimation,
and forecasting; eventual latent counts are used only for scoring.

## Characterized behavior

The retrospective evidence found expected withholding and calibration
limitations in sparse, increasing, decreasing, abrupt, subcritical, and
supercritical scenarios. A bounded ensemble-size characterization found no
numerical failures in the selected fixtures. Stationary pure-renewal and
quiet-restart positive-background fixtures had full availability; a sparse
fixture was consistently withheld; and a low-completeness fixture showed
substantial origin-to-origin variability. Larger ensembles did not remove
structural information limitations.

Representative local timings range from sub-second pure-renewal analyses for
short series to substantially longer positive-background analyses for long
series. Measured examples included approximately 0.30 seconds for a
90-day/50-trajectory pure-renewal run, 32.56 seconds for a 365-day/250-
trajectory positive-background run, and 124.55 seconds for a 730-day/500-
trajectory positive-background run. Positive-background workloads show
progress while running. Peak memory was not authoritatively measured on
Windows, and no hosted performance or session-isolation claim is made here.

## Interpretation boundary

Software verification, numerical comparisons, and empirical characterization
do not establish statistical validity or operational forecasting performance.
Conditional intervals do not include uncertainty about selected assumptions.
The release should not be used for automated decisions or confirmatory
scientific inference without additional qualification.
