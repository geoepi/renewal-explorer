# Methods and assumptions

Renewal Explorer is an exploratory and educational tool for univariate daily
event-count series. It supports preliminary research diagnostics, hypothesis
development, and sensitivity analysis. It is not a validated operational
forecasting system.

## Event-generation and reporting processes

The latent event process is represented as a Poisson renewal process. For day
`t`, the event intensity is

\[
\lambda_t = b + R_t\sum_{\ell} w_\ell N_{t-\ell},
\]

where `N` is the latent event count, `w` are user-supplied renewal-interval
weights, `R_t` is a multiplier shared within each rolling estimation window,
and `b` is a fixed, user-supplied background rate. The default is `b = 0`,
which gives the pure-renewal formulation. A positive background rate permits
reinitiation after quiet periods but requires numerical rather than conjugate
multiplier inference.

Reporting is a separate observation process. Conditional on a latent count,
the reported count is modeled as

\[
Y_t \mid N_t \sim \mathrm{Binomial}(N_t, p_t),
\]

where `p_t` is the supplied reporting completeness implied by the delay curve.
The application does not estimate a reporting triangle; users supply the
delay/completeness assumptions.

## Recent-count completion

Within the independently adjustable anchoring window, a local reporting rate
has a Gamma prior. The prior is parameterized by an expected daily count and a
weight in equivalent fully reported days. With prior mean `m` and weight `w`,
the shape and rate are `m w` and `w`. The shared local-rate draw is propagated
through each Monte Carlo trajectory. For incomplete days, the trajectory adds
a Poisson draw with mean `(1 - p_t)` times that shared local rate. This avoids
unstable division when completeness is small and preserves dependence among
recent completed counts within a trajectory.

If a positive reported count has zero completeness, the input is rejected. A
structural zero can produce an explicitly zero forecast state. Sparse or
low-information windows may be reported as prior-only, incompatible, withheld,
or numerical-failure states rather than being silently discarded.

## Rolling multiplier and forecasts

For pure renewal, each completed trajectory has a Poisson renewal-process
likelihood with a Gamma prior on the multiplier. The posterior is analytically
Gamma with cumulative renewal exposure as its sufficient-data diagnostic.
For a positive background rate, the additive intensity removes this conjugacy;
the application uses adaptive log-scale quadrature with explicit convergence
and numerical-failure states.

Each trajectory retains its completed history, rolling multiplier draws, and
recursive forecast draws. Pointwise summaries are the median and central 50%
and 95% intervals using R quantile type 8. These intervals are conditional on
the selected delay curve, priors, renewal weights, background rate, and other
settings; they do not include uncertainty about those assumptions.

## Important limitations

The staged completion, multiplier, and forecast procedure is not a fully joint
latent-process model. A constant multiplier within each rolling window can be
misleading when dynamics change rapidly. Approximate nowcasting and multiplier
estimation can be statistically incoherent when reporting and event-generation
assumptions are misspecified. The conservative pure-renewal compatibility
policy can withhold otherwise informative trajectories, especially with sparse
histories or weak reporting exposure. Positive-background analyses can be slow
for long series. These limitations are part of the intended educational and
exploratory use.
