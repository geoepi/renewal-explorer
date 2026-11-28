# Hosted-use and qualification notes

Renewal Explorer v0.1.0 is deployed as the primary hosted release on
[Posit Connect Cloud](https://geoepi-renewal-explorer.share.connect.posit.cloud/).

**Hosted URL:** https://geoepi-renewal-explorer.share.connect.posit.cloud/

**Deployed source commit:** `60fbe3d323e95a32987afa7a5bbb1372d71fd12a`

**Deployment date:** 2026-11-27

**Human inspection:** The human operator inspected the hosted application and
was satisfied with its initial appearance and functionality.

This inspection confirms that the deployed endpoint was reachable and usable
for the inspected workflow. It is not formal hosted qualification. The local
exploratory release retains its `QUALIFIED_WITH_LIMITATIONS` disposition, and
the application is not an operational forecasting service or a substitute for
confirmatory scientific inference.

Connect Cloud R deployments require a dependency manifest or lock file beside
`app.R`; this release includes `manifest.json` generated from the qualified
R environment. The intended runtime is R 4.5.0 with Shiny and jsonlite. See
the [official R requirements](https://docs.posit.co/connect-cloud/user/platform/r.html)
and [Shiny deployment guide](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html).

The deployment uses the GeoEpi Connect Cloud account. Free-plan GitHub-source
deployment requires a public repository; private-source access requires a
different account or plan decision. See the [plan documentation](https://docs.posit.co/connect-cloud/user/account/plans.html)
and [publishing guidance](https://docs.posit.co/connect-cloud/user/publish/01-new.html).

## Uploaded data

When hosted, a user-uploaded CSV is processed by the remote Shiny server for
that application session. Do not upload confidential, personally identifiable,
restricted, or otherwise sensitive data. Local execution is available when
data must remain on the user's workstation. The application does not claim
guaranteed deletion, zero retention, or validated hosted session isolation.

## Outstanding hosted qualification checklist

The following evidence remains for separate human execution and acceptance:

- verify dependency restoration, cold startup, and first-render behavior in the
  deployed R 4.5.0 environment;
- measure representative quick, standard, long, and positive-background
  workloads for application latency and peak memory;
- exercise synthetic and validated user-CSV workflows, both scenario roles,
  failure/progress states, comparison behavior, and CSV/JSON exports;
- test concurrent sessions with distinct settings, seeds, scenario names, and
  uploaded files, confirming session isolation and no cross-session leakage;
- review hosted upload handling, retention, access, deletion, and privacy
  implications for user-provided event data;
- reconcile hosted estimates, result states, and exports with the accepted local
  baseline under identical inputs, settings, and random seeds;
- record resource and usage behavior under the selected Connect configuration;
- obtain a separate human hosted-qualification decision.

Hosted measurements must not be inferred from local workstation timing. Review
current [content settings](https://docs.posit.co/connect-cloud/user/manage/content_settings.html)
and [usage rules](https://docs.posit.co/connect-cloud/user/usage.html) as part
of the qualification record.

Local R Shiny remains available as an alternative for private data, local
inspection, and reproducibility. No scientific model, application interface,
simulation default, or dependency manifest was changed for this closeout.
