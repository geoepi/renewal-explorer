# Hosted-use and qualification notes

Renewal Explorer v0.1.0 is prepared for review as a possible GeoEpi Posit
Connect Cloud application. It has not been deployed or hosted-qualified.

Connect Cloud R deployments require a dependency manifest or lock file beside
`app.R`; this release includes `manifest.json` generated from the qualified
R environment. The intended runtime is R 4.5.0 with Shiny and jsonlite. See
the [official R requirements](https://docs.posit.co/connect-cloud/user/platform/r.html)
and [Shiny deployment guide](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html).

The proposed destination is the GeoEpi Connect Cloud account on the Free plan.
Free-plan GitHub-source deployment requires a public repository; private-source
access requires a different account or plan decision. See the [plan
documentation](https://docs.posit.co/connect-cloud/user/account/plans.html)
and [publishing guidance](https://docs.posit.co/connect-cloud/user/publish/01-new.html).

## Uploaded data

When hosted, a user-uploaded CSV is processed by the remote Shiny server for
that application session. Do not upload confidential, personally identifiable,
restricted, or otherwise sensitive data. Local execution is available when
data must remain on the user's workstation. The application does not claim
guaranteed deletion, zero retention, or validated hosted session isolation.

## Required hosted qualification

Before public delivery, verify dependency restoration, cold startup, synthetic
and user-CSV workflows, pure-renewal and positive-background workloads,
scenario comparison, exports, validation and numerical-failure states,
progress communication, peak memory, concurrent sessions, session isolation,
upload handling, resource and usage consumption, and reconciliation with the
accepted local results. Hosted measurements must not be inferred from local
workstation timing. Review current [content settings](https://docs.posit.co/connect-cloud/user/manage/content_settings.html)
and [usage rules](https://docs.posit.co/connect-cloud/user/usage.html) before
deployment.
