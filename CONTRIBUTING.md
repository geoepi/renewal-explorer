# Maintaining Renewal Explorer

Use R 4.5.0 or another supported R 4.0–4.6 environment with the packages
listed in `manifest.json`. Start the app from the repository root:

```powershell
& 'C:\Program Files\R\R-4.5.0\bin\Rscript.exe' -e "shiny::runApp('app.R', launch.browser = TRUE)"
```

Run focused verification scripts from the repository root before proposing
changes. Preserve the event-date and reporting semantics, explicit result
states, reproducibility fields, and documented uncertainty limitations. Changes
to model equations, priors, simulation defaults, numerical tolerances, or
input contracts require separate scientific review and qualification.

Do not commit uploaded user data, credentials, local environment files, or
temporary profiling output. Keep hosted deployment and organizational metadata
changes separate from application and statistical changes.
