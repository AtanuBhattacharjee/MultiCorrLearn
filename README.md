# MultiCorrLearn

Teaching app for multi-level correlation structure: design effect, effective
sample size, and the false-positive rate of an analysis that ignores site.

Part of the **Longitudinal Methods Platform**, Institute of Psychiatry,
Psychology and Neuroscience, King's College London.

Simulated data is built in. If you upload your own, it is processed in memory
for that session only — nothing is written to disk or retained.

## Run locally

```r
install.packages(c("shiny"))
shiny::runApp()
```

## Deploy to Posit Connect Cloud

```r
Rscript make-manifest.R
```

Commit `manifest.json` alongside `app.R`, push to a **public** GitHub
repository, then publish from Connect Cloud with `app.R` as the primary file.
In Content Settings set visibility to public and assign the custom name
`multicorrlearn`, then paste the resulting share URL into `site.js` on the platform
site.

Regenerate the manifest whenever a package is added, or the build will fail on
a dependency that exists only on your machine.

## Licence

MIT. See `LICENSE`.
