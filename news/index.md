# Changelog

## exmort 0.1.2.9000

- Add 10 default national monthly datasets, two supplementary series, a
  28-country source catalogue, and the offline functions
  [`wpr_mortality_catalog()`](https://shanlong-who.github.io/exmort/reference/wpr_mortality_catalog.md)
  and
  [`wpr_mortality_data()`](https://shanlong-who.github.io/exmort/reference/wpr_mortality_catalog.md).
  Updated Japan data include official totals and deaths of unknown age.

- Show major changes on the calculator overview in English and
  Simplified Chinese.

- Combine exact, non-overlapping age bands before fitting. The model tab
  and
  [`aggregate_age_groups()`](https://shanlong-who.github.io/exmort/reference/aggregate_age_groups.md)
  check coverage and preserve missing denominators. Reported and
  reconstructed all-ages series carry distinct labels.

- Synchronise the bundled application with the online calculator,
  including the event editor, historical-average and trend model, model
  diagnostics, and plots.

- Export the report as HTML, Word, or PDF and download model AIC
  diagnostics as an Excel workbook.

## exmort 0.1.2

CRAN release: 2026-11-26

- Added an English and Simplified Chinese interface with an in-session
  language selector.

- Added country and cause selection for monthly mortality workbooks,
  with official Australia and Philippines examples and a cause-specific
  template.

- Added separate historical-average and negative-binomial cause
  baselines, missing/zero-count guards, and count-prediction and P-score
  uncertainty.

- Preserved the seven all-cause models, GAM, Karlinsky-Kobak, and Best
  Fit. Switching series clears predictions, AIC and report snapshots.

- Checked both cause models against every category in the two bundled
  workbooks. In a one-year holdout, historical-average prediction
  intervals covered 55% of eligible category-months in Australia and 53%
  in the Philippines. Negative-binomial coverage was 97% and 87%,
  respectively. The model screen and generated reports explain the
  limits of these intervals for surveillance.

- Preserved cause-specific P-score precision in result data and
  fractional expected deaths in reports. The app shows the
  negative-binomial AIC without ranking a sole eligible cause model.

- Published English and Simplified Chinese homepages with a worked
  example.

## exmort 0.1.1

CRAN release: 2026-10-06

- Added three vignettes covering installation and launch, input
  templates and data preparation, and baseline models and result
  interpretation.
- Added a pkgdown documentation website, linked from the package
  metadata and README, with a function reference and searchable
  articles.
- Added a package hex logo showing expected and observed mortality, used
  in the README, website and vignettes.
- Clarified that baseline models are fitted to all periods outside the
  supplied events, including any non-event periods after an event.

## exmort 0.1.0

CRAN release: 2026-07-30

- First release: the WHO WPRO All-Cause and Excess Mortality Calculator
  packaged as an R package.
- [`run_app()`](https://shanlong-who.github.io/exmort/reference/run_app.md)
  launches the bundled Shiny application from a temporary directory.
- Includes seven baseline models (historical average, negative binomial,
  quasi-Poisson, zero-inflated Poisson, ARIMA/SARIMA, GAM spline and the
  Karlinsky–Kobak model), event annotation, best-fit AIC comparison, and
  HTML / Word / PDF report generation.
- Application code is sourced into a private environment instead of the
  global environment, and the app no longer leaves `options(digits)` or
  the `LC_TIME` locale changed after a session ends.
- Adds a `testthat` suite covering the ISO year-week date helpers, the
  model date index and the upload validators.
