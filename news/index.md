# Changelog

## exmort 0.3.1

CRAN release: 2026-12-20

- Extend the bundled monthly mortality series for Mongolia through
  November 2026 and update its source catalogue entry.

## exmort 0.3.0

- Set an independent pre-event training window, optionally omit an
  interval, and inspect the dates before fitting. The COVID-19 preset
  uses available 2015-2019 history and 2020-2022 event data. The
  workbook example remains a demonstration until the user selects a
  study design.
- Validate selected models on up to three rolling windows of one to
  three years. Review absolute cumulative error, MAE, bias, coverage,
  width, MASE and lag-one forecast error correlation. Compare later
  baseline starts with the event held fixed. AIC remains a diagnostic
  for comparable count fits.
- Explore a single model, compare lines or view separate panels. Export
  model status and the latest comparison with the AIC workbook.
- Preserve week 53, validate seasons and event counts, and flag Poisson
  fallback. Death totals use identical periods. Cumulative prediction
  limits use simulated trajectories. P-score limits use expected-mean
  uncertainty where available. Predictions from the monthly NB engine
  now use fitted means and predictive quantiles, so earlier results may
  change.

## exmort 0.2.0

- Explore ten default national monthly mortality datasets and two
  supplementary series for Indonesia and Niue. The source catalogue
  covers 28 Western Pacific countries, including historical records for
  the Cook Islands, Fiji, Samoa and Tonga. Use
  [`wpr_mortality_catalog()`](https://shanlong-who.github.io/exmort/reference/wpr_mortality_catalog.md)
  and
  [`wpr_mortality_data()`](https://shanlong-who.github.io/exmort/reference/wpr_mortality_catalog.md)
  offline. The Japan series includes official totals and deaths of
  unknown age.

- Combine observed deaths across non-overlapping age bands before
  fitting a baseline, using the model tab or
  [`aggregate_age_groups()`](https://shanlong-who.github.io/exmort/reference/aggregate_age_groups.md).
  Age shortcuts require complete coverage. Rates require a complete
  population denominator.

- Edit events, compare eight all-cause baseline models and inspect model
  diagnostics and event plots. Download model AIC in Excel and export a
  report in HTML, Word or PDF.

- Find major changes by version on the calculator overview in English
  and Simplified Chinese.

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
