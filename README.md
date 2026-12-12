# exmort <a href="https://shanlong-who.github.io/exmort/"><img src="man/figures/logo.png" align="right" height="140" alt="exmort hex logo showing observed deaths above an expected baseline" /></a>

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/exmort)](https://cran.r-project.org/package=exmort)
[![Lifecycle: mature](https://img.shields.io/badge/lifecycle-mature-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![CRAN downloads](https://cranlogs.r-pkg.org/badges/grand-total/exmort)](https://cran.r-project.org/package=exmort)
<!-- badges: end -->

**All-Cause and Excess Mortality Calculator** — an R Shiny application for
estimating all-cause mortality and excess mortality from country-level weekly
or monthly death counts, developed at the WHO Regional Office for the Western
Pacific (WPRO).

You supply observed deaths and an event calendar (e.g. COVID-19 waves,
typhoons). The app fits one or more statistical baseline models using periods
before the first event, estimates expected deaths across the observed
series, and reports excess deaths, P-scores and confidence limits with tables,
plots and downloadable reports.

In **Model → Age analysis**, keep **Fit age groups separately** for individual
results. Choose **Combine age groups** to fit one series for the selected
bands. A shortcut such as **70+** appears when one exact partition exists.
Choose **Use reported all ages** to fit the supplied total. See the
[data preparation guide](vignettes/data-preparation.Rmd) for checks and an R example.

Baseline models included:

- Historical average
- Negative binomial regression
- Quasi-Poisson regression
- Zero-inflated Poisson
- ARIMA / SARIMA
- Generalized additive model (GAM spline)
- Karlinsky–Kobak model

Documentation: <https://shanlong-who.github.io/exmort/>

Version 0.1.2 also supports selecting one country and one
cause of death from a monthly workbook. It includes official Australian
(2015-August 2026) and Philippine (2019-2024) examples, a cause-specific template,
and separate historical-average and negative-binomial baselines. The eight
all-cause models and the AIC diagnostics are available in the Model tab. See the
[cause-specific guide](https://github.com/shanlong-who/exmort/blob/main/inst/app/CAUSE_SPECIFIC.md) for use and data limitations.
The Philippine example compares 2024 with pandemic-inclusive 2019-2023 history;
it is not a pre-pandemic counterfactual. The guide reports the held-out
prediction coverage for each country and model.

## Guides

The built-in menu lists 10 national monthly datasets with pre-pandemic
and pandemic observations. The supplementary collection includes Indonesia
and Niue. The source directory covers all 28 Western Pacific countries.
Use `wpr_mortality_catalog()` for availability, date basis and caveats, and
`wpr_mortality_data("JPN")` to read the same national data in R. Consult the
Sources sheet before fitting a model. Indonesia covers deaths registered
during the year of occurrence. Niue starts in 2022. Historical coverage and
sources for the Cook Islands, Fiji, Samoa and Tonga remain in the directory.

| Guide | What you will learn |
|---|---|
| [Getting started](https://shanlong-who.github.io/exmort/articles/exmort.html) | Install the package, run a built-in example and export a report |
| [Preparing data](https://shanlong-who.github.io/exmort/articles/data-preparation.html) | Fill the weekly or monthly workbook and define the event calendar |
| [Models and interpretation](https://shanlong-who.github.io/exmort/articles/models-and-interpretation.html) | Compare baselines, read uncertainty and explain excess deaths and P-scores |

Open the [browser calculator](https://shanlong-who.github.io/excess-mortality/)
to try a built-in example, or launch the package locally from R as shown below.

## Installation

Install from [CRAN](https://cran.r-project.org/package=exmort):

``` r
install.packages("exmort")
```

Install the latest tagged GitHub release:

``` r
# install.packages("remotes")
remotes::install_github("shanlong-who/exmort@*release")
```

## Usage

``` r
library(exmort)
run_app()
```

In version 0.1.2, select **English** or **简体中文** from **Language / 语言** in the navigation bar. You can switch during an analysis and keep your data, choices and fitted results. Generated reports use English.

The app opens in your default web browser and runs entirely on your machine —
no data leaves your computer. Built-in example datasets for several countries
are included; you can also upload your own workbook using the templates on the
**Data** tab.

Start with **Data → Upload Data → Built-in example data**, select a country
and its mortality and event sheets, then click **Merge Built-in Data**.
Review **View Data**, open **Model**, choose a group and click **Run Model**.
Inspect **Tables** and **Plots** before generating an HTML report.

In version 0.3.0, select **Data → Analysis settings**. The baseline must
precede the first event. Check the active windows and the data readiness
message before fitting. Use **Model comparison and validation** to evaluate
predictions on past years and compare shorter baselines. The workbook's
last-year example does not define a COVID-19 analysis.

Use RStudio's Stop button or Escape in the console to stop the app.

## Optional features

- **Word (.docx) reports** are available directly from the Report tab.
- **PDF reports** need Pandoc and XeLaTeX, for example from
  `tinytex::install_tinytex()`.

## License

GPL-3. © World Health Organization Regional Office for the Western Pacific.
