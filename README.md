# exmort <a href="https://shanlong-who.github.io/exmort/"><img src="man/figures/logo.png" align="right" height="140" alt="exmort hex logo showing observed deaths above an expected baseline" /></a>

<!-- badges: start -->
[![CRAN status](https://img.shields.io/cran/v/exmort?color=087F83&label=CRAN)](https://cran.r-project.org/package=exmort)
[![Lifecycle: mature](https://img.shields.io/badge/lifecycle-mature-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![Total CRAN downloads](https://cranlogs.r-pkg.org/badges/grand-total/exmort)](https://cran.r-project.org/package=exmort)
[![R-CMD-check](https://github.com/shanlong-who/exmort/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/shanlong-who/exmort/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Compare recorded deaths with a statistical baseline, inspect uncertainty and export a report using weekly or monthly mortality data.

**[Open the browser calculator](https://shanlong-who.github.io/excess-mortality/)** · [Getting started](https://shanlong-who.github.io/exmort/articles/exmort.html) · [Prepare data](https://shanlong-who.github.io/exmort/articles/data-preparation.html) · [Models and interpretation](https://shanlong-who.github.io/exmort/articles/models-and-interpretation.html)

![Philippines, all ages and both sexes. Monthly registered deaths in black and the negative binomial baseline in blue, with the 2020–2022 event period highlighted.](man/figures/readme-mort-plots.png)

## Reproduce the Philippine example

The screenshots use **exmort 0.3.0 in local R**. You can also explore the built-in data in the separately deployed browser calculator. Its export options may differ.

1. **Data** — Choose **Built-in example data → Philippines (2015-01 to 2025-12)**. Keep **National level** and **events**, then click **Merge Built-in Data**. Select **Total** for cause of death.
2. **Analysis settings** — Choose **Use COVID-19 preset**. Check for **60 baseline months** from January 2015 through December 2019 and an event from January 2020 through December 2022. The workbook’s last-year event is a demonstration holdout. Set the dates explicitly for your own question.
3. **Model** — Keep **Total** for sex and age. Select **Historical Average** and **Negative Binomial Regression**. Review data readiness, then run both models. The first gives a simple historical reference. The second allows the variance of counts to exceed their mean.
4. **Tables and Plots** — Compare the same months and groups under both baselines. Inspect the uncertainty bands. Use **Model comparison and validation** to check predictions for earlier periods before choosing a baseline.
5. **Report** — Select both models, generate the report, choose **HTML** and download it. Check the dates at the top before sharing.

<details>
<summary>Check the model settings and report preview</summary>

![Model settings show one Philippine series with 60 eligible baseline months and no missing counts in selected rows.](man/figures/readme-mort-model.png)

![The report separates the historical average and negative binomial results, with prediction intervals for excess deaths and confidence intervals for P-scores.](man/figures/readme-mort-report.png)

</details>

### Read the result

The Philippine series counts **registered deaths by month of occurrence**. This example uses death counts without adjustment for under-registration. Expected deaths are a model estimate of what might have occurred without the specified event.

| Quantity | Interpretation |
| --- | --- |
| Recorded deaths | Counts in the selected source and period |
| Expected deaths | Baseline prediction for the same period and group |
| Excess deaths | Recorded minus expected deaths |
| P-score | Excess deaths divided by expected deaths, expressed as a percentage when the denominator is positive |

Report the baseline, event dates and uncertainty with each estimate. The difference alone cannot attribute deaths to a specific cause.

## Choose a version

| Distribution | Features used here |
| --- | --- |
| [CRAN 0.1.2](https://cran.r-project.org/package=exmort) | Start the app, fit all-cause models or select a single cause. |
| 0.2.0 | Adds national data helpers and age aggregation. |
| [GitHub 0.3.0](https://github.com/shanlong-who/exmort/releases/tag/v0.3.0) | Adds independent pre-event windows and rolling validation. Use this version for the walkthrough. |

For the walkthrough, install the tagged version.

```r
# install.packages("remotes")
remotes::install_github("shanlong-who/exmort@v0.3.0", upgrade = "never")
```

For the CRAN version, use `install.packages("exmort")` instead. Start a fresh R session after installation.

```r
library(exmort)
run_app()
```

The local R app processes workbooks on your computer. Use the language menu for English or Simplified Chinese. Reports are in English. The local app exports HTML and Word directly. Direct PDF generation requires Pandoc and XeLaTeX. You can also print the HTML report to PDF. Use RStudio’s Stop button to end the session.

## Choose the series and model

**All causes.** The eight choices are historical average, negative binomial, quasi-Poisson, zero-inflated Poisson, ARIMA, seasonal ARIMA (SARIMA), a generalized additive model and the Karlinsky–Kobak model. In **Model → Age analysis**, fit separate age groups, combine non-overlapping bands or use the reported all-age total. Check that the selected bands cover the intended ages exactly once.

**One cause.** The monthly workflow fits historical-average and negative-binomial baselines for one country and cause at a time. The Australian and Philippine workbooks have different histories. The Philippine cause-specific example compares 2024 with **2019–2023**, which includes pandemic years. It answers a different question from the all-cause example above. See the [cause-specific guide](https://github.com/shanlong-who/exmort/blob/main/inst/app/CAUSE_SPECIFIC.md) for validation and limitations.

## Data coverage

- **10 built-in monthly examples** include pre-pandemic and pandemic observations. Check the Sources sheet for date basis and revisions.
- **Two supplementary series** cover Indonesia and Niue. Indonesia includes deaths registered during the year of occurrence. Niue starts in 2022.
- **28 Western Pacific countries** appear in the source directory. Some entries document historical coverage only. Check availability before planning a model.

In 0.2.0 or later, inspect the directory and read an example directly from R.

```r
library(exmort)
catalog <- wpr_mortality_catalog()
japan <- wpr_mortality_data("JPN")
head(japan)
```

[Documentation](https://shanlong-who.github.io/exmort/) · [Version history](https://github.com/shanlong-who/exmort/blob/main/NEWS.md) · [Report an issue](https://github.com/shanlong-who/exmort/issues) · `citation("exmort")`

Developed at the WHO Regional Office for the Western Pacific (WPRO).

## License

GPL-3. © World Health Organization Regional Office for the Western Pacific.
