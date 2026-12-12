# Monthly mortality models

Fit one monthly series and assess predictions on separate data. Negative
binomial limits average conditional quantiles over coefficient
uncertainty. Validate empirical coverage before using them in
surveillance.

## Usage

``` r
exmort_fit(baseline, model = c("nb", "historical"))

exmort_predict(object, newdata)

exmort_summary(observed, expected)

exmort_diagnostics(observed, prediction)
```

## Arguments

- baseline:

  Data frame with numeric YEAR, PERIOD (1 to 12) and NO_DEATHS.

- model:

  Negative binomial or same-month historical mean.

- object:

  Result of exmort_fit.

- newdata:

  Data frame with unique monthly YEAR and PERIOD pairs.

- observed, expected:

  Matched vectors of counts and positive estimates.

- prediction:

  Result of exmort_predict for the observed months in order.

## Value

A model list, or a data frame of predictions, totals and P-score, or
validation counts and mean absolute error, respectively.
