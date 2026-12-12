\name{exmort_fit}
\alias{exmort_fit}
\alias{exmort_predict}
\alias{exmort_summary}
\alias{exmort_diagnostics}
\title{Monthly mortality models}
\usage{
exmort_fit(baseline, model = c("nb", "historical"))

exmort_predict(object, newdata)

exmort_summary(observed, expected)

exmort_diagnostics(observed, prediction)
}
\arguments{
\item{baseline}{Data frame with numeric YEAR, PERIOD (1 to 12) and NO_DEATHS.}
\item{model}{Negative binomial or same-month historical mean.}
\item{object}{Result of exmort_fit.}
\item{newdata}{Data frame with unique monthly YEAR and PERIOD pairs.}
\item{observed, expected}{Matched vectors of counts and positive estimates.}
\item{prediction}{Result of exmort_predict for the observed months in order.}
}
\value{A model list, or a data frame of predictions, totals and P-score, or validation counts and mean absolute error, respectively.}
\description{Fit one monthly series and assess predictions on separate data. Negative binomial limits average conditional quantiles over coefficient uncertainty. Validate empirical coverage before using them in surveillance.}
