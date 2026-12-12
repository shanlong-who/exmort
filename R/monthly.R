# Load the same source that the standalone calculator ships.
monthly_engine <- local({
  engine <- NULL
  function() {
    if (is.null(engine)) {
      env <- new.env(parent = environment(monthly_engine))
      sys.source(system.file("app", "modules", "exmort_core.R", package = "exmort", mustWork = TRUE), envir = env)
      engine <<- env
    }
    engine
  }
})

#' Monthly mortality models
#'
#' Fit one monthly series and assess predictions on separate data. Negative
#' binomial limits average conditional quantiles over coefficient uncertainty.
#' Validate empirical coverage before using them in surveillance.
#' @param baseline Data frame with numeric YEAR, PERIOD (1 to 12) and NO_DEATHS.
#' @param model Negative binomial or same-month historical mean.
#' @param object Result of exmort_fit.
#' @param newdata Data frame with unique monthly YEAR and PERIOD pairs.
#' @param observed,expected Matched vectors of counts and positive estimates.
#' @param prediction Result of exmort_predict for the observed months in order.
#' @return A model list, or a data frame of predictions, totals and P-score,
#'   or validation counts and mean absolute error, respectively.
#' @export
exmort_fit <- function(baseline, model = c("nb", "historical")) {
  monthly_engine()$exmort_fit(baseline, model)
}

#' @rdname exmort_fit
#' @export
exmort_predict <- function(object, newdata) {
  monthly_engine()$exmort_predict(object, newdata)
}

#' @rdname exmort_fit
#' @export
exmort_summary <- function(observed, expected) {
  monthly_engine()$exmort_summary(observed, expected)
}

#' @rdname exmort_fit
#' @export
exmort_diagnostics <- function(observed, prediction) {
  monthly_engine()$exmort_diagnostics(observed, prediction)
}
