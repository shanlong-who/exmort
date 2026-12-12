# Shared monthly numerical engine for the calculator, dashboard and snapshot publisher.
exmort_engine <- "monthly-1"

monthly_frame <- function(data, observed = TRUE) {
  fields <- c("YEAR", "PERIOD", if (observed) "NO_DEATHS")
  if (!is.data.frame(data) || !nrow(data) || !all(fields %in% names(data)) ||
      !all(vapply(data[fields], is.numeric, logical(1))) ||
      any(!is.finite(as.matrix(data[fields]))) || anyDuplicated(data[c("YEAR","PERIOD")]) ||
      any(data$YEAR != floor(data$YEAR) | data$YEAR < 1 | data$YEAR > 9999) ||
      any(!data$PERIOD %in% 1:12) || (observed && any(data$NO_DEATHS < 0))) {
    stop("Expected one finite monthly series with unique dates.")
  }
  dates <- as.Date(sprintf("%04d-%02d-01", data$YEAR, data$PERIOD))
  data$logdays <- log(as.numeric(lubridate::days_in_month(dates)))
  data
}

period_means <- function(data, n) {
  index <- as.character(seq_len(n))
  means <- as.numeric(tapply(data$NO_DEATHS, data$PERIOD, mean, na.rm = TRUE)[index])
  variance <- as.numeric(tapply(data$NO_DEATHS, data$PERIOD, stats::var, na.rm = TRUE)[index])
  count <- as.numeric(tapply(data$NO_DEATHS, data$PERIOD, length)[index])
  margin <- stats::qnorm(.975) * sqrt(variance * (1 + 1 / count))
  list(ave_deaths = means, ave_deaths_lower = means - margin, ave_deaths_upper = means + margin)
}

fit_monthly_nb <- function(data) {
  s <- mgcv::s
  offset <- stats::offset
  mgcv::gam(NO_DEATHS ~ offset(logdays) + YEAR + s(PERIOD, bs = "cc", fx = TRUE, k = 5),
            knots = list(PERIOD = c(0, 12)), method = "REML", family = mgcv::nb(), data = data)
}

predict_count_nb <- function(fit, data) {
  estimates <- mgcv::predict.gam(fit, newdata = data, se.fit = TRUE)
  theta <- fit$family$getTheta(TRUE)
  draws <- withr::with_seed(1, matrix(stats::rnorm(1000 * nrow(data),
    mean = estimates$fit, sd = estimates$se.fit), ncol = 1000))
  # Retain the calculator's mean of conditional quantiles. Coverage is audited separately.
  bound <- function(probability) {
    apply(draws, 1, function(x) mean(stats::qnbinom(probability, mu = exp(x), size = theta)))
  }
  data.frame(EXP_DEATHS = bound(.5), LOWER_LIMIT = bound(.025), UPPER_LIMIT = bound(.975))
}

exmort_fit <- function(baseline, model = c("nb", "historical")) {
  model <- match.arg(model)
  baseline <- monthly_frame(baseline)
  if (any(tabulate(baseline$PERIOD, nbins = 12) < 3L)) stop("Need at least three observations for each month.")
  fit <- if (model == "nb") fit_monthly_nb(baseline) else period_means(baseline, 12L)
  list(model = model, fit = fit, engine = exmort_engine)
}

exmort_predict <- function(object, newdata) {
  data <- monthly_frame(newdata, FALSE)
  if (object$model == "nb") return(predict_count_nb(object$fit, data))
  m <- object$fit
  data.frame(EXP_DEATHS = m$ave_deaths[data$PERIOD],
             LOWER_LIMIT = pmax(0, m$ave_deaths_lower[data$PERIOD]),
             UPPER_LIMIT = m$ave_deaths_upper[data$PERIOD])
}

exmort_summary <- function(observed, expected) {
  if (!length(observed) || length(observed) != length(expected) ||
      any(!is.finite(c(observed, expected))) || any(expected <= 0 | observed < 0)) {
    stop("Invalid or unmatched counts.")
  }
  excess <- sum(observed) - sum(expected)
  data.frame(observed = sum(observed), expected = sum(expected), excess = excess,
             p_score = 100 * excess / sum(expected))
}

exmort_diagnostics <- function(observed, prediction) {
  exmort_summary(observed, prediction$EXP_DEATHS)
  stopifnot(length(observed) == nrow(prediction), all(c("LOWER_LIMIT", "UPPER_LIMIT") %in% names(prediction)),
            all(is.finite(prediction$LOWER_LIMIT)), all(is.finite(prediction$UPPER_LIMIT)),
            all(prediction$LOWER_LIMIT <= prediction$UPPER_LIMIT))
  data.frame(months = length(observed), mae = mean(abs(observed - prediction$EXP_DEATHS)),
             covered = sum(observed >= prediction$LOWER_LIMIT & observed <= prediction$UPPER_LIMIT))
}
