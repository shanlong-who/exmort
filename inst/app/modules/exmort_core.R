# Shared monthly numerical engine for the calculator, dashboard and snapshot publisher.
exmort_engine <- "monthly-2"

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
  count <- as.numeric(tapply(data$NO_DEATHS, data$PERIOD, function(x) sum(is.finite(x)))[index])
  margin <- stats::qnorm(.975) * sqrt(variance * (1 + 1 / count))
  list(ave_deaths = means, ave_deaths_lower = means - margin, ave_deaths_upper = means + margin)
}

fit_monthly_nb <- function(data) {
  s <- mgcv::s
  offset <- stats::offset
  mgcv::gam(NO_DEATHS ~ offset(logdays) + YEAR + s(PERIOD, bs = "cc", fx = TRUE, k = 5),
            knots = list(PERIOD = c(0, 12)), method = "REML", family = mgcv::nb(), data = data)
}

# Draw one coefficient vector per trajectory to retain cross-period covariance.
count_paths <- function(fit, data, n = 1000L, kind = "nb") {
  design <- if (inherits(fit, "gam")) {
    mgcv::predict.gam(fit, newdata = data, type = "lpmatrix")
  } else {
    stats::model.matrix(stats::delete.response(stats::terms(fit)), data)
  }
  beta <- if (kind == "linear") {
    # Tied seasonal variances can change the pivot order across BLAS builds.
    # Use the full-rank linear fit's fixed coefficient order for seeded draws.
    mu <- stats::coef(fit)
    z <- matrix(stats::rnorm(length(mu) * n), nrow = length(mu))
    # The inverse of the triangular QR factor gives the coefficient covariance.
    t(mu + stats::sigma(fit) * backsolve(qr.R(fit$qr), z))
  } else {
    mgcv::rmvn(n, stats::coef(fit), stats::vcov(fit))
  }
  eta <- design %*% t(beta)
  if (kind != "linear") eta <- eta + data$logdays
  estimate <- as.numeric(stats::predict(fit, newdata = data, type = "response"))
  if (kind == "linear") {
    means <- pmax(eta, 0)
    predictive <- pmax(eta + stats::rnorm(length(eta), sd = stats::sigma(fit)), 0)
  } else if (kind == "zip") {
    means <- matrix(fit$family$predict(fit$family, eta = as.vector(eta))[[1]], nrow(data))
    predictive <- matrix(fit$family$rd(as.vector(eta), 1, 1), nrow(data))
  } else {
    means <- exp(eta)
    if (any(!is.finite(means))) stop("Unstable fitted trajectory.")
    values <- if (kind == "nb") {
      stats::rnbinom(length(eta), mu = means, size = fit$family$getTheta(TRUE))
    } else if (kind == "quasi") {
      # Moment-matched count distribution for overdispersed quasi-Poisson.
      phi <- summary(fit)$dispersion
      if (phi > 1) stats::rnbinom(length(eta), mu = means, size = means / (phi - 1)) else
        pmax(0, round(stats::rnorm(length(eta), means, sqrt(phi * means))))
    } else stats::rpois(length(eta), means)
    predictive <- matrix(values, nrow(data))
  }
  if (any(!is.finite(predictive)) || any(!is.finite(means)) || any(!is.finite(estimate)))
    stop("Unstable model predictions. Check the baseline and selected stratum.")
  list(point = pmax(0, estimate), mean = means, predictive = predictive)
}

path_limits <- function(x) {
  t(apply(x, 1L, stats::quantile, probs = c(.025, .975), names = FALSE))
}

predict_count_nb <- function(fit, data) {
  paths <- withr::with_seed(1, count_paths(fit, data))
  bounds <- path_limits(paths$predictive)
  data.frame(EXP_DEATHS = paths$point, LOWER_LIMIT = bounds[, 1], UPPER_LIMIT = bounds[, 2])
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
