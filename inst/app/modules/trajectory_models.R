source_module("modules/common_functions.R")
source_module("modules/exmort_core.R")
source_module("modules/analysis_design.R")

historical_paths <- function(b, x, cycle, n) {
  # A repeated seasonal mean shares estimation error across forecast years.
  index <- x$season
  group <- split(b$NO_DEATHS, b$season)
  avg <- vapply(group, mean, numeric(1))
  spread <- vapply(group, stats::sd, numeric(1))
  means <- matrix(stats::rnorm(n * cycle, avg, spread / sqrt(lengths(group))), cycle)[index, , drop = FALSE]
  obs <- means + matrix(stats::rnorm(length(means), sd = spread[index]), nrow(x))
  margin <- stats::qnorm(.975) * spread * sqrt(1 + 1 / lengths(group))
  list(point = unname(avg[index]), mean = pmax(means, 0), predictive = pmax(obs, 0),
       limits = unname(cbind(pmax(0, avg - margin), avg + margin)[index, , drop = FALSE]))
}

arima_paths <- function(b, x, cycle, n) {
  step <- if (cycle == 12) "month" else "week"
  dates <- seq(min(period_date(b)), max(period_date(x)), by = step)
  index <- match(period_date(x), dates)
  if (!identical(as.integer(index[seq_len(nrow(b))]), seq_len(nrow(b))))
    stop("ARIMA needs a continuous training series. Remove gaps or choose another model.")
  series <- stats::ts(b$NO_DEATHS, frequency = cycle)
  fit <- forecast::auto.arima(series, seasonal = TRUE, stepwise = TRUE, approximation = TRUE)
  horizon <- length(dates) - nrow(b)
  pred <- forecast::forecast(fit, h = horizon)
  future <- replicate(n, as.numeric(stats::simulate(fit, nsim = horizon, future = TRUE)))
  training <- as.numeric(stats::fitted(fit))
  baseline <- matrix(stats::rnorm(nrow(b) * n, training, sqrt(fit$sigma2)), nrow(b))
  simulations <- rbind(baseline, matrix(future, nrow = horizon))[index, , drop = FALSE]
  point <- c(training, as.numeric(pred$mean))[index]
  list(point = pmax(0, point), predictive = pmax(simulations, 0), mean = NULL)
}

regression_paths <- function(b, x, key, cycle, n) {
  k <- if (cycle == 12) 5L else 9L
  s <- mgcv::s
  family <- switch(key, nb = mgcv::nb(), gam = mgcv::nb(), zip = {
    if (mean(b$NO_DEATHS == 0) < .05) stats::poisson() else mgcv::ziP()
  }, stats::quasipoisson())
  kind <- switch(key, karlinsky = "linear", his_tr = "quasi", quasipoisson = "quasi",
    zip = if (family$family == "poisson") "poisson" else "zip", "nb")
  fit <- if (key == "karlinsky") {
    stats::lm(NO_DEATHS ~ factor(season) + YEAR, data = b)
  } else if (key == "his_tr") {
    stats::glm(NO_DEATHS ~ factor(season) + YEAR + offset(logdays), data = b, family = family)
  } else if (key == "gam") {
    k <- if (cycle == 12) 6L else 10L
    mgcv::gam(NO_DEATHS ~ offset(logdays) + s(elapsed, k = 10) + s(season, bs = "cc", k = k),
      data = b, family = family, method = "REML", knots = list(season = c(0, cycle)))
  } else if (key == "nb" && cycle == 12L) {
    fit_monthly_nb(b)
  } else {
    mgcv::gam(NO_DEATHS ~ offset(logdays) + YEAR + s(season, bs = "cc", fx = TRUE, k = k),
      data = b, family = family, method = "REML", knots = list(season = c(0, cycle)))
  }
  if (identical(fit$converged, FALSE) || any(!is.finite(stats::coef(fit)))) stop("Model did not converge.")
  paths <- count_paths(fit, x, n, kind)
  if (key %in% c("gam", "nb", "zip")) {
    paths$family <- switch(kind, poisson = "Poisson fallback", zip = "Zero-inflated Poisson", "Negative binomial")
    paths$aic <- count_fit_aic(fit, b, paths$family)
  }
  paths
}

p_limits <- function(observed, means) {
  if (is.null(means)) return(matrix(NA_real_, length(observed), 2L))
  bounds <- path_limits(means)
  ratio <- function(d) ifelse(d > 0, 100 * (observed / d - 1), NA_real_)
  cbind(ratio(bounds[, 2]), ratio(bounds[, 1]))
}

trajectory_summary <- function(x, paths, overall = FALSE) {
  rows <- which(x$event_index != "0" & is.finite(x$NO_DEATHS))
  blocks <- if (overall) list("999" = rows) else split(rows, x$event_index[rows])
  dplyr::bind_rows(lapply(names(blocks), function(id) {
    i <- blocks[[id]]
    observed <- sum(x$NO_DEATHS[i])
    expected <- sum(x$EXP_DEATHS[i])
    draws <- observed - colSums(paths$predictive[i, , drop = FALSE])
    pi <- stats::quantile(draws, c(.025, .975), names = FALSE)
    means <- if (!is.null(paths$mean)) matrix(colSums(paths$mean[i, , drop = FALSE]), 1)
    pct <- p_limits(observed, means)
    row <- x[i[1], c("COUNTRY","ISO3","WM_IDENTIFIER","SEX","AGE_GROUP","AREA","CAUSE")]
    transform(row, event_index = id, event_name = if (overall) "All Events" else x$event_name[i[1]],
      PERIODS_USED = length(i), TOTAL_DEATHS = observed, TOTAL_EXPECTED = expected,
      TOTAL_EXCESS = observed - expected, TOTAL_SE = stats::sd(draws),
      EXCESS_LOWER = pi[1], EXCESS_UPPER = pi[2],
      P_SCORE = if (expected > 0) 100 * (observed / expected - 1) else NA_real_,
      P_LOWER = pct[1], P_UPPER = pct[2], FIT_FAMILY = x$FIT_FAMILY[1])
  }))
}

fit_trajectory <- function(data, key, n = 1000L) {
  x <- analysis_rows(data)
  history_check(x)
  cycle <- if (x$WM_IDENTIFIER[1] == "Month") 12L else 52L
  # Week 53 borrows the week 52 seasonal effect, retaining its date and deaths.
  x$season <- pmin(x$PERIOD, cycle)
  x$logdays <- if (cycle == 52) log(7) else log(as.numeric(lubridate::days_in_month(period_date(x))))
  x$elapsed <- as.numeric(period_date(x) - min(period_date(x))) / 365.2425
  b <- x[x$event_index == "0", , drop = FALSE]
  rownames(b) <- NULL
  paths <- withr::with_seed(1, switch(key,
    hist = historical_paths(b, x, cycle, n),
    arima = arima_paths(b, x, cycle, n),
    regression_paths(b, x, key, cycle, n)))
  if (any(!is.finite(paths$point)) || any(!is.finite(paths$predictive))) stop("Incomplete prediction trajectory.")
  bounds <- if (!is.null(paths$limits)) paths$limits else path_limits(paths$predictive)
  pct <- p_limits(x$NO_DEATHS, paths$mean)
  x$EXP_DEATHS <- paths$point
  x$LOWER_LIMIT <- bounds[, 1]
  x$UPPER_LIMIT <- bounds[, 2]
  x$EXCESS_DEATHS <- x$NO_DEATHS - x$EXP_DEATHS
  x$P_SCORE <- ifelse(x$EXP_DEATHS > 0, 100 * x$EXCESS_DEATHS / x$EXP_DEATHS, NA_real_)
  x$P_LOWER <- pct[, 1]
  x$P_UPPER <- pct[, 2]
  x$FIT_FAMILY <- if (is.null(paths$family)) switch(key,
    hist = "Seasonal mean", arima = "ARIMA/SARIMA", his_tr = "Quasi-Poisson trend",
    quasipoisson = "Quasi-Poisson", karlinsky = "Linear regression") else paths$family
  x$SERIES <- key
  x$FORECAST_ONLY <- !is.finite(x$NO_DEATHS)
  x$season <- x$logdays <- x$elapsed <- NULL
  attr(x, "count_aic") <- paths$aic
  attr(x, "overall_summary") <- trajectory_summary(x, paths, TRUE)
  attr(x, "summary_by_event") <- trajectory_summary(x, paths)
  x
}

run_trajectory <- function(src, key, n = 1000L) {
  groups <- series_groups(src)
  fits <- lapply(groups, fit_trajectory, key = key, n = n)
  out <- dplyr::bind_rows(fits)
  attr(out, "count_aic") <- lapply(fits, attr, "count_aic")
  for (name in c("overall_summary", "summary_by_event"))
    attr(out, name) <- dplyr::bind_rows(lapply(fits, attr, name))
  out
}
