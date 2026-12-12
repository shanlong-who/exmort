review.app <- app_module_env(c("cause_data.R", "model_run_module.R"))
example_series <- function(weekly = FALSE) {
  x <- if (weekly) {
    dates <- seq(as.Date("2014-12-29"), as.Date("2020-12-28"), by = "week")
    data.frame(YEAR = lubridate::isoyear(dates), PERIOD = lubridate::isoweek(dates), WM_IDENTIFIER = "Week")
  } else expand.grid(PERIOD = 1:12, YEAR = 2015:2025)
  x$NO_DEATHS <- 100 + x$PERIOD + (x$YEAR - 2015) + (x$YEAR * x$PERIOD) %% 7
  x$event_index <- ifelse(x$YEAR %in% 2020:2022, "1", "0")
  x$event_name <- ifelse(x$event_index == "1", "COVID", "")
  review.app$prepare_mortality_model_input(x)
}

test_that("post-event observations never train or score a forecast", {
  x <- example_series()
  z <- review.app$design_series(x, as.Date("2016-01-01"), as.Date("2019-12-31"),
    as.Date(c("2017-01-01","2017-12-31")))
  expect_equal(sum(z$event_index %in% "0"), 36)
  expect_equal(sum(is.na(z$event_index)), 60)
  expect_error(review.app$design_series(x, end = "2020-02-01"), "before")
  for (key in c("hist", "nb", "gam", "karlinsky")) {
    a <- review.app$fit_checked(x, key)
    b <- review.app$fit_checked(subset(x, YEAR < 2023), key)
    expect_equal(a$EXP_DEATHS, b$EXP_DEATHS)
    expect_equal(attr(a, "overall_summary"), attr(b, "overall_summary"))
    expect_equal(attr(a, "overall_summary")$PERIODS_USED, 36L)
  }
})

test_that("incomplete data cannot produce misleading totals or zero-width intervals", {
  x <- example_series()
  expect_error(review.app$fcn_hist(subset(x, YEAR >= 2019)), "two observations")
  expect_error(review.app$fcn_hist(subset(x, YEAR >= 2020 | PERIOD != 1)), "missing baseline")
  expect_error(review.app$fcn_hist(subset(x, YEAR != 2021 | PERIOD != 3)), "missing periods")
  x$NO_DEATHS[x$YEAR == 2020 & x$PERIOD == 3] <- NA
  expect_error(review.app$fcn_nb(x), "Missing counts")
})

test_that("all models retain every ISO observation including week 53", {
  x <- example_series(TRUE)
  x$NO_DEATHS[x$YEAR == 2020 & x$PERIOD == 53] <- 400
  for (key in c("hist","nb","gam","karlinsky","his_tr","quasipoisson","zip","arima")) {
    a <- review.app$fit_checked(x, key, n = 100L)
    s <- attr(a, "overall_summary")
    expect_equal(s$PERIODS_USED, 53L, info = key)
    expect_equal(s$TOTAL_DEATHS, sum(x$NO_DEATHS[x$YEAR == 2020]), info = key)
    expect_equal(s$TOTAL_DEATHS - s$TOTAL_EXPECTED, s$TOTAL_EXCESS)
    expect_true(all(is.finite(a$EXP_DEATHS)))
    if (key == "zip") expect_match(s$FIT_FAMILY, "fallback")
    if (key == "arima") expect_true(is.na(s$P_LOWER))
  }
  expect_error(review.app$normalize_mortality_data(transform(x[1, ], YEAR = 2019, PERIOD = 53)), "ISO week")
})

test_that("P-score limits follow the observed deaths and simulations preserve the RNG", {
  x <- example_series()
  x$NO_DEATHS[x$YEAR == 2020] <- 300
  set.seed(123)
  seed <- .Random.seed
  a <- review.app$fcn_nb(x)
  expect_identical(seed, .Random.seed)
  peak <- subset(a, YEAR == 2020)
  expect_true(all(peak$P_LOWER > 50 & peak$P_UPPER > peak$P_SCORE))
  s <- attr(a, "overall_summary")
  expect_true(s$EXCESS_LOWER < s$TOTAL_EXCESS && s$TOTAL_EXCESS < s$EXCESS_UPPER)
  expect_equal(s$TOTAL_EXCESS, sum(a$EXCESS_DEATHS[a$event_index == "1"]))
  b <- subset(x, YEAR < 2020)
  expect_equal(exmort_predict(exmort_fit(b), a)$EXP_DEATHS, a$EXP_DEATHS)
})

test_that("validation ignores target deaths and compares only matching windows", {
  x <- example_series()
  keys <- c(Mean = "hist", Trend = "karlinsky")
  a <- review.app$review_baseline(x, keys)
  expect_equal(nrow(a$rows), 4L)
  expect_true(all(a$ranking$Folds == 2))
  x$NO_DEATHS[x$YEAR >= 2020] <- 0
  expect_equal(review.app$review_baseline(x, keys), a)
  expect_error(review.app$review_baseline(x, keys, 3L), "Insufficient")
  sensitivity <- review.app$review_baseline(x, keys, sensitivity = TRUE)$rows
  expect_equal(nrow(sensitivity), 6L)
  expect_true(all(sensitivity$Observed == 0))
  expect_true(all(sensitivity$Periods == 36))
  expect_equal(length(unique(sensitivity$Baseline)), 3L)
})

test_that("the COVID preset marks later data excluded and permits baseline edits", {
  withr::local_dir(exmort_app_dir())
  app <- app_module_env("data_process_module.R")
  rv <- shiny::reactiveValues()
  registry <- app$builtin_mortality_registry()
  shiny::testServer(app$data_process_module_server, args = list(rv = rv), {
    choice <- names(registry)[registry == file.path("public", "PHL.xlsx")]
    session$setInputs(dataset_collection = "Default", samplecountry = choice,
                      builtinsheetname = "National level", builtineventsheetname = "events", loadBuiltinEvents = 1)
    session$setInputs(covid = 1)
    expect_equal(sum(rv$merged_data$event_index %in% "0"), 60)
    expect_equal(sum(is.na(rv$merged_data$event_index)), 36)
    session$setInputs(base_range = as.Date(c("2016-01-01","2019-12-31")),
                      target_range = as.Date(c("2020-01-01","2022-12-31")), apply_baseline = 1)
    expect_equal(sum(rv$merged_data$event_index %in% "0"), 48)
    session$setInputs(reset_design = 1)
    expect_equal(sum(rv$merged_data$event_index %in% "0"), 120)
  })
})

test_that("trailing forecast-only periods never enter the observed totals", {
  x <- example_series()
  x$NO_DEATHS[x$YEAR == 2022 & x$PERIOD > 6] <- NA
  fit <- review.app$fit_checked(x, "hist")
  totals <- attr(fit, "overall_summary")
  expect_equal(sum(fit$FORECAST_ONLY), 6L)
  expect_equal(totals$PERIODS_USED, 30L)
  expect_equal(totals$TOTAL_EXCESS, sum(fit$EXCESS_DEATHS[fit$event_index == "1" & !fit$FORECAST_ONLY]))
  expect_match(attr(fit, "notes"), "forecast only")
})

test_that("the screening rule rejects poor interval coverage and small validation sets", {
  x <- example_series()
  ranked <- review.app$review_baseline(x, c(Mean = "hist", Trend = "karlinsky"))$ranking
  expect_false(any(ranked$Coverage_pct < 80 & ranked$Assessment == "Recommended"))
  single <- review.app$review_baseline(x, c(Mean = "hist", Trend = "karlinsky"), 2L)$ranking
  expect_false(any(single$Assessment == "Recommended"))
})

test_that("linear paths use the same seasonal draw order across platforms", {
  x <- example_series()
  fit <- stats::lm(NO_DEATHS ~ factor(PERIOD) + YEAR, data = x[x$YEAR < 2020, ])
  paths <- withr::with_seed(1, review.app$count_paths(fit, x, 40, "linear"))
  z <- withr::with_seed(1, matrix(stats::rnorm(13 * 40), nrow = 13))
  root <- solve(qr.R(fit$qr)) * stats::sigma(fit)
  expect_equal(unname(tcrossprod(root)), unname(stats::vcov(fit)))
  expected <- stats::model.matrix(~ factor(PERIOD) + YEAR, x) %*%
    (stats::coef(fit) + root %*% z)
  expect_equal(unname(paths$mean), unname(expected), tolerance = 1e-7)
})
