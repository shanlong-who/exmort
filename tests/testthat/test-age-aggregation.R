library(testthat)
age_env <- app_module_env(c("cause_data.R", "age_aggregation.R"))

age_fixture <- function() {
  x <- expand.grid(AGE_GROUP = c("0-64", "65-69", "70-74", "75-99", ">=100", "Total"),
                   PERIOD = 1:3, SEX = c("Female", "Male"), stringsAsFactors = FALSE)
  x$NO_DEATHS <- c(2, 3, 4, 5, 6, 23)[match(x$AGE_GROUP, unique(x$AGE_GROUP))] +
    10 * (x$SEX == "Male")
  x$POPULATION <- 100 * x$NO_DEATHS
  age_env$normalize_mortality_data(transform(x, YEAR = 2024, COUNTRY = "Japan",
    ISO3 = "JPN", CAUSE = "Total", WM_IDENTIFIER = "Month"))
}

test_that("presets use unique exact partitions and inclusive age metadata", {
  x <- age_fixture()
  bands <- age_env$age_catalog(x)
  shortcuts <- age_env$age_presets(bands)
  expect_identical(shortcuts[["70+"]], c("70-74", "75-99", ">=100"))
  expect_identical(shortcuts[["65+"]], c("65-69", shortcuts[["70+"]]))
  expect_null(shortcuts[["80+"]])
  expect_null(age_env$age_presets(subset(bands, group != ">=100"))[["70+"]])
  expect_null(age_env$age_presets(subset(bands, group != "75-99"))[["70+"]])
  alt <- age_env$age_catalog(data.frame(AGE_GROUP = c("65-74", "75+", "65-69", "70-74")))
  expect_null(age_env$age_presets(alt)[["65+"]])
  expect_null(age_env$age_presets(subset(alt, group != "70-74"))[["70+"]])
  groups <- data.frame(AGE_GROUP = c("under 5", "5\u20139 years", "10 to 19", "20 and over"))
  parsed <- age_env$age_catalog(groups)
  expect_equal(parsed$lower, c(0, 5, 10, 20))
  expect_equal(parsed$upper, c(4, 9, 19, Inf))
  coded <- data.frame(AGE_GROUP = c("Band B", "Band A"), AGE_LOWER = c(75,70), AGE_UPPER = c(Inf,74))
  expect_identical(age_env$age_presets(age_env$age_catalog(coded))[["70+"]], c("Band A", "Band B"))
  expect_error(age_env$age_catalog(rbind(coded, transform(coded, AGE_LOWER = 72))), "inconsistent")
  expect_error(age_env$age_catalog(transform(coded, AGE_UPPER = NA_real_)), "Invalid")
})

test_that("counts and populations respect sex, area and reported totals", {
  x <- age_fixture()
  bands <- age_env$age_catalog(x)
  presets <- age_env$age_presets(bands)
  combine <- age_env$aggregate_age_series
  y <- combine(x, presets[["70+"]])
  expect_identical(unique(y$AGE_GROUP), "70+")
  expect_equal(y$NO_DEATHS, rep(c(15, 45), each = 3))
  expect_equal(y$POPULATION, 100 * y$NO_DEATHS)
  expect_equal(combine(x, presets[["65+"]])$NO_DEATHS[1], 18)
  official <- combine(x, "Total")
  expect_error(combine(x, presets[["All ages (reconstructed)"]]), "differs from the reported")
  rebuilt <- combine(subset(x, AGE_GROUP != "Total"), presets[["All ages (reconstructed)"]])
  expect_equal(official$NO_DEATHS[1], 23)
  expect_equal(rebuilt$NO_DEATHS[1], 20)
  expect_identical(unique(official$AGE_GROUP), "All ages (reported)")
  expect_identical(unique(rebuilt$AGE_GROUP), "All ages (reconstructed)")
  expect_error(combine(x, c("Total", "65-69")), "on its own")
  expect_error(combine(rbind(x, transform(x[1, ], AGE_GROUP = "Unknown")), presets[[1]]), "Unclassified")
  z <- combine(x, c("65-69", "75-99"))
  expect_identical(unique(z$AGE_GROUP), "Custom: 65-69 + 75-99")
  expect_error(combine(x, c("65-69", "70+")), "missing")
  expect_error(combine(rbind(x, transform(x, AGE_GROUP = "65+")), c("65+", "70-74")), "overlap")
  expect_error(combine(rbind(x, transform(x, COUNTRY = "Other")), "65-69"), "country")
  expect_error(combine(rbind(x, transform(x, WM_IDENTIFIER = "Week")), "65-69"), "frequency")
  expect_equal(nrow(combine(rbind(x, transform(x, AREA = "Other")), presets[["70+"]])), 12L)
})

test_that("every age must be observed throughout the period and metadata must agree", {
  x <- age_fixture()
  selected <- c("70-74", "75-99")
  combine <- age_env$aggregate_age_series
  i <- which(x$AGE_GROUP == selected[1])[1]
  expect_error(combine(x[-i, ], selected), "Missing age-group records")
  expect_error(combine(x[x$PERIOD != 2, ], selected), "Missing time points")
  expect_error(combine(rbind(x, x[i, ]), selected), "Duplicate")
  expect_error(combine(transform(x, NO_DEATHS = replace(NO_DEATHS, i, NA)), selected), "Missing deaths")
  expect_error(combine(transform(x, SOURCE = ifelse(PERIOD == 2, "B", "A")), selected), "sources")
  expect_error(combine(transform(x, event_index = AGE_GROUP), selected), "metadata")
  expect_error(combine(transform(x, POPULATION_UNIT = "thousands"), selected), "unit")
  expect_error(combine(transform(x, POPULATION = -1), selected), "non-negative")
  expect_error(combine(transform(x, POPULATION = 0), selected), "zero population")
  z <- combine(transform(x, POPULATION = replace(POPULATION, i, NA)), selected)
  expect_equal(sum(is.na(z$POPULATION)), 1)
  w <- x[x$PERIOD %in% c(1,2), ]
  w$YEAR <- ifelse(w$PERIOD == 1, 2020, 2021)
  w$PERIOD <- ifelse(w$PERIOD == 1, 53, 1)
  w$WM_IDENTIFIER <- "Week"
  expect_equal(nrow(combine(w, selected)), 4L)
  expect_error(combine(transform(w, PERIOD = ifelse(PERIOD == 53, 52, PERIOD)), selected), "time points")
})

test_that("period estimates use the combined model interval and crude denominator", {
  d <- data.frame(SEX = "Total", AGE_GROUP = "70+", YEAR = 2024, PERIOD = 1:2,
                  NO_DEATHS = c(120, 80), EXP_DEATHS = c(100, 0),
                  LOWER_LIMIT = c(90, 0), UPPER_LIMIT = c(112, 8))
  model <- age_env$age_prediction_metrics(d, transform(d, POPULATION = c(20000,NA)), FALSE)
  expect_equal(model$EXCESS_DEATHS, c(20,80))
  expect_equal(model$P_SCORE, c(20,NA))
  expect_equal(model$EXCESS_RATE, c(100,NA))
  expect_equal(c(model$EXCESS_LOWER[1],model$EXCESS_UPPER[1]), c(8,30))
  expect_equal(c(model$RATE_LOWER[1],model$RATE_UPPER[1]), c(40,150))
  expect_equal(model$P_LOWER[1], 100 * (120 / 112 - 1))
  expect_equal(model$P_UPPER, c(100 * (120 / 90 - 1), NA))
  cause <- age_env$age_prediction_metrics(transform(d, P_LOWER = 1, P_UPPER = 4), d, TRUE)
  expect_equal(cause$P_LOWER, c(1,1))
  expect_false("EXCESS_RATE" %in% names(cause))
})
