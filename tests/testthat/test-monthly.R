test_that("monthly monitoring functions retain dates and aggregate counts", {
  d <- expand.grid(PERIOD = 1:12, YEAR = 2015:2018)
  d$NO_DEATHS <- 100 + d$PERIOD + rep(c(0, 1, 5, 2), each = 12)
  for (model in c("nb", "historical")) {
    fit <- exmort_fit(d[1:36, ], model)
    pred <- exmort_predict(fit, d[37:48, ])
    expect_equal(nrow(pred), 12L)
    expect_equal(exmort_diagnostics(d$NO_DEATHS[37:48], pred)$months, 12L)
  }
  expect_equal(exmort_summary(c(1, 5), c(1, 4))$p_score, 20)
  expect_error(exmort_fit(rbind(d, d[1, ])), "unique")
})
