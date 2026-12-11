library(testthat)
age_env <- app_module_env("cause_data.R")

test_that("the public API aggregates normalized source rows", {
  x <- data.frame(YEAR = 2024, PERIOD = 1, AGE_GROUP = c("70-74", "75+"),
                  NO_DEATHS = c(30,45), WM_IDENTIFIER = "Month")
  expect_equal(aggregate_age_groups(x, x$AGE_GROUP)$NO_DEATHS, 75)
})

test_that("model controls, plots and exports use the fitted aggregate", {
  # Opposing age trends make the interval of the sum distinguishable from
  # a sum of age-specific prediction limits.
  x <- expand.grid(YEAR = 2015:2020, PERIOD = 1:12,
                   AGE_GROUP = c("70-74", "75+"), stringsAsFactors = FALSE)
  x$NO_DEATHS <- ifelse(x$AGE_GROUP == "70-74", 50 + 2 * (x$YEAR - 2015),
                        50 - (x$YEAR - 2015)) + x$PERIOD
  x$POPULATION <- 10000
  x <- age_env$prepare_mortality_model_input(x)
  x$event_index <- ifelse(x$YEAR == 2020, "1", "0")
  x$event_name <- ifelse(x$YEAR == 2020, "Event", "")
  app <- app_module_env(c("cause_data.R", "model_run_module.R", "model_summary_module.R",
                          "plot_functions/plot_utils.R", "report_module.R"))
  rv <- shiny::reactiveValues(merged_data_ext = x, merged_data = x)
  shiny::testServer(app$model_run_module_server, args = list(rv = rv), {
    session$setInputs(sex = "Total", age_group = "70-74", model_hist = TRUE, run = 1)
    model_results()
    single <- rv$total_prediction
    expect_identical(unique(single$AGE_GROUP), "70-74")
    expect_equal(single$EXP_DEATHS[single$YEAR == 2020], 54 + (1:12))
    session$setInputs(age_mode = "custom", age_parts = c("70-74", "75+"), run = 2)
    model_results()
    fit <- subset(rv$total_prediction, YEAR == 2020)
    expected <- 102 + 2 * (1:12)
    half.width <- stats::qnorm(.975) * sqrt(stats::var(0:4) * (1 + 1/5))
    expect_equal(fit$NO_DEATHS, 105 + 2 * (1:12))
    expect_equal(fit$EXP_DEATHS, expected)
    expect_equal(fit$LOWER_LIMIT, expected - half.width)
    expect_equal(fit$UPPER_LIMIT, expected + half.width)
    expect_equal(fit$P_SCORE, 300 / expected)
    expect_equal(fit$EXCESS_RATE, rep(15, 12))
    expect_identical(unique(rv$overall_summary$AGE_GROUP), "70+")
    expect_identical(unique(rv$summary_by_event$AGE_GROUP), "70+")
    expect_identical(unique(rv$model_aic$AGE_GROUP), "70+")
    plot.data <- transform(rv$total_prediction, TimePoint = as.Date(sprintf("%04d-%02d-15", YEAR, PERIOD)))
    figure <- app$create_mortality_plot(plot.data, "ACM", "Total", "70+")
    expect_match(figure$labels$subtitle, "70+", fixed = TRUE)
  })
  shiny::testServer(app$model_summary_module_server, args = list(rv = rv), {
    session$setInputs(selected_sex = "Total", selected_age_group = "70+", selected_models = "Historical Average")
    saved <- openxlsx::read.xlsx(output$downloadTotalPredictions)
    expect_identical(unique(saved$AGE_GROUP), "70+")
    expect_true(all(c("EXCESS_RATE", "P_SCORE") %in% names(saved)))
  })
  shiny::testServer(app$report_module_server, args = list(rv = rv), {
    session$setInputs(selected_sex = "Total", selected_age_group = "70+", selected_models = "Historical Average",
                      include_summary = FALSE, include_tables = TRUE, include_plots = FALSE)
    session$setInputs(generate_report = 1, output_format = "docx")
    expect_match(report_content(), "Age Group: <strong>70+</strong>", fixed = TRUE)
    document <- xml2::read_xml(unz(output$download_report, "word/document.xml"))
    expect_match(xml2::xml_text(document), "70+", fixed = TRUE)
  })
  shiny::testServer(app$model_run_module_server, args = list(rv = rv), {
    session$setInputs(sex = "Total", age_mode = "custom", age_parts = "missing", model_hist = TRUE, run = 1)
    expect_null(model_results())
    expect_null(rv$total_prediction)
    expect_null(rv$model_aic)
  })
})
