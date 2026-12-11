test_that("public files match the catalogue, workbook import and registry", {
  catalog <- wpr_mortality_catalog()
  expect_equal(nrow(catalog), 28L)
  expect_false(anyDuplicated(catalog$ISO3) > 0L)
  chosen <- catalog[!is.na(catalog$File), ]
  expect_setequal(chosen$ISO3[chosen$Collection == "Default"],
    c("AUS","BRN","JPN","KOR","MYS","MNG","NZL","PHL","SGP","TUV"))
  expect_setequal(chosen$ISO3[chosen$Collection == "Supplementary"], c("IDN","NIU"))
  expect_equal(nrow(chosen), 12L)
  expect_true(all(startsWith(catalog$Source, "https://")))
  app <- app_module_env(c("cause_data.R", "utils.R"))
  withr::local_dir(exmort_app_dir())
  registry <- app$builtin_mortality_registry()
  expect_length(app$builtin_mortality_registry("Default"), 10L)
  expect_length(app$builtin_mortality_registry("Supplementary"), 2L)
  expect_length(app$builtin_mortality_registry("examples"), 7L)
  expect_setequal(list.files("XLSX/public", pattern = "[.]xlsx$"), chosen$File)
  for (i in seq_len(nrow(chosen))) {
    d <- wpr_mortality_data(chosen$ISO3[i])
    dates <- unique(sprintf("%04d-%02d", d$YEAR, d$PERIOD))
    expect_identical(range(dates), c(chosen$First[i], chosen$Last[i]))
    expect_equal(length(dates), chosen$Months[i])
    expect_identical(unique(d$ISO3), chosen$ISO3[i])
    path <- file.path("public", chosen$File[i])
    expect_true(path %in% unname(registry))
    workbook <- app$builtin_mortality_path(names(registry)[registry == path])
    expect_identical(app$mortality_sheet_names(workbook), "National level")
    events <- app$loadEventsData(workbook, "events")
    expect_equal(nrow(app$mergeEventsData(d, events)), nrow(d))
  }
  expect_error(wpr_mortality_data("CHN"), "No bundled series")
  expect_error(wpr_mortality_data(c("JPN","AUS")), "one three-letter")
})

test_that("Japan totals include unknown ages and population matches the 70+ example", {
  jpn <- wpr_mortality_data("jpn")
  national <- subset(jpn, SEX == "total" & YEAR == 2015 & PERIOD == 1)
  expect_equal(national$NO_DEATHS[national$AGE_GROUP=="Total"], 132291)
  expect_equal(national$NO_DEATHS[national$AGE_GROUP=="Unknown"], 17)
  expect_equal(sum(national$NO_DEATHS[national$AGE_GROUP!="Total"]), 132291)
  d <- subset(jpn, SEX == "total" & YEAR == 2024)
  parts <- c("70-74","75-79","80-84","85-89","90-94","95-99",">=100")
  combined <- aggregate_age_groups(d,parts)
  expect_equal(combined$NO_DEATHS[combined$PERIOD==12],141300)
  expect_equal(combined$POPULATION[combined$PERIOD==12],28842000)
  aus <- wpr_mortality_data("AUS")
  expect_false("70+" %in% names(app_module_env("age_aggregation.R")$age_presets(
    app_module_env("age_aggregation.R")$age_catalog(aus))))
  expect_equal(subset(aus,YEAR==2026 & PERIOD==8 & SEX=="Total" & AGE_GROUP=="Total")$NO_DEATHS,17076)
})

test_that("historical sources retain coverage and are excluded from the data menu", {
  catalog <- wpr_mortality_catalog()
  for (iso in c("WSM","FJI","COK","TON")) {
    row <- catalog[catalog$ISO3 == iso, ]
    expect_identical(row$Collection, "Source record")
    expect_true(is.na(row$File) && !is.na(row$Last))
    expect_error(wpr_mortality_data(iso), "No bundled series")
  }
})

test_that("a supplementary collection selected during startup populates the country menu", {
  withr::local_dir(exmort_app_dir())
  app <- app_module_env("data_process_module.R")
  rv <- shiny::reactiveValues()
  mock <- shiny::MockShinySession$new()
  messages <- list()
  mock$sendInputMessage <- function(inputId, message) {
    if (endsWith(inputId, "samplecountry")) messages <<- append(messages, list(message))
  }
  shiny::testServer(app$data_process_module_server, args = list(rv = rv), session = mock, {
    session$setInputs(dataset_collection = "Supplementary")
    expect_length(messages, 1L)
    expect_match(as.character(messages[[1]]$options), "Niue")
    expect_match(as.character(messages[[1]]$options), "Indonesia")
  })
})

test_that("dated datasets load through the Shiny built-in selector", {
  withr::local_dir(exmort_app_dir())
  app <- app_module_env("data_process_module.R")
  rv <- shiny::reactiveValues()
  registry <- app$builtin_mortality_registry()
  shiny::testServer(app$data_process_module_server,args=list(rv=rv),{
    codes <- c("JPN","PHL","TUV","IDN","NIU")
    for (iso in codes) {
      session$setInputs(dataset_collection=if (iso %in% c("IDN","NIU")) "Supplementary" else "Default")
      choice <- names(registry)[registry==file.path("public",paste0(iso,".xlsx"))]
      session$setInputs(samplecountry=choice,builtinsheetname="National level",builtineventsheetname="events")
      session$setInputs(loadBuiltinEvents=match(iso,codes))
      expect_identical(unique(rv$merged_data$ISO3),iso)
      expect_true(nzchar(rv$source_note))
      expect_true(all(c("event_name","event_index") %in% names(rv$merged_data)))
    }
  })
  phl <- wpr_mortality_data("PHL")
  expect_equal(sum(phl$NO_DEATHS[phl$YEAR==2025]),713114L)
  tuv <- wpr_mortality_data("TUV")
  expect_equal(sum(tuv$NO_DEATHS[tuv$YEAR==2025 & tuv$SEX=="Total"]),43L)
})
