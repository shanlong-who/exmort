# Validation uses complete pre-event seasons only. No event count enters a fold.
fit_checked <- function(data, key, n = 1000L) {
  warnings <- character()
  data <- analysis_rows(data)
  groups <- series_groups(data)
  for (g in groups) {
    b <- history_check(g)
    if (!setequal(period_date(g[g$event_index != "0", ]), period_date(data[data$event_index != "0", ])))
      stop("One or more strata have missing event periods.")
    if (nrow(b) < if (b$WM_IDENTIFIER[1] == "Week") 156L else 36L)
      warnings <- c(warnings, "Short baseline. Interpret intervals cautiously.")
    if (any(b$PERIOD == 53) || any(g$PERIOD == 53))
      warnings <- c(warnings, "Week 53 retained. Seasonal models share the week 52 effect.")
    if (length(seq(min(period_date(b)), max(period_date(b)), by = if (b$WM_IDENTIFIER[1] == "Week") "week" else "month")) > nrow(b))
      warnings <- c(warnings, "The baseline contains gaps.")
  }
  fit <- withCallingHandlers(
    if (is_cause_series(data)) run_cause_model(data, key) else run_trajectory(data, key, n),
    warning = function(w) {
      warnings <<- unique(c(warnings, conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
  event <- data$event_index != "0" & is.finite(data$NO_DEATHS)
  if (anyNA(data$NO_DEATHS)) warnings <- c(warnings, "Trailing blank periods are forecast only and excluded from totals.")
  summary <- attr(fit, "overall_summary")
  if (nrow(fit) != nrow(data) || any(!is.finite(fit$EXP_DEATHS)) ||
      nrow(summary) != length(groups) || sum(summary$TOTAL_DEATHS) != sum(data$NO_DEATHS[event]) ||
      any(!is.finite(summary$TOTAL_EXCESS)) ||
      any(abs(summary$TOTAL_DEATHS - summary$TOTAL_EXPECTED - summary$TOTAL_EXCESS) > 1e-6))
    stop("Incomplete or inconsistent results. Check each stratum.")
  if ("FIT_FAMILY" %in% names(fit) && any(fit$FIT_FAMILY == "Poisson fallback"))
    warnings <- c(warnings, "Poisson fallback. Fewer than 5% of baseline counts are zero.")
  observed <- is.finite(fit$NO_DEATHS)
  if (any(observed & !is.finite(fit$P_SCORE))) warnings <- c(warnings, "P-score unavailable for zero expected deaths.")
  if (any(observed & (!is.finite(fit$P_LOWER) | !is.finite(fit$P_UPPER))))
    warnings <- c(warnings, "Some P-score intervals are unavailable.")
  if (any(!is.finite(fit$LOWER_LIMIT) | !is.finite(fit$UPPER_LIMIT)) ||
      any(!is.finite(summary$EXCESS_LOWER) | !is.finite(summary$EXCESS_UPPER)))
    stop("Incomplete prediction intervals.")
  attr(fit, "notes") <- unique(warnings)
  fit
}

validation_windows <- function(data, horizon = 1L) {
  b <- data[data$event_index == "0", , drop = FALSE]
  sizes <- table(b$YEAR)
  years <- as.integer(names(sizes))
  required <- if (b$WM_IDENTIFIER[1] == "Month") rep(12L, length(years)) else
    lubridate::isoweek(as.Date(sprintf("%04d-12-28", years)))
  years <- years[as.integer(sizes) == required]
  starts <- years[vapply(years, function(y)
    all(seq(y - 3L, y + horizon - 1L) %in% years), logical(1))]
  lapply(tail(starts, 3L), function(y) {
    x <- b[b$YEAR < y + horizon, , drop = FALSE]
    x$event_index <- ifelse(x$YEAR >= y, "1", "0")
    x$event_name <- ifelse(x$YEAR >= y, "Validation", "")
    x
  })
}

review_baseline <- function(data, keys, horizon = 1L, sensitivity = FALSE, tick = function(...) NULL) {
  x <- analysis_rows(data)
  if (length(series_groups(x)) != 1L) stop("Select one stratum for comparison.")
  b <- history_check(x)
  windows <- if (sensitivity) {
    years <- sort(unique(b$YEAR))
    lapply(head(years, min(3L, length(years) - 1L)), function(y) x[x$YEAR >= y, , drop = FALSE])
  } else validation_windows(x, horizon)
  if (!length(windows)) stop("Insufficient historical data for model validation.")
  results <- list()
  for (w in windows) for (label in names(keys)) {
    tick(label, 1 / (length(keys) * length(windows)))
    base <- w[w$event_index == "0", , drop = FALSE]
    test <- w[w$event_index != "0", , drop = FALSE]
    row <- data.frame(Model = label, Baseline = window_label(base), Target = window_label(test),
                      Periods = nrow(test), stringsAsFactors = FALSE)
    score <- tryCatch({
      fit <- fit_checked(w, keys[[label]], 1000L)
      z <- fit[fit$event_index != "0", , drop = FALSE]
      delta <- z$NO_DEATHS - z$EXP_DEATHS
      lag <- if (base$WM_IDENTIFIER[1] == "Week") 52L else 12L
      scale <- mean(abs(diff(base$NO_DEATHS, lag = lag)))
      row$Fit <- if ("FIT_FAMILY" %in% names(fit)) paste(unique(fit$FIT_FAMILY), collapse = " ") else label
      row$Notes <- paste(attr(fit, "notes"), collapse = " ")
      if (sensitivity) {
        summary <- attr(fit, "overall_summary")
        row$Observed <- summary$TOTAL_DEATHS
        row$Expected <- summary$TOTAL_EXPECTED
        row$Excess <- summary$TOTAL_EXCESS
        row$P_score <- summary$P_SCORE
      } else {
        row$MAE <- mean(abs(delta))
        row$Bias <- mean(-delta)
        row$Total_error <- -sum(delta)
        row$Coverage_pct <- 100 * mean(z$NO_DEATHS >= z$LOWER_LIMIT & z$NO_DEATHS <= z$UPPER_LIMIT)
        row$Width <- mean(z$UPPER_LIMIT - z$LOWER_LIMIT)
        row$MASE <- if (scale > 0) row$MAE / scale else NA_real_
        row$Lag1 <- if (stats::sd(delta) > 0) as.numeric(stats::acf(delta, lag.max = 1, plot = FALSE)$acf[2]) else NA_real_
      }
      row
    }, error = function(e) transform(row, Notes = conditionMessage(e), Fit = "Failed"))
    results[[length(results) + 1L]] <- score
  }
  rows <- dplyr::bind_rows(results)
  if (sensitivity) return(list(rows = rows, ranking = NULL))
  if (!"MAE" %in% names(rows)) return(list(rows = rows, ranking = NULL))
  rank <- rows %>% dplyr::summarise(
    Folds = sum(is.finite(MAE)), Absolute_total_error = mean(abs(Total_error)),
    MAE = mean(MAE), Bias = mean(Bias), Coverage_pct = mean(Coverage_pct),
    Width = mean(Width), MASE = mean(MASE), Lag1 = mean(Lag1), .by = Model) %>%
    dplyr::arrange(Absolute_total_error, MAE)
  rank$Assessment <- ifelse(rank$Folds < length(windows), "Incomplete", "Alternative")
  complete <- rank$Folds == length(windows)
  rank$Assessment[complete & rank$Coverage_pct < 80] <- "Low coverage"
  eligible <- which(complete & rank$Coverage_pct >= 80)
  if (length(windows) >= 2L && length(eligible) >= 2L) {
    best <- rank$Absolute_total_error[eligible[1]]
    rank$Assessment[eligible[rank$Absolute_total_error[eligible] <= best * 1.05]] <- "Recommended"
  } else rank$Assessment[eligible] <- "Limited evidence"
  rank <- dplyr::relocate(rank, Assessment, .after = Model)
  list(rows = rows, ranking = rank)
}

review_ui <- function(ns) {
  div(class = "em-card em-review",
      h3(class = "em-card-title", "Model comparison and validation"),
      p("Compare the selected models on earlier years, or vary the start of the baseline. Event counts are never used to choose a model."),
      uiOutput(ns("review_group")),
      selectInput(ns("horizon"), "Validation horizon", c("One year" = 1, "Two years" = 2, "Three years" = 3)),
      div(class = "em-review-actions",
          actionButton(ns("validate"), "Run historical validation", icon = icon("calendar-check"), class = "btn-primary"),
          actionButton(ns("sensitivity"), "Compare baseline windows", class = "btn-default")),
      uiOutput(ns("review_message")),
      DT::DTOutput(ns("ranking")),
      DT::DTOutput(ns("review_details")))
}

review_server <- function(input, output, session, rv, fitted_data, fitted_keys) {
  result <- reactiveVal(NULL)
  groups <- reactive(series_groups(req(fitted_data())))
  output$review_group <- renderUI({
    sets <- groups()
    labels <- vapply(sets, function(g) paste(g$AREA[1], g$SEX[1], g$AGE_GROUP[1], sep = " · "), character(1))
    selectInput(session$ns("review_id"), em_label("Series to evaluate"), stats::setNames(seq_along(sets), labels))
  })
  observeEvent(list(input$review_id, input$horizon, fitted_data(), rv$overall_summary), {
    result(NULL)
    rv$review <- NULL
  }, priority = 10)
  run <- function(sensitivity) {
    result(NULL)
    rv$review <- NULL
    g <- groups()[[as.integer(req(input$review_id))]]
    keys <- req(fitted_keys())
    res <- tryCatch(withProgress(message = em_tr("Evaluating baselines"), value = 0, {
      review_baseline(g, keys, as.integer(input$horizon), sensitivity,
        function(label, step) incProgress(step, detail = em_tr(label)))
    }), error = identity)
    if (!inherits(res, "error")) {
      res$series <- paste(g$AREA[1], g$SEX[1], g$AGE_GROUP[1], sep = " · ")
      res$sensitivity <- sensitivity
      rv$review <- res
    }
    result(res)
  }
  observeEvent(input$validate, run(FALSE))
  observeEvent(input$sensitivity, run(TRUE))
  output$review_message <- renderUI({
    r <- req(result())
    if (inherits(r, "error")) return(div(class = "alert alert-warning", em_tr(conditionMessage(r))))
    div(class = "em-banner-info",
        strong(r$series), tags$br(),
        if (!is.null(r$ranking)) {
          good <- r$ranking$Model[r$ranking$Assessment == "Recommended"]
          p(strong(if (length(good)) paste(em_tr("Recommended"), paste(em_tr(good), collapse = " · "), sep = " — ") else em_tr("No recommendation. Check the number of tests and interval coverage.")))
        },
        if (r$sensitivity) em_tr("The event stays fixed. Each comparison removes one more early baseline year.") else
          em_tr("Up to three rolling tests use at least three prior years. Rank by mean absolute cumulative error. The screening rule requires two complete tests and two models with at least 80% coverage. Models within 5% of the lowest eligible error are highlighted. Check bias and width."),
        if (!r$sensitivity) p(em_tr("Positive bias and total error mean overprediction. Lag1 measures first-order forecast error correlation.")),
        if (r$sensitivity && any(r$rows$Excess > 0, na.rm = TRUE) && any(r$rows$Excess < 0, na.rm = TRUE))
          strong(em_tr("The sign of excess deaths changes across scenarios.")))
  })
  display <- function(df) {
    if (is.null(df)) return(NULL)
    for (col in intersect(names(df), c("Model","Assessment","Notes","Fit"))) df[[col]] <- vapply(df[[col]], em_tr, character(1))
    for (col in names(df)[vapply(df, is.numeric, logical(1))]) df[[col]] <- round(df[[col]], 3)
    names(df) <- vapply(gsub("_", " ", names(df)), em_tr, character(1))
    DT::datatable(df, rownames = FALSE, options = list(scrollX = TRUE, pageLength = 8L, dom = "tip", order = list()))
  }
  output$ranking <- DT::renderDT({ r <- req(result()); if (!inherits(r, "error")) display(r$ranking) })
  output$review_details <- DT::renderDT({ r <- req(result()); if (!inherits(r, "error")) display(r$rows) })
}
