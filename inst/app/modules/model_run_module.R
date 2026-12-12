# Model Studio Module (WHO WPRO Modern UI — Preserving All Backend Contracts)
if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")
library(shiny)
library(dplyr)
library(DT)
library(mgcv)
library(openxlsx)
library(reshape2)
library(readxl)
library(stringr)
library(shinyjs)
library(shinyalert)

source_module("modules/common_functions.R")
source_module("modules/ACM_hist_new.R")
source_module("modules/ACM_nb.R")
source_module("modules/ACM_quasipoisson.R")
source_module("modules/ACM_zip.R")
source_module("modules/ACM_arima.R")
source_module("modules/ACM_his_tr.R")
source_module("modules/ACM_gam.R")
source_module("modules/ACM_karlinsky.R")
source_module("modules/cause_analysis.R")
source_module("modules/model_diagnostics.R")
source_module("modules/age_aggregation.R")
source_module("modules/age_controls.R")
source_module("modules/model_review.R")

model_run_module_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    tags$head(
      tags$script(HTML(sprintf(
        "
        $(document).on('click', '#%s', function() {
          $('#%s').show();
        });
        ",
        ns("run"),
        ns("progress-area")
      ))),
      tags$style(HTML("
        .progress-container { margin-top: 14px; margin-bottom: 6px; }
        #progress-message { margin-top: 6px; font-weight: 600; font-size: 13px; color: #00205C; }
      "))
    ),
    conditionalPanel(
      condition = "!output.has_data",
      ns = ns,
      div(
        class = "em-empty-state",
        div(class = "em-empty-icon", icon("database")),
        h3("Data is not ready. Please process data first..."),
        p("Load and merge a mortality dataset on the Data tab before fitting statistical baselines."),
        actionButton(ns("goto_data_tab"), "Go to Data tab", class = "btn-primary")
      )
    ),
    conditionalPanel(
      condition = "output.has_data",
      ns = ns,
      fluidRow(
        # Left Column: Subgroup Stratification (4 cols)
        column(
          width = 4,
          div(
            class = "em-card",
            div(
              class = "em-card-header",
              div(
                h3(class = "em-card-title", icon("filter"), "Data Filtering"),
                p(class = "em-card-subtitle", "Choose sex and age strata to include in model fitting.")
              )
            ),
            div(
              class = "em-card-subtle",
              style = "margin-bottom: 16px;",
              strong(style = "display:block; color:#00205C;", textOutput(ns("selection_description"))),
              tags$small(style = "color:#64748B;", textOutput(ns("source_description")))
            ),
            div(
              style = "margin-bottom: 16px;",
              div(
                style = "display: flex; align-items: center; justify-content: space-between; margin-bottom: 6px;",
                tags$label(class = "control-label", style = "margin:0;", "Sex:"),
                div(
                  style = "display: flex; gap: 6px;",
                  actionButton(ns("select_all_sex"), "Select All", class = "btn-default btn-xs"),
                  actionButton(ns("clear_all_sex"), "Clear All", class = "btn-default btn-xs")
                )
              ),
              div(class = "em-filter-box", uiOutput(ns("sex_selector")))
            ),
            selectInput(ns("age_mode"), "Age analysis", choices = c(
              "Fit age groups separately" = "separate", "Combine age groups" = "custom",
              "Use reported all ages" = "reported")),
            conditionalPanel("input.age_mode === 'separate'", ns = ns,
              div(
                style = "display: flex; align-items: center; justify-content: space-between; margin-bottom: 6px;",
                tags$label(class = "control-label", style = "margin:0;", "Age Group:"),
                div(
                  style = "display: flex; gap: 6px;",
                  actionButton(ns("select_all_age"), "Select All", class = "btn-default btn-xs"),
                  actionButton(ns("clear_all_age"), "Clear All", class = "btn-default btn-xs")
                )
              ),
              div(class = "em-filter-box", uiOutput(ns("age_group_selector")))
            ),
            uiOutput(ns("age_controls")),
            uiOutput(ns("age_coverage"))
          )
        ),

        # Right Column: Selectable Model Studio + In-Page Summary (8 cols)
        column(
          width = 8,
          div(
            class = "em-card",
            div(
              class = "em-card-header",
              div(
                h3(class = "em-card-title", icon("cogs"), "Model Selection"),
                p(class = "em-card-subtitle", "Select one or more counterfactual baseline models to compare excess mortality estimates.")
              ),
              div(
                style = "display: flex; gap: 8px; flex-wrap: wrap;",
                actionButton(ns("select_recommended"), "Select default models", class = "btn-default btn-xs"),
                actionButton(ns("select_all"), "Select All", class = "btn-default btn-xs"),
                actionButton(ns("clear_all"), "Clear All", class = "btn-default btn-xs")
              )
            ),
            uiOutput(ns("cause_model_banner")),
            uiOutput(ns("readiness")),
            h4("Recommended models"),
            div(
              class = "em-model-grid",
              div(
                class = "em-model-card",
                checkboxInput(ns("model_hist"), "Historical Average"),
                tags$span(class = "em-model-desc", "Simple method using average deaths from baseline period to predict expected deaths.")
              ),
              div(
                class = "em-model-card",
                checkboxInput(ns("model_nb"), "Negative Binomial Regression"),
                tags$span(class = "em-model-desc", "Regression model for count data with overdispersion, handles variance greater than mean.")
              ),
              div(
                class = "em-model-card",
                checkboxInput(ns("model_gam"), "GAM Spline Model"),
                tags$span(class = "em-model-desc", "Negative binomial model with a smooth long-term trend and smooth seasonality.")
              ),
              div(
                class = "em-model-card",
                checkboxInput(ns("model_karlinsky"), "Karlinsky-Kobak Model"),
                tags$span(class = "em-model-desc", "Linear model with a year trend and fixed effects for the time of year.")
              )
            ),
            tags$details(class = "em-advanced", tags$summary("Advanced models"),
              div(class = "em-model-grid",
              div(
                class = "em-model-card",
                span(class = "em-model-tag", "Linear Trend"),
                checkboxInput(ns("model_his_tr"), "Historical Average and Trend Model"),
                tags$span(class = "em-model-desc", "Uses historical average and incorporates a time trend component.")
              ),
              div(
                class = "em-model-card",
                span(class = "em-model-tag", "Overdispersed GLM"),
                checkboxInput(ns("model_quasipoisson"), "Quasi-Poisson Model"),
                tags$span(class = "em-model-desc", "Similar to Poisson regression but with an estimated dispersion parameter for overdispersed count data.")
              ),
              div(
                class = "em-model-card",
                span(class = "em-model-tag", "Time Series"),
                checkboxInput(ns("model_arima"), "ARIMA/SARIMA Model"),
                tags$span(class = "em-model-desc", "Time series model capturing temporal dependencies and seasonal patterns in mortality data.")
              ),
              div(
                class = "em-model-card",
                span(class = "em-model-tag", "Sparse / Excess Zeros"),
                checkboxInput(ns("model_zip"), "Zero Inflated Poisson Model"),
                tags$span(class = "em-model-desc", "Two-component model for count data with excess zeros, combining logistic and Poisson regression.")
              )
              )

            ),
            actionButton(ns("run"), "Run Model", icon = icon("bolt"), class = "btn-primary btn-block", style = "padding: 11px 18px; font-size: 15px;"),
            hidden(
              div(
                id = ns("progress-area"),
                class = "progress-container",
                div(
                  class = "progress",
                  div(
                    id = ns("progress-bar"),
                    class = "progress-bar progress-bar-striped active",
                    role = "progressbar",
                    style = "width: 0%",
                    `aria-valuenow` = "0",
                    `aria-valuemin` = "0",
                    `aria-valuemax` = "100"
                  )
                ),
                div(
                  id = ns("progress-message"),
                  class = "text-center",
                  textOutput(ns("progress_text"))
                )
              )
            )
          ),

          # Persistent In-Page Model Execution Summary Card
          uiOutput(ns("inline_run_summary")),
          conditionalPanel("output.fitted_ready", ns = ns, review_ui(ns)),
          model_diagnostics_ui(ns("diagnostics"))
        )
      )
    )
  )
}

model_run_module_server <- function(id, rv) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      last_run_log <- reactiveVal(NULL)
      fitted_data <- reactiveVal(NULL)
      fitted_keys <- reactiveVal(NULL)
      output$fitted_ready <- reactive(!is.null(fitted_data()) && !is.null(rv$overall_summary))
      outputOptions(output, "fitted_ready", suspendWhenHidden = FALSE)
      review_server(input, output, session, rv, fitted_data, fitted_keys)
      model_diagnostics_server("diagnostics", rv)
      all_cause_controls <- c("model_his_tr", "model_quasipoisson", "model_zip", "model_arima", "model_gam", "model_karlinsky")

      output$has_data <- reactive({
        !is.null(rv$merged_data)
      })
      outputOptions(output, "has_data", suspendWhenHidden = FALSE)

      observe({
        updateCheckboxInput(session, "model_hist", value = TRUE)
        updateCheckboxInput(session, "model_nb", value = TRUE)
        for (control in all_cause_controls) updateCheckboxInput(session, control, value = FALSE)
      })

      observeEvent(input$select_recommended, {
        updateCheckboxInput(session, "model_hist", value = TRUE)
        updateCheckboxInput(session, "model_nb", value = TRUE)
        for (control in all_cause_controls) updateCheckboxInput(session, control, value = FALSE)
      })

      observeEvent(input$select_all, {
        cause_mode <- is_cause_series(rv_data())
        updateCheckboxInput(session, "model_hist", value = TRUE)
        updateCheckboxInput(session, "model_nb", value = TRUE)
        if (!cause_mode) {
          for (control in all_cause_controls) updateCheckboxInput(session, control, value = TRUE)
        }
      })

      observeEvent(input$clear_all, {
        updateCheckboxInput(session, "model_hist", value = FALSE)
        updateCheckboxInput(session, "model_nb", value = FALSE)
        for (control in all_cause_controls) updateCheckboxInput(session, control, value = FALSE)
      })


      rv_data <- reactive({
        req(rv$merged_data_ext)
        return(rv$merged_data_ext)
      })

      output$selection_description <- renderText({
        req(rv$data_description)
        em_context(rv)
      })

      output$source_description <- renderText(rv$source_note)

      output$cause_model_banner <- renderUI({
        if (is_cause_series(rv_data())) {
          div(
            class = "em-banner-info",
            icon("info-circle"), " ",
            em_tr("Monthly cause analysis supports Historical Average and Negative Binomial. Use at least two complete baseline years; three to five years are preferable.")
          )
        }
      })

      observeEvent(rv_data(), {
        last_run_log(NULL)
        cause_mode <- is_cause_series(rv_data())
        for (control in all_cause_controls) {
          if (cause_mode) {
            updateCheckboxInput(session, control, value = FALSE)
            shinyjs::disable(control)
          } else {
            shinyjs::enable(control)
          }
        }
        if (cause_mode) {
          updateCheckboxInput(session, "model_hist", value = TRUE)
          updateCheckboxInput(session, "model_nb", value = TRUE)
        }
      })

      unique_sex <- reactive({
        req(rv_data())
        unique(rv_data()$SEX)
      })

      unique_age_group <- reactive({
        req(rv_data())
        unique(rv_data()$AGE_GROUP)
      })

      output$sex_selector <- renderUI({
        req(unique_sex())
        choices <- unique_sex()
        selected <- if (any(tolower(choices) == "total")) choices[tolower(choices) == "total"][1] else choices
        em_check_filter(session$ns("sex"), NULL, choices = choices, selected = selected)
      })

      output$age_group_selector <- renderUI({
        req(unique_age_group())
        choices <- unique_age_group()
        selected <- if (any(grepl("^(Total|All ages)", choices))) grep("^(Total|All ages)", choices, value = TRUE)[1] else choices
        em_check_filter(session$ns("age_group"), NULL, choices = choices, selected = selected)
      })

      observeEvent(input$select_all_sex, {
        req(unique_sex())
        updateCheckboxGroupInput(session, "sex", selected = unique_sex())
      })

      observeEvent(input$clear_all_sex, {
        updateCheckboxGroupInput(session, "sex", selected = character(0))
      })

      observeEvent(input$select_all_age, {
        req(unique_age_group())
        updateCheckboxGroupInput(session, "age_group", selected = unique_age_group())
      })

      observeEvent(input$clear_all_age, {
        updateCheckboxGroupInput(session, "age_group", selected = character(0))
      })

      age <- age_controls_server(input, output, session, rv_data)
      filtered_data <- reactive({
        if (age$combined()) return(age$result())
        req(rv_data(), input$sex, input$age_group)
        rv_data() %>%
          filter(
            SEX %in% input$sex,
            AGE_GROUP %in% input$age_group
          )
      })

      output$readiness <- renderUI({
        src <- filtered_data()
        if (inherits(src, "error")) return(div(class = "alert alert-danger", age_error_text(src)))
        tryCatch({
          rows <- analysis_rows(src)
          checks <- lapply(series_groups(rows), function(g) {
            b <- history_check(g)
            if (is_cause_series(g)) validate_cause_baseline(g)
            c(nrow(b), length(validation_windows(g)), if (min(b$NO_DEATHS) < 10) 1 else 0)
          })
          m <- do.call(rbind, checks)
          div(class = "em-banner-info",
            strong(em_label("Data readiness")), tags$br(),
            em_label("Baseline period"), " · ", window_label(rows[rows$event_index == "0", ]), tags$br(),
            em_label("Event period"), " · ", window_label(rows[rows$event_index != "0", ]), tags$br(),
            if (anyNA(rows$NO_DEATHS)) em_label("Trailing blank periods are forecast only and excluded from totals.") else sprintf(em_tr("%d series. At least %d baseline periods per series. No missing counts in selected rows."), nrow(m), min(m[,1])),
            tags$br(), if (min(m[,2]) == 0) em_label("Insufficient historical data for model validation.") else
              sprintf(em_tr("Annual validation windows available per series (minimum) — %d"), min(m[,2])),
            if (!"POPULATION" %in% names(rows) || anyNA(rows$POPULATION)) p(em_label("Complete population denominators are unavailable. Estimates use death counts.")),
            if (any(m[,3] > 0)) p(em_label("Small counts. Relative changes can be unstable.")),
            if (any(grepl("Example holdout", rows$event_name, fixed = TRUE))) p(strong(em_label("Demonstration only. The last year is a sample event. Confirm the dates before interpreting results."))))
        }, error = function(e) div(class = "alert alert-warning", em_tr(conditionMessage(e))))
      })
      progress_value <- reactiveVal(0)
      progress_message <- reactiveVal("")

      output$progress_text <- renderText({
        em_tr(progress_message())
      })

      updateProgress <- function(value, message) {
        progress_value(value)
        progress_message(message)
        shinyjs::runjs(sprintf(
          "$('#%s').css('width', '%s%%').attr('aria-valuenow', %s);",
          session$ns("progress-bar"), value, value
        ))
      }

      model_result_keys <- list(
        "ARIMA/SARIMA Model" = "arima",
        "Historical Average" = "hist",
        "Historical Average and Trend Model" = "his_tr",
        "Negative Binomial Regression" = "nb",
        "Quasi-Poisson Model" = "quasipoisson",
        "Zero Inflated Poisson Model" = "zip",
        "GAM Spline Model" = "gam",
        "Karlinsky-Kobak Model" = "karlinsky"
      )

      get_selected_models <- reactive({
        selected_models <- c()
        if (isTRUE(input$model_arima)) selected_models <- c(selected_models, "ARIMA/SARIMA Model")
        if (isTRUE(input$model_hist)) selected_models <- c(selected_models, "Historical Average")
        if (isTRUE(input$model_his_tr)) selected_models <- c(selected_models, "Historical Average and Trend Model")
        if (isTRUE(input$model_nb)) selected_models <- c(selected_models, "Negative Binomial Regression")
        if (isTRUE(input$model_quasipoisson)) selected_models <- c(selected_models, "Quasi-Poisson Model")
        if (isTRUE(input$model_zip)) selected_models <- c(selected_models, "Zero Inflated Poisson Model")
        if (isTRUE(input$model_gam)) selected_models <- c(selected_models, "GAM Spline Model")
        if (isTRUE(input$model_karlinsky)) selected_models <- c(selected_models, "Karlinsky-Kobak Model")
        if (is_cause_series(rv_data())) selected_models <- intersect(selected_models, c("Historical Average", "Negative Binomial Regression"))
        return(selected_models)
      })

      observeEvent(list(rv$merged_data_ext, input$sex, input$age_group, input$age_mode, input$age_parts, input$reported_age, get_selected_models()), {
        clear_mortality_results(rv)
        last_run_log(NULL)
        fitted_data(NULL)
        fitted_keys(NULL)
        rv$review <- NULL
      }, priority = 100, ignoreInit = TRUE)
      model_results <- eventReactive(input$run, {
        selected_models <- get_selected_models()
        message("Selected models: ", paste(selected_models, collapse = ", "))
        shinyjs::show(id = "progress-area")
        shinyjs::disable("run")
        updateProgress(10, "Preparing data...")
        on.exit({ shinyjs::enable("run"); shinyjs::hide("progress-area") }, add = TRUE)
        data <- filtered_data()
        if (inherits(data, "error")) {
          last_run_log(NULL)
          clear_mortality_results(rv)
          showNotification(age_error_text(data), type = "error", duration = 15)
          return(NULL)
        }
        req(data)
        if (any(rv$merged_data_ext$SERIES_USE %in% "Reference only")) {
          last_run_log(NULL)
          clear_mortality_results(rv)
          showNotification(em_tr("This reference series has only one year. A seasonal baseline requires more history."),
                           type = "warning", duration = 15)
          return(NULL)
        }
        if (is_cause_series(data)) {
          validation_error <- tryCatch({
            data <- analysis_rows(data)
            for (group in dplyr::group_split(dplyr::group_by(data, AREA, SEX, AGE_GROUP))) validate_cause_baseline(group)
            NULL
          }, error = function(e) conditionMessage(e))
          if (!is.null(validation_error)) {
            showNotification(em_tr(validation_error), type = "error", duration = 15)
            clear_mortality_results(rv)
            return(NULL)
          }
        }
        if (!length(selected_models)) {
          showNotification(em_tr("Select at least one model."), type = "error")
          return(NULL)
        }

        if (nrow(data) == 0) {
          shinyjs::html("progress-message", em_tr("Error: No data available after filtering"))
          return(NULL)
        }

        fitted_data(NULL)
        fitted_keys(NULL)
        rv$review <- NULL
        clear_mortality_results(rv)
        results <- list()
        status <- list()
        keys <- unlist(model_result_keys[selected_models], use.names = TRUE)
        order_keys <- c("hist", "his_tr", "nb", "quasipoisson", "zip", "arima", "gam", "karlinsky")
        for (key in intersect(order_keys, keys)) {
          method <- names(keys)[keys == key][1]
          updateProgress(10 + floor(80 * length(status) / length(keys)), em_tr(method))
          fit <- tryCatch(fit_checked(data, key), error = identity)
          ok <- !inherits(fit, "error")
          note <- if (ok) attr(fit, "notes") else conditionMessage(fit)
          if (ok) results[[key]] <- fit
          status[[method]] <- data.frame(Model = method, Succeeded = ok,
            Status = if (!ok) "Failed" else if (length(note)) "Completed with warnings" else "Successful",
            Error = paste(vapply(note, em_tr, character(1)), collapse = " "))
        }
        status_df <- dplyr::bind_rows(status)
        last_run_log(status_df)
        rv$fit_status <- status_df
        if (!length(results)) {
          showNotification(em_tr("No valid results. Check the model status below."), type = "error")
          return(NULL)
        }
        labels <- selected_models[selected_models %in% status_df$Model[status_df$Succeeded]]
        rv$model_aic <- summarize_count_aic(results[unname(keys[labels])], labels)
        if (age$combined()) {
          rv$model_aic$AGE_GROUP <- unique(data$AGE_GROUP)
          rv$model_aic$SEX <- paste(unique(data$SEX), collapse = ", ")
        }
        stack <- function(field = NULL) {
          dplyr::bind_rows(lapply(labels, function(label) {
            z <- results[[keys[[label]]]]
            if (!is.null(field)) z <- attr(z, field)
            if (is.null(field) && age$combined()) z <- age_prediction_metrics(z, analysis_rows(data), is_cause_series(data))
            for (a in c("summary_by_event", "overall_summary", "count_aic", "notes")) attr(z, a) <- NULL
            z$Model <- label
            z
          }))
        }
        rv$total_prediction <- stack()
        rv$summary_by_event <- stack("summary_by_event")
        rv$overall_summary <- stack("overall_summary")
        fitted_data(analysis_rows(data))
        fitted_keys(keys)
        showNotification(sprintf(em_tr("%d of %d models completed"), length(results), length(keys)),
          type = if (all(status_df$Status == "Successful")) "message" else "warning")
        updateProgress(100, "All calculations completed!")
        return(results)
      })

      # Persistent In-Page Execution & Headline Comparison Card
      output$inline_run_summary <- renderUI({
        log_df <- last_run_log()
        has_ov <- !is.null(rv$overall_summary) && nrow(rv$overall_summary) > 0
        if (is.null(log_df) && !has_ov) return(NULL)

        headline <- NULL
        ov_preview <- NULL
        if (has_ov) {
          ov <- rv$overall_summary
          if (any(tolower(ov$SEX) == "total")) ov <- ov[tolower(ov$SEX) == "total", , drop = FALSE]
          if ("AGE_GROUP" %in% names(ov) && "Total" %in% ov$AGE_GROUP) ov <- ov[ov$AGE_GROUP == "Total", , drop = FALSE]

          lead <- ov[if ("Negative Binomial Regression" %in% ov$Model) match("Negative Binomial Regression", ov$Model) else 1L, ]
          headline <- if (!anyDuplicated(ov$Model)) tagList(
            strong(paste(em_tr(lead$Model), lead$SEX, lead$AGE_GROUP, lead$AREA, sep = " · ")),
            div(class = "em-stats", lapply(c("TOTAL_DEATHS","TOTAL_EXPECTED","TOTAL_EXCESS","P_SCORE"), function(k) {
              value <- lead[[k]]
              tagList(div(strong(if (!is.finite(value)) "—" else if (k == "P_SCORE") sprintf("%.2f%%", value) else format(round(value), big.mark = ",")),
                span(em_tr(switch(k, TOTAL_DEATHS = "Recorded deaths", TOTAL_EXPECTED = "Expected deaths", TOTAL_EXCESS = "Excess deaths", "P-score (%)")))))
            })))
          rows_ui <- lapply(seq_len(nrow(ov)), function(i) {
            r <- ov[i, ]
            obs_txt <- if ("TOTAL_DEATHS" %in% names(r)) format(round(r$TOTAL_DEATHS, 1), big.mark = ",") else "—"
            exp_txt <- if ("TOTAL_EXPECTED" %in% names(r)) format(round(r$TOTAL_EXPECTED, 1), big.mark = ",") else "—"
            exc_val <- if ("TOTAL_EXCESS" %in% names(r)) r$TOTAL_EXCESS else NA_real_
            exc_txt <- if (!is.na(exc_val)) {
              ci_str <- if (all(c("EXCESS_LOWER", "EXCESS_UPPER") %in% names(r)) && !is.na(r$EXCESS_LOWER)) {
                sprintf(" (%s, %s)", format(round(r$EXCESS_LOWER, 1), big.mark = ","), format(round(r$EXCESS_UPPER, 1), big.mark = ","))
              } else ""
              paste0(ifelse(exc_val > 0, "+", ""), format(round(exc_val, 1), big.mark = ","), ci_str)
            } else "—"
            ps_txt <- if ("P_SCORE" %in% names(r) && !is.na(r$P_SCORE)) {
              paste0(ifelse(r$P_SCORE > 0, "+", ""), sprintf("%.2f%%", r$P_SCORE))
            } else "—"

            tags$tr(
              tags$td(strong(em_tr(as.character(r$Model))), tags$br(), paste(r$AREA, r$SEX, r$AGE_GROUP, sep = " · ")),
              tags$td(class = "em-tabular", obs_txt),
              tags$td(class = "em-tabular", exp_txt),
              tags$td(class = "em-tabular", style = if (!is.na(exc_val) && exc_val > 0) "color:#DC2626; font-weight:650;" else "color:#059669; font-weight:650;", exc_txt),
              tags$td(class = "em-tabular", ps_txt)
            )
          })

          ov_preview <- tags$div(
            style = "overflow-x: auto; margin-top: 12px;",
            tags$table(
              class = "table table-hover",
              style = "margin-bottom: 14px; font-size: 13px;",
              tags$thead(
                tags$tr(
                  tags$th(em_tr("Model")),
                  tags$th(em_tr("Recorded deaths")),
                  tags$th(em_tr("Expected deaths")),
                  tags$th(em_tr("Excess deaths (95% prediction interval)")),
                  tags$th(em_tr("P-score (%)"))
                )
              ),
              tags$tbody(rows_ui)
            )
          )
        }

        status_badges <- if (!is.null(log_df)) {
          div(
            style = "display: flex; gap: 8px; flex-wrap: wrap; margin-bottom: 10px;",
            lapply(seq_len(nrow(log_df)), function(i) {
              ok <- log_df$Succeeded[i]
              err <- log_df$Error[i]
              span(
                class = paste("em-chip", if (!ok) "em-chip-excess" else if (nzchar(err)) "em-chip-pending" else "em-chip-success"),
                title = if (!ok && nzchar(err)) err else NULL,
                icon(if (!ok) "times" else if (nzchar(err)) "triangle-exclamation" else "check"),
                em_tr(log_df$Model[i]),
                paste(" · ", em_tr(log_df$Status[i])), if (nzchar(err)) paste(" — ", err)
              )
            })
          )
        }

        div(
          class = "em-card",
          div(
            class = "em-card-header",
            div(
              h3(class = "em-card-title", icon("check-double"), em_label("Model Execution Results")),
              p(class = "em-card-subtitle", em_label("Headline cumulative estimates across all defined event periods (Total stratum where available)."))
            ),
            if (has_ov) {
              div(
                style = "display: flex; gap: 8px;",
                actionButton(ns("goto_plots_after_run"), em_label("Explore Plots ->"), class = "btn-primary btn-sm"),
                actionButton(ns("goto_tables_after_run"), em_label("View Tables"), class = "btn-default btn-sm")
              )
            }
          ),
          status_badges,
          if (has_ov) headline,
          ov_preview
        )
      })

      observeEvent(input$goto_data_tab, {
        session$sendCustomMessage("navigateTab", "Data")
      })
      observeEvent(input$goto_plots_after_run, {
        session$sendCustomMessage("navigateTab", "tab6")
      })
      observeEvent(input$goto_tables_after_run, {
        session$sendCustomMessage("navigateTab", "tab4")
      })

      return(list(
        model_results = model_results
      ))
    }
  )
}
