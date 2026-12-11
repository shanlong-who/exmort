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
        selected <- if ("Total" %in% choices) "Total" else choices
        em_check_filter(session$ns("sex"), NULL, choices = choices, selected = selected)
      })

      output$age_group_selector <- renderUI({
        req(unique_age_group())
        choices <- unique_age_group()
        selected <- if ("Total" %in% choices) "Total" else choices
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

        results <- list()
        errors_map <- list()
        num_selected_models <- length(selected_models)
        progress_increment <- if (num_selected_models > 0) 80 / num_selected_models else 0
        current_progress <- 10

        # 1. Historical Average
        if ("Historical Average" %in% selected_models) {
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Running Historical Average model...")
          results$hist <- tryCatch({
            result <- if (is_cause_series(data)) run_cause_model(data, "hist") else fcn_hist(data)
            if (is.null(result) || !is.data.frame(result)) dplyr::tibble() else dplyr::as_tibble(result)
          }, error = function(e) {
            errors_map[["Historical Average"]] <<- conditionMessage(e)
            dplyr::tibble()
          })
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Historical Average model completed")
        }

        # 2. Historical Average and Trend Model
        if ("Historical Average and Trend Model" %in% selected_models) {
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Running Historical Average and Trend Model...")
          results$his_tr <- tryCatch({
            result <- fcn_his_tr(data)
            if (is.null(result) || !is.data.frame(result)) dplyr::tibble() else dplyr::as_tibble(result)
          }, error = function(e) {
            errors_map[["Historical Average and Trend Model"]] <<- conditionMessage(e)
            dplyr::tibble()
          })
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Historical Average and Trend Model completed")
        }

        # 3. Negative Binomial Regression
        if ("Negative Binomial Regression" %in% selected_models) {
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Running Negative Binomial Regression model...")
          results$nb <- tryCatch({
            model_result <- if (is_cause_series(data)) run_cause_model(data, "nb") else fcn_nb(data)
            if (is.null(model_result) || !is.data.frame(model_result)) dplyr::tibble() else dplyr::as_tibble(model_result)
          }, error = function(e) {
            errors_map[["Negative Binomial Regression"]] <<- conditionMessage(e)
            dplyr::tibble()
          })
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Negative Binomial Regression model completed")
        }

        # 4. Quasi-Poisson Model
        if ("Quasi-Poisson Model" %in% selected_models) {
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Running Quasi-Poisson Model...")
          results$quasipoisson <- tryCatch({
            result <- fcn_quasipoisson(data)
            if (is.null(result) || !is.data.frame(result)) dplyr::tibble() else dplyr::as_tibble(result)
          }, error = function(e) {
            errors_map[["Quasi-Poisson Model"]] <<- conditionMessage(e)
            dplyr::tibble()
          })
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Quasi-Poisson Model completed")
        }

        # 5. Zero Inflated Poisson Model
        if ("Zero Inflated Poisson Model" %in% selected_models) {
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Running Zero Inflated Poisson Model...")
          results$zip <- tryCatch({
            result <- fcn_zip(data)
            if (is.null(result) || !is.data.frame(result)) dplyr::tibble() else dplyr::as_tibble(result)
          }, error = function(e) {
            errors_map[["Zero Inflated Poisson Model"]] <<- conditionMessage(e)
            dplyr::tibble()
          })
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Zero Inflated Poisson Model completed")
        }

        # 6. ARIMA/SARIMA Model
        if ("ARIMA/SARIMA Model" %in% selected_models) {
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "Running ARIMA/SARIMA Model...")
          results$arima <- tryCatch({
            arima_result <- fcn_arima(data)
            if (is.null(arima_result) || !is.data.frame(arima_result)) dplyr::tibble() else dplyr::as_tibble(arima_result)
          }, error = function(e) {
            errors_map[["ARIMA/SARIMA Model"]] <<- conditionMessage(e)
            dplyr::tibble()
          })
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), "ARIMA/SARIMA Model completed")
        }

        reference_models <- list("GAM Spline Model" = fcn_gam, "Karlinsky-Kobak Model" = fcn_karlinsky)
        for (method in intersect(selected_models, names(reference_models))) {
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), method)
          results[[model_result_keys[[method]]]] <- tryCatch({
            result <- reference_models[[method]](data)
            if (is.data.frame(result)) dplyr::as_tibble(result) else dplyr::tibble()
          }, error = function(e) {
            errors_map[[method]] <<- conditionMessage(e)
            dplyr::tibble()
          })
          current_progress <- current_progress + progress_increment / 2
          updateProgress(floor(current_progress), method)
        }

        updateProgress(95, "Processing results...")

        status_df <- data.frame(
          Model = selected_models,
          Succeeded = vapply(selected_models, function(m) {
            rk <- model_result_keys[[m]]
            res <- results[[rk]]
            if (is.data.frame(res)) nrow(res) > 0L else is.data.frame(res$predictions) && nrow(res$predictions) > 0L
          }, logical(1)),
          Error = vapply(selected_models, function(m) {
            rk <- model_result_keys[[m]]
            res <- results[[rk]]
            err_attr <- if (!is.null(res)) attr(res, "error_message") else NULL
            err_val <- errors_map[[m]] %||% err_attr %||% ""
            as.character(err_val)
          }, character(1)),
          stringsAsFactors = FALSE
        )
        last_run_log(status_df)
        successful <- status_df$Model[status_df$Succeeded]
        rv$model_aic <- if (length(successful)) {
          keys <- unlist(model_result_keys[successful], use.names = FALSE)
          summarize_count_aic(results[keys], successful)
        } else NULL

        if (age$combined() && !is.null(rv$model_aic)) {
          rv$model_aic$AGE_GROUP <- unique(data$AGE_GROUP)
          rv$model_aic$SEX <- paste(unique(data$SEX), collapse = ", ")
        }
        successful_models_exist <- any(status_df$Succeeded)

        if (successful_models_exist) {
          success_count <- sum(status_df$Succeeded)
          total_count <- nrow(status_df)

          showNotification(
            sprintf(em_tr("%d of %d models completed successfully"), success_count, total_count),
            type = if (success_count == total_count) "message" else "warning",
            duration = 5
          )

          combined_results <- NULL
          for (method in selected_models) {
            result_key <- model_result_keys[[method]]
            if (!is.null(result_key) && !is.null(results[[result_key]])) {
              current_model_output <- results[[result_key]]
              if (is.data.frame(current_model_output) && nrow(current_model_output) > 0) {
                current_results_df <- dplyr::mutate(current_model_output, Model = method)
                combined_results <- dplyr::bind_rows(combined_results, current_results_df)
              } else if (is.list(current_model_output) && !is.null(current_model_output$predictions) &&
                         is.data.frame(current_model_output$predictions) && nrow(current_model_output$predictions) > 0) {
                current_results_df <- dplyr::mutate(current_model_output$predictions, Model = method)
                combined_results <- dplyr::bind_rows(combined_results, current_results_df)
              }
            }
          }

          if (!is.null(combined_results) && nrow(combined_results) > 0) {
            possible_integer_cols <- c(
              "NO_DEATHS", "EXP_DEATHS", "ESTIMATE", "LOWER_LIMIT", "UPPER_LIMIT", "EXCESS_DEATHS",
              "TOTAL_EXPECTED", "TOTAL_EXCESS", "TOTAL_SE", "EXCESS_LOWER", "EXCESS_UPPER"
            )
            existing_integer_cols <- intersect(names(combined_results), possible_integer_cols)

            combined_results <- combined_results %>%
              mutate(across(all_of(existing_integer_cols), as.numeric))

            if (age$combined()) {
              combined_results <- age_prediction_metrics(combined_results, data, is_cause_series(data))
            } else if ("P_SCORE" %in% names(combined_results) && !is_cause_series(data)) {
              combined_results <- combined_results %>% mutate(P_SCORE = round(as.numeric(P_SCORE), 2))
              if ("P_LOWER" %in% names(combined_results)) combined_results <- combined_results %>% mutate(P_LOWER = round(as.numeric(P_LOWER), 2))
              if ("P_UPPER" %in% names(combined_results)) combined_results <- combined_results %>% mutate(P_UPPER = round(as.numeric(P_UPPER), 2))
            } else if (!"P_SCORE" %in% names(combined_results) && all(c("EXCESS_DEATHS", "EXP_DEATHS") %in% names(combined_results))) {
              combined_results <- combined_results %>%
                mutate(P_SCORE = ifelse(EXP_DEATHS > 0, round(100 * EXCESS_DEATHS / EXP_DEATHS, 2), NA_real_))
              if (all(c("LOWER_LIMIT", "UPPER_LIMIT", "NO_DEATHS") %in% names(combined_results))) {
                combined_results <- combined_results %>%
                  mutate(
                    P_LOWER = round(100 * (LOWER_LIMIT - EXP_DEATHS) / EXP_DEATHS, 2),
                    P_UPPER = round(100 * (UPPER_LIMIT - EXP_DEATHS) / EXP_DEATHS, 2)
                  )
              }
            }

            if (!age$combined() && !is_cause_series(data)) {
              combined_results <- combined_results %>%
                mutate(across(all_of(existing_integer_cols), round))
            }

            cols_to_remove <- intersect(names(combined_results), c("DATE_TO_SPECIFY_WEEK", "SE_IDENTIFIER"))
            if (length(cols_to_remove) > 0) {
              combined_results <- combined_results %>% select(-all_of(cols_to_remove))
            }

            desired_cols <- c(
              "WM_IDENTIFIER", "YEAR", "PERIOD", "SEX", "AGE_GROUP",
              "NO_DEATHS", "EXP_DEATHS", "LOWER_LIMIT", "UPPER_LIMIT",
              "EXCESS_DEATHS", "P_SCORE", "P_LOWER", "P_UPPER",
              "event_index", "event_name", "SERIES", "Model"
            )
            final_cols <- intersect(desired_cols, names(combined_results))
            remaining_cols <- setdiff(names(combined_results), final_cols)
            final_cols <- c(final_cols, remaining_cols)

            rv$total_prediction <- combined_results %>% select(all_of(final_cols))
          } else {
            rv$total_prediction <- dplyr::tibble()
          }

          # summary_by_event
          all_summaries_by_event <- list()
          for (method in selected_models) {
            result_key <- model_result_keys[[method]]
            if (!is.null(result_key) && !is.null(results[[result_key]])) {
              current_model_output <- results[[result_key]]
              if (!is.null(attr(current_model_output, "summary_by_event")) && is.data.frame(attr(current_model_output, "summary_by_event"))) {
                summary_df <- attr(current_model_output, "summary_by_event")
                if (nrow(summary_df) > 0) all_summaries_by_event[[method]] <- dplyr::mutate(summary_df, Model = method)
              } else if (is.list(current_model_output) && !is.null(current_model_output$summary_by_event) && is.data.frame(current_model_output$summary_by_event)) {
                summary_df <- current_model_output$summary_by_event
                if (nrow(summary_df) > 0) all_summaries_by_event[[method]] <- dplyr::mutate(summary_df, Model = method)
              }
            }
          }

          possible_integer_cols_sum <- c(
            "observed", "expected", "excess", "excess_lower", "excess_upper",
            "TOTAL_EXPECTED", "TOTAL_EXCESS", "TOTAL_SE", "EXCESS_LOWER", "EXCESS_UPPER"
          )
          possible_decimal_cols_sum <- c("p_score", "p_score_lower", "p_score_upper", "P_SCORE")

          if (length(all_summaries_by_event) > 0) {
            combined_summary <- dplyr::bind_rows(all_summaries_by_event)
            existing_integer_cols_sum <- intersect(names(combined_summary), possible_integer_cols_sum)
            existing_decimal_cols_sum <- intersect(names(combined_summary), possible_decimal_cols_sum)

            if (length(existing_integer_cols_sum) > 0 && !is_cause_series(data)) {
              combined_summary <- combined_summary %>%
                mutate(across(all_of(existing_integer_cols_sum), ~ round(as.numeric(.))))
            }
            if (!is_cause_series(data) && length(existing_decimal_cols_sum) > 0) {
              combined_summary <- combined_summary %>%
                mutate(across(all_of(existing_decimal_cols_sum), ~ round(as.numeric(.), 2)))
            }
            rv$summary_by_event <- combined_summary
          } else {
            rv$summary_by_event <- dplyr::tibble()
          }

          # overall_summary
          all_overall_summaries <- list()
          for (method in selected_models) {
            result_key <- model_result_keys[[method]]
            if (!is.null(result_key) && !is.null(results[[result_key]])) {
              current_model_output <- results[[result_key]]
              if (!is.null(attr(current_model_output, "overall_summary")) && is.data.frame(attr(current_model_output, "overall_summary"))) {
                overall_df <- attr(current_model_output, "overall_summary")
                if (nrow(overall_df) > 0) all_overall_summaries[[method]] <- dplyr::mutate(overall_df, Model = method)
              } else if (is.list(current_model_output) && !is.null(current_model_output$overall_summary) && is.data.frame(current_model_output$overall_summary)) {
                overall_df <- current_model_output$overall_summary
                if (nrow(overall_df) > 0) all_overall_summaries[[method]] <- dplyr::mutate(overall_df, Model = method)
              }
            }
          }
          if (length(all_overall_summaries) > 0) {
            combined_overall <- dplyr::bind_rows(all_overall_summaries)
            existing_int_ov <- intersect(names(combined_overall), possible_integer_cols_sum)
            existing_dec_ov <- intersect(names(combined_overall), possible_decimal_cols_sum)
            if (length(existing_int_ov) > 0 && !is_cause_series(data)) {
              combined_overall <- combined_overall %>%
                mutate(across(all_of(existing_int_ov), ~ round(as.numeric(.))))
            }
            if (!is_cause_series(data) && length(existing_dec_ov) > 0) {
              combined_overall <- combined_overall %>%
                mutate(across(all_of(existing_dec_ov), ~ round(as.numeric(.), 2)))
            }
            rv$overall_summary <- combined_overall
          } else {
            rv$overall_summary <- dplyr::tibble()
          }
        } else {
          rv$total_prediction <- dplyr::tibble()
          rv$summary_by_event <- dplyr::tibble()
          rv$overall_summary <- dplyr::tibble()
          showNotification(
            em_tr("None of the selected models produced any output. Please check your data and model configurations."),
            type = "error",
            duration = 10
          )
        }

        updateProgress(100, "All calculations completed!")
        return(results)
      })

      # Persistent In-Page Execution & Headline Comparison Card
      output$inline_run_summary <- renderUI({
        log_df <- last_run_log()
        has_ov <- !is.null(rv$overall_summary) && nrow(rv$overall_summary) > 0
        if (is.null(log_df) && !has_ov) return(NULL)

        ov_preview <- NULL
        if (has_ov) {
          ov <- rv$overall_summary
          if ("SEX" %in% names(ov) && "Total" %in% ov$SEX) ov <- ov[ov$SEX == "Total", , drop = FALSE]
          if ("AGE_GROUP" %in% names(ov) && "Total" %in% ov$AGE_GROUP) ov <- ov[ov$AGE_GROUP == "Total", , drop = FALSE]
          if ("AREA" %in% names(ov)) ov <- ov[ov$AREA == ov$AREA[1], , drop = FALSE]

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
              tags$td(strong(em_tr(as.character(r$Model)))),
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
                  tags$th(em_tr("TOTAL_DEATHS")),
                  tags$th(em_tr("TOTAL_EXPECTED")),
                  tags$th(paste0(em_tr("TOTAL_EXCESS"), " (95% CI)")),
                  tags$th(em_tr("P_SCORE (%)"))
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
                class = paste("em-chip", if (ok) "em-chip-success" else "em-chip-excess"),
                title = if (!ok && nzchar(err)) err else NULL,
                icon(if (ok) "check" else "times"),
                em_tr(log_df$Model[i]),
                if (!ok && nzchar(err)) paste0(": ", em_tr(err))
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
