# Model Summary & Executive KPIs Module (WHO WPRO Modern UI)
if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")
library(shiny)
library(dplyr)
library(DT)
library(openxlsx)
library(shinyjs)

model_summary_module_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    tags$head(
      tags$style(HTML("
        .dt-buttons { margin-bottom: 10px; }
      "))
    ),

    conditionalPanel(
      condition = "!output.has_model_data",
      ns = ns,
      div(
        class = "em-empty-state",
        div(class = "em-empty-icon", icon("table")),
        h3("Model results are not available. Please run the model first..."),
        p("Fit one or more statistical models on the Model tab to generate summary tables and excess death estimates."),
        actionButton(ns("goto_model_tab"), "Go to Model tab", class = "btn-primary")
      )
    ),

    conditionalPanel(
      condition = "output.has_model_data",
      ns = ns,
      # Executive KPI Value Cards Strip
      uiOutput(ns("summary_kpi_cards")),

      fluidRow(
        # Consistent Left Filter Sidebar (3 cols)
        column(
          3,
          div(
            class = "em-card",
            div(
              class = "em-card-header",
              div(
                h3(class = "em-card-title", icon("sliders-h"), "Filter Results"),
                p(class = "em-card-subtitle", "Slice tables by subgroup, model, and event.")
              )
            ),
            uiOutput(ns("sex_filter")),
            uiOutput(ns("age_group_filter")),
            uiOutput(ns("model_filter")),
            conditionalPanel(
              condition = "input.tabsetpanel === 'Summary by Event'",
              ns = ns,
              uiOutput(ns("event_filter"))
            )
          )
        ),

        # Right Table Explorer Card (9 cols)
        column(
          9,
          div(
            class = "em-card",
            tabsetPanel(
              id = ns("tabsetpanel"),
              tabPanel(
                "Overall Summary",
                value = "Overall Summary",
                br(),
                DT::dataTableOutput(ns("overall_summary")),
                div(
                  style = "margin-top: 14px;",
                  downloadButton(ns("downloadOverallSummary"), "Download Full Data", class = "btn-default btn-sm")
                )
              ),
              tabPanel(
                "Summary by Event",
                value = "Summary by Event",
                br(),
                DT::dataTableOutput(ns("summary_by_event")),
                div(
                  style = "margin-top: 14px;",
                  downloadButton(ns("downloadSummaryByEvent"), "Download Full Data", class = "btn-default btn-sm")
                )
              ),
              tabPanel(
                "Total Prediction Results",
                value = "Total Prediction Results",
                br(),
                DT::dataTableOutput(ns("total_predictions")),
                div(
                  style = "margin-top: 14px;",
                  downloadButton(ns("downloadTotalPredictions"), "Download Full Data", class = "btn-default btn-sm")
                )
              )
            )
          )
        )
      )
    )
  )
}

model_summary_module_server <- function(id, rv) {
  moduleServer(
    id,
    function(input, output, session) {
      output$has_model_data <- reactive({
        !is.null(rv$total_prediction) && !is.null(rv$summary_by_event) && !is.null(rv$overall_summary)
      })
      outputOptions(output, "has_model_data", suspendWhenHidden = FALSE)

      output$sex_filter <- renderUI({
        req(rv$overall_summary)
        choices <- unique(rv$overall_summary$SEX)
        em_select_filter(
          session$ns("selected_sex"), "Select Sex:",
          choices = choices,
          selected = if ("Total" %in% choices) "Total" else choices[1]
        )
      })

      output$age_group_filter <- renderUI({
        req(rv$overall_summary)
        choices <- unique(rv$overall_summary$AGE_GROUP)
        em_select_filter(
          session$ns("selected_age_group"), "Select Age Group:",
          choices = choices,
          selected = if ("Total" %in% choices) "Total" else choices[1]
        )
      })

      output$model_filter <- renderUI({
        req(rv$overall_summary)
        choices <- unique(rv$overall_summary$Model)
        em_check_filter(
          session$ns("selected_models"), "Select Models:",
          choices = choices,
          selected = choices
        )
      })

      output$event_filter <- renderUI({
        req(rv$summary_by_event)
        choices <- unique(rv$summary_by_event$event_name)
        em_select_filter(
          session$ns("selected_event"), "Select Event:",
          translate = "All",
          choices = c("All", choices),
          selected = "All"
        )
      })

      filtered_total_predictions <- reactive({
        req(rv$total_prediction, input$selected_sex, input$selected_age_group, input$selected_models)
        rv$total_prediction %>%
          filter(
            SEX == input$selected_sex,
            AGE_GROUP == input$selected_age_group,
            Model %in% input$selected_models
          )
      })

      filtered_summary_by_event <- reactive({
        req(rv$summary_by_event, input$selected_sex, input$selected_age_group, input$selected_models)
        data <- rv$summary_by_event %>%
          filter(
            SEX == input$selected_sex,
            AGE_GROUP == input$selected_age_group,
            Model %in% input$selected_models
          )
        if (!is.null(input$selected_event) && input$selected_event != "All") {
          data <- data %>% filter(event_name == input$selected_event)
        }
        data
      })

      filtered_overall_summary <- reactive({
        req(rv$overall_summary, input$selected_sex, input$selected_age_group, input$selected_models)
        rv$overall_summary %>%
          filter(
            SEX == input$selected_sex,
            AGE_GROUP == input$selected_age_group,
            Model %in% input$selected_models
          )
      })

      # Executive KPI Value Cards for active stratum & lead model
      output$summary_kpi_cards <- renderUI({
        ov <- filtered_overall_summary()
        if (is.null(ov) || nrow(ov) == 0) return(NULL)
        # Prefer Negative Binomial if present among selected models, else first row
        lead_idx <- which(ov$Model == "Negative Binomial Regression")[1]
        if (is.na(lead_idx)) lead_idx <- 1L
        r <- ov[lead_idx, ]

        fmt_num <- function(x, digits = 0) {
          if (is.null(x) || length(x) == 0 || is.na(x)) return("—")
          format(round(as.numeric(x), digits), big.mark = ",", scientific = FALSE)
        }

        is_cause <- "CAUSE" %in% names(r) && any(r$CAUSE != "Total")
        d_digits <- if (is_cause) 1 else 0

        obs_txt <- if ("TOTAL_DEATHS" %in% names(r)) fmt_num(r$TOTAL_DEATHS, 0) else "—"
        exp_txt <- if ("TOTAL_EXPECTED" %in% names(r)) fmt_num(r$TOTAL_EXPECTED, d_digits) else "—"
        exc_val <- if ("TOTAL_EXCESS" %in% names(r)) as.numeric(r$TOTAL_EXCESS) else NA_real_
        exc_txt <- if (!is.na(exc_val)) paste0(ifelse(exc_val > 0, "+", ""), fmt_num(exc_val, d_digits)) else "—"
        exc_ci <- if (all(c("EXCESS_LOWER", "EXCESS_UPPER") %in% names(r)) && !is.na(r$EXCESS_LOWER)) {
          sprintf("95%% %s: %s to %s", if (is_cause) "PI" else "CI", fmt_num(r$EXCESS_LOWER, d_digits), fmt_num(r$EXCESS_UPPER, d_digits))
        } else em_tr(as.character(r$Model))

        ps_val <- if ("P_SCORE" %in% names(r)) as.numeric(r$P_SCORE) else NA_real_
        ps_txt <- if (!is.na(ps_val)) paste0(ifelse(ps_val > 0, "+", ""), sprintf("%.2f%%", ps_val)) else "—"

        div(
          class = "em-kpi-grid",
          div(
            class = "em-kpi-card kpi-navy",
            div(class = "em-kpi-label", em_label("TOTAL_DEATHS"), icon("procedures")),
            div(class = "em-kpi-value", obs_txt),
            div(class = "em-kpi-meta", paste0(em_stratum(input$selected_sex), " · ", em_stratum(input$selected_age_group)))
          ),
          div(
            class = "em-kpi-card",
            div(class = "em-kpi-label", em_label("TOTAL_EXPECTED"), icon("chart-line")),
            div(class = "em-kpi-value", exp_txt),
            div(class = "em-kpi-meta", em_tr(as.character(r$Model)))
          ),
          div(
            class = paste("em-kpi-card", if (!is.na(exc_val) && exc_val > 0) "kpi-excess" else "kpi-ok"),
            div(class = "em-kpi-label", em_label("TOTAL_EXCESS"), icon("exclamation-circle")),
            div(class = paste("em-kpi-value", if (!is.na(exc_val) && exc_val > 0) "val-excess" else "val-ok"), exc_txt),
            div(class = "em-kpi-meta", exc_ci)
          ),
          div(
            class = paste("em-kpi-card", if (!is.na(ps_val) && ps_val > 0) "kpi-excess" else "kpi-ok"),
            div(class = "em-kpi-label", em_label("P_SCORE (%)"), icon("percentage")),
            div(class = paste("em-kpi-value", if (!is.na(ps_val) && ps_val > 0) "val-excess" else "val-ok"), ps_txt),
            div(class = "em-kpi-meta", if (nrow(ov) > 1) sprintf(em_tr("Showing %s (%d models in table)"), em_tr(as.character(r$Model)), nrow(ov)) else em_tr("All Events"))
          )
        )
      })

      output$total_predictions <- DT::renderDataTable({
        req(filtered_total_predictions())
        em_datatable(
          filtered_total_predictions(),
          rownames = FALSE,
          options = list(
            pageLength = 12,
            autoWidth = FALSE,
            scrollX = TRUE,
            scrollCollapse = TRUE,
            dom = "Blfrtip",
            buttons = list(list(extend = "copy", text = "Copy"))
          ),
          extensions = c("Buttons")
        )
      })

      output$summary_by_event <- DT::renderDataTable({
        req(filtered_summary_by_event())
        em_datatable(
          filtered_summary_by_event(),
          rownames = FALSE,
          options = list(
            pageLength = 12,
            autoWidth = FALSE,
            scrollX = TRUE,
            scrollCollapse = TRUE,
            dom = "Blfrtip",
            buttons = list(list(extend = "copy", text = "Copy"))
          ),
          extensions = c("Buttons")
        )
      })

      output$overall_summary <- DT::renderDataTable({
        req(filtered_overall_summary())
        em_datatable(
          filtered_overall_summary(),
          rownames = FALSE,
          options = list(
            pageLength = 12,
            autoWidth = FALSE,
            scrollX = TRUE,
            scrollCollapse = TRUE,
            dom = "Blfrtip",
            buttons = list(list(extend = "copy", text = "Copy"))
          ),
          extensions = c("Buttons")
        )
      })

      output$downloadTotalPredictions <- downloadHandler(
        filename = function() paste0("Total_Predictions_", format(Sys.Date(), "%Y-%m-%d"), ".xlsx"),
        content = function(file) {
          req(filtered_total_predictions())
          openxlsx::write.xlsx(filtered_total_predictions(), file, rowNames = FALSE)
        }
      )

      output$downloadSummaryByEvent <- downloadHandler(
        filename = function() paste0("Summary_By_Event_", format(Sys.Date(), "%Y-%m-%d"), ".xlsx"),
        content = function(file) {
          req(filtered_summary_by_event())
          openxlsx::write.xlsx(filtered_summary_by_event(), file, rowNames = FALSE)
        }
      )

      output$downloadOverallSummary <- downloadHandler(
        filename = function() paste0("Overall_Summary_", format(Sys.Date(), "%Y-%m-%d"), ".xlsx"),
        content = function(file) {
          req(filtered_overall_summary())
          openxlsx::write.xlsx(filtered_overall_summary(), file, rowNames = FALSE)
        }
      )

      observeEvent(input$goto_model_tab, {
        session$sendCustomMessage("navigateTab", "tab3")
      })
    }
  )
}
