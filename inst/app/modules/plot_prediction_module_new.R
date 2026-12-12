# plot_prediction_module_new.R (WHO WPRO Modern Time-Series Predictions UI)
if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")
library(shiny)
library(ggplot2)
library(dplyr)
library(lubridate)
library(plotly)
library(RColorBrewer)
source_module("modules/plot_functions/plot_utils.R")

plot_prediction_module_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    fluidRow(
      column(
        3, class = "em-plot-filters",
        div(
          class = "em-card",
          div(
            class = "em-card-header",
            div(
              h3(class = "em-card-title", icon("sliders-h"), "Data Filtering"),
              p(class = "em-card-subtitle", "Configure stratum, models, and date window.")
            )
          ),
          uiOutput(ns("sex_selector")),
          uiOutput(ns("age_group_selector")),
          hr(),
          p(class = "em-section-label", "Model Selection"),
          radioButtons(ns("view_mode"), "Chart layout",
            c("Single model" = "single", "Compare lines" = "compare", "Small multiples" = "panels")),
          uiOutput(ns("model_selector")),
          hr(),
          p(class = "em-section-label", "Time Range Selection"),
          uiOutput(ns("time_slider")),
          hr(),
          p(class = "em-section-label", "Download Plots (PDF)"),
          div(
            style = "display: flex; flex-direction: column; gap: 8px;",
            downloadButton(ns("downloadACMPlot"), "Download ACM Plot", class = "btn-default btn-sm"),
            downloadButton(ns("downloadEDPlot"), "Download Excess Deaths Plot", class = "btn-default btn-sm"),
            downloadButton(ns("downloadEPPlot"), "Download P-Score Plot", class = "btn-default btn-sm")
          )
        )
      ),
      column(
        9, class = "em-plot-main",
        div(
          class = "em-card",
          tabsetPanel(
            id = ns("plotTabs"),
            tabPanel(
              "Recorded Mortality",
              br(),
              plotlyOutput(ns("ACMplot"), height = "580px")
            ),
            tabPanel(
              "Excess Deaths",
              br(),
              div(
                class = "em-segmented-tabs",
                tabsetPanel(
                  id = ns("edTabs"),
                  tabPanel("Line Plot", plotlyOutput(ns("EDLinePlot"), height = "550px")),
                  tabPanel("Bar Plot", plotlyOutput(ns("EDplot"), height = "550px"))
                )
              )
            ),
            tabPanel(
              "P-Score",
              br(),
              div(
                class = "em-segmented-tabs",
                tabsetPanel(
                  id = ns("psTabs"),
                  tabPanel("Line Plot", plotlyOutput(ns("EPLinePlot"), height = "550px")),
                  tabPanel("Bar Plot", plotlyOutput(ns("EPplot"), height = "550px"))
                )
              )
            )
          )
        )
      )
    )
  )
}

plot_prediction_module_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$sex_selector <- renderUI({
      req(rv$total_prediction)
      unique_sex <- sort(unique(rv$total_prediction$SEX), na.last = TRUE, decreasing = TRUE)
      em_select_filter(ns("selected_sex"), "Select Sex:", choices = unique_sex, selected = if ("Total" %in% unique_sex) "Total" else unique_sex[1], multiple = FALSE)
    })

    output$age_group_selector <- renderUI({
      req(rv$total_prediction)
      unique_age_group <- sort(unique(rv$total_prediction$AGE_GROUP), na.last = TRUE, decreasing = TRUE)
      em_select_filter(ns("selected_age_group"), "Select Age Group:", choices = unique_age_group, selected = if ("Total" %in% unique_age_group) "Total" else unique_age_group[1], multiple = FALSE)
    })

    output$model_selector <- renderUI({
      req(rv$total_prediction)
      unique_models <- sort(unique(rv$total_prediction$Model))
      if (identical(input$view_mode, "single")) {
        preferred <- if ("Negative Binomial Regression" %in% unique_models) "Negative Binomial Regression" else unique_models[1]
        return(em_select_filter(ns("selected_models"), "Select Models to Display:", choices = unique_models, selected = preferred))
      }
      default_selected <- unique_models
      em_check_filter(ns("selected_models"), "Select Models to Display:", choices = unique_models, selected = default_selected)
    })

    output$time_slider <- renderUI({
      req(rv$total_prediction, input$selected_sex, input$selected_age_group, input$selected_models)
      data <- rv$total_prediction %>%
        filter(SEX == input$selected_sex, AGE_GROUP == input$selected_age_group, Model %in% input$selected_models)
      if (nrow(data) == 0) return(NULL)
      max_p <- max(data$PERIOD, na.rm = TRUE)
      data_dates <- data %>%
        mutate(TimePoint = period_date(data)) %>%
        pull(TimePoint)
      if (length(data_dates) == 0) return(NULL)
      date_range <- range(data_dates, na.rm = TRUE)
      sliderInput(ns("time_range"), em_label("Select Time Period:"), min = date_range[1], max = date_range[2], value = date_range, timeFormat = "%Y-%m", step = 7, width = "100%")
    })

    filtered_total_data <- reactive({
      req(rv$total_prediction, input$selected_sex, input$selected_age_group, input$selected_models, input$time_range)
      data <- rv$total_prediction %>%
        filter(SEX == input$selected_sex, AGE_GROUP == input$selected_age_group, Model %in% input$selected_models)
      if (nrow(data) == 0) return(data)
      max_period <- max(data$PERIOD, na.rm = TRUE)
      data %>%
        mutate(TimePoint = period_date(data)) %>%
        filter(TimePoint >= input$time_range[1], TimePoint <= input$time_range[2]) %>%
        arrange(TimePoint)
    })

    studio_plot <- function(data, plot_type, selected_sex, selected_age_group, for_plotly) {
      if (identical(input$view_mode, "compare")) {
        data$LOWER_LIMIT <- data$UPPER_LIMIT <- NULL
        plot_type <- sub("_bar", "_line", plot_type)
      }
      if (identical(input$view_mode, "panels") && nrow(data)) {
        chart <- create_mortality_plot(data, plot_type, selected_sex, selected_age_group, FALSE) +
          ggplot2::facet_wrap(~ Model, ncol = 2) + ggplot2::theme(legend.position = "none",
            strip.text = ggplot2::element_text(size = 9), axis.text.x = ggplot2::element_text(size = 8, angle = 45))
        if (for_plotly) return(plotly::ggplotly(chart))
        return(chart)
      }
      create_mortality_plot(data, plot_type, selected_sex, selected_age_group, for_plotly)
    }
    output$ACMplot <- renderPlotly({
      tryCatch(
        studio_plot(filtered_total_data(), plot_type = "ACM", selected_sex = input$selected_sex, selected_age_group = input$selected_age_group, for_plotly = TRUE),
        error = function(e) plot_ly() %>% add_annotations(text = paste("Error:", e$message), x = 0.5, y = 0.5, showarrow = FALSE)
      )
    })

    output$EDplot <- renderPlotly({
      tryCatch(
        studio_plot(filtered_total_data(), plot_type = "ED_bar", selected_sex = input$selected_sex, selected_age_group = input$selected_age_group, for_plotly = TRUE),
        error = function(e) plot_ly() %>% add_annotations(text = paste("Error:", e$message), x = 0.5, y = 0.5, showarrow = FALSE)
      )
    })

    output$EDLinePlot <- renderPlotly({
      tryCatch(
        studio_plot(filtered_total_data(), plot_type = "ED_line", selected_sex = input$selected_sex, selected_age_group = input$selected_age_group, for_plotly = TRUE),
        error = function(e) plot_ly() %>% add_annotations(text = paste("Error:", e$message), x = 0.5, y = 0.5, showarrow = FALSE)
      )
    })

    output$EPplot <- renderPlotly({
      tryCatch(
        studio_plot(filtered_total_data(), plot_type = "EP_bar", selected_sex = input$selected_sex, selected_age_group = input$selected_age_group, for_plotly = TRUE),
        error = function(e) plot_ly() %>% add_annotations(text = paste("Error:", e$message), x = 0.5, y = 0.5, showarrow = FALSE)
      )
    })

    output$EPLinePlot <- renderPlotly({
      tryCatch(
        studio_plot(filtered_total_data(), plot_type = "EP_line", selected_sex = input$selected_sex, selected_age_group = input$selected_age_group, for_plotly = TRUE),
        error = function(e) plot_ly() %>% add_annotations(text = paste("Error:", e$message), x = 0.5, y = 0.5, showarrow = FALSE)
      )
    })

    output$downloadACMPlot <- downloadHandler(
      filename = function() paste0("ACM_Plot_", input$selected_sex, "_", input$selected_age_group, "_", Sys.Date(), ".pdf"),
      content = function(file) {
        plot_obj <- studio_plot(filtered_total_data(), plot_type = "ACM", selected_sex = input$selected_sex, selected_age_group = input$selected_age_group, for_plotly = FALSE)
        ggsave(file, plot = plot_obj, device = em_pdf, width = 11, height = 7, units = "in")
      }
    )

    output$downloadEDPlot <- downloadHandler(
      filename = function() paste0("ExcessDeaths_Plot_", input$selected_sex, "_", input$selected_age_group, "_", Sys.Date(), ".pdf"),
      content = function(file) {
        plot_obj <- studio_plot(filtered_total_data(), plot_type = "ED_bar", selected_sex = input$selected_sex, selected_age_group = input$selected_age_group, for_plotly = FALSE)
        ggsave(file, plot = plot_obj, device = em_pdf, width = 11, height = 7, units = "in")
      }
    )

    output$downloadEPPlot <- downloadHandler(
      filename = function() paste0("PScore_Plot_", input$selected_sex, "_", input$selected_age_group, "_", Sys.Date(), ".pdf"),
      content = function(file) {
        plot_obj <- studio_plot(filtered_total_data(), plot_type = "EP_bar", selected_sex = input$selected_sex, selected_age_group = input$selected_age_group, for_plotly = FALSE)
        ggsave(file, plot = plot_obj, device = em_pdf, width = 11, height = 7, units = "in")
      }
    )

    observe({
      rv$plot_time_data <- filtered_total_data()
    })
  })
}
