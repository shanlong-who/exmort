# Total Excess Mortality Comparison Plot Module (WHO WPRO Modern UI)
if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")
if (!exists("get_model_colors", mode = "function")) source_module("modules/plot_functions/plot_utils.R")

plot_total_module_ui <- function(id) {
  ns <- NS(id)

  fluidPage(
    fluidRow(
      column(
        3,
        div(
          class = "em-card",
          div(
            class = "em-card-header",
            div(
              h3(class = "em-card-title", icon("sliders-h"), "Data Filtering"),
              p(class = "em-card-subtitle", textOutput(ns("analysis_context")))
            )
          ),
          uiOutput(ns("data_status")),
          uiOutput(ns("sex_selector")),
          uiOutput(ns("age_group_selector")),
          hr(),
          p(class = "em-section-label", "Model Selection"),
          uiOutput(ns("model_selector")),
          hr(),
          p(class = "em-section-label", "Download Charts (PDF)"),
          div(
            style = "display: flex; flex-direction: column; gap: 8px;",
            downloadButton(ns("downloadExcessPlot"), "Download Excess Deaths Chart", class = "btn-default btn-sm"),
            downloadButton(ns("downloadPScorePlot"), "Download P-Score Chart", class = "btn-default btn-sm")
          )
        )
      ),
      column(
        9,
        div(
          class = "em-card",
          uiOutput(ns("plot_status")),
          tabsetPanel(
            id = ns("plotTabs"),
            tabPanel(
              "Excess Deaths",
              br(),
              plotlyOutput(ns("excessPlot"), height = "560px")
            ),
            tabPanel(
              "P-Score",
              br(),
              plotlyOutput(ns("pscorePlot"), height = "560px")
            )
          )
        )
      )
    )
  )
}

plot_total_module_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$analysis_context <- renderText(em_context(rv))

    total_model_hex <- get_model_colors()

    output$data_status <- renderUI({
      if (is.null(rv$overall_summary) || nrow(rv$overall_summary) == 0) {
        div(style = "color: #64748B; font-style: italic; margin-bottom: 12px;", em_label("Data is loading, please wait..."))
      } else NULL
    })

    output$plot_status <- renderUI({
      if (is.null(rv$overall_summary) || nrow(rv$overall_summary) == 0) {
        div(
          style = "text-align: center; margin-top: 80px;",
          h3(em_label("Data is loading, please wait..."))
        )
      } else NULL
    })

    data_loaded <- reactive({
      !is.null(rv$overall_summary) && nrow(rv$overall_summary) > 0
    })

    output$sex_selector <- renderUI({
      req(rv$overall_summary)
      unique_sex <- sort(unique(rv$overall_summary$SEX), na.last = TRUE, decreasing = TRUE)
      em_select_filter(
        ns("selected_sex"), "Select Sex:",
        choices = unique_sex,
        selected = if ("Total" %in% unique_sex) "Total" else unique_sex[1],
        multiple = FALSE
      )
    })

    output$age_group_selector <- renderUI({
      req(rv$overall_summary)
      unique_age_group <- sort(unique(rv$overall_summary$AGE_GROUP), na.last = TRUE, decreasing = TRUE)
      em_select_filter(
        ns("selected_age_group"), "Select Age Group:",
        choices = unique_age_group,
        selected = if ("Total" %in% unique_age_group) "Total" else unique_age_group[1],
        multiple = FALSE
      )
    })

    output$model_selector <- renderUI({
      req(rv$overall_summary)
      unique_models <- sort(unique(rv$overall_summary$Model))
      em_check_filter(ns("selected_models"), "Select Models to Display:", choices = unique_models, selected = unique_models)
    })

    filtered_overall_data <- reactive({
      req(data_loaded(), input$selected_sex, input$selected_age_group, input$selected_models)
      tryCatch({
        rv$overall_summary %>%
          filter(
            SEX == input$selected_sex,
            AGE_GROUP == input$selected_age_group,
            Model %in% input$selected_models
          )
      }, error = function(e) data.frame())
    })

    create_excess_plotly <- function(data) {
      if (is.null(data) || nrow(data) == 0) {
        return(plot_ly() %>% add_annotations(text = em_tr("No data matching the selected filter criteria."), x = 0.5, y = 0.5, showarrow = FALSE))
      }
      if (!"TOTAL_EXCESS" %in% names(data) || all(is.na(data$TOTAL_EXCESS))) {
        return(plot_ly() %>% add_annotations(text = em_tr("Missing or invalid TOTAL_EXCESS column."), x = 0.5, y = 0.5, showarrow = FALSE))
      }
      if (!"Model" %in% names(data) || all(is.na(data$Model))) {
        return(plot_ly() %>% add_annotations(text = em_tr("Missing or invalid Model column."), x = 0.5, y = 0.5, showarrow = FALSE))
      }

      has_ci <- "EXCESS_LOWER" %in% names(data) && "EXCESS_UPPER" %in% names(data)
      p <- plot_ly()

      for (model_name in unique(data$Model)) {
        model_data <- data[data$Model == model_name, ]
        hex_col <- if (model_name %in% names(total_model_hex)) total_model_hex[[model_name]] else "#64748B"

        p <- p %>% add_bars(
          data = model_data,
          x = ~Model,
          y = ~TOTAL_EXCESS,
          name = em_tr(model_name),
          marker = list(color = adjustcolor(hex_col, alpha.f = 0.86)),
          error_y = if (has_ci) {
            list(
              type = "data",
              array = model_data$EXCESS_UPPER - model_data$TOTAL_EXCESS,
              arrayminus = model_data$TOTAL_EXCESS - model_data$EXCESS_LOWER,
              color = "#334155",
              thickness = 1.2,
              width = 5
            )
          } else NULL,
          hoverinfo = "text",
          text = if (has_ci) {
            paste0(
              em_tr("Model: "), em_tr(model_name),
              em_tr("<br>Excess Deaths: "), format(round(model_data$TOTAL_EXCESS, 2), big.mark = ","),
              "<br>", if (is_cause_series(data)) em_tr("95% prediction interval: ") else em_tr("95% CI: "),
              format(round(model_data$EXCESS_LOWER, 2), big.mark = ","), " – ", format(round(model_data$EXCESS_UPPER, 2), big.mark = ",")
            )
          } else {
            paste(em_tr("Model:"), em_tr(model_name), em_tr("<br>Excess Deaths:"), format(round(model_data$TOTAL_EXCESS, 2), big.mark = ","))
          },
          textposition = "none"
        )
      }

      model_names <- unique(data$Model)
      plot_subtitle <- paste(em_tr("Sex:"), em_stratum(input$selected_sex), em_tr("| Age Group:"), em_stratum(input$selected_age_group))

      p %>% layout(
        title = list(
          text = paste0(
            "<b>", em_tr("Overall Excess Deaths"), "</b><br><span style='font-size:12.5px;color:#64748B;'>",
            htmltools::htmlEscape(plot_subtitle),
            if (is_cause_series(data)) paste0(" | ", htmltools::htmlEscape(paste(data$COUNTRY[1], data$CAUSE[1], sep = " | "))) else "",
            "</span>"
          ),
          font = list(size = 15, color = "#00205C"),
          x = 0.01
        ),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        margin = list(t = 68, b = 75, l = 65, r = 24),
        xaxis = list(
          title = em_tr("Model"),
          tickangle = 0,
          categoryorder = "array",
          categoryarray = model_names,
          tickvals = model_names,
          ticktext = em_tr(model_names),
          type = "category",
          showgrid = FALSE,
          fixedrange = TRUE,
          rangeslider = FALSE
        ),
        yaxis = list(
          title = em_tr("Excess Deaths"),
          gridcolor = "#F1F5F9",
          zeroline = TRUE,
          zerolinecolor = "#334155",
          zerolinewidth = 1.2
        ),
        barmode = "group",
        showlegend = TRUE,
        legend = list(orientation = "h", y = -0.22),
        hovermode = "closest"
      )
    }

    create_pscore_plotly <- function(data) {
      if (is.null(data) || nrow(data) == 0) {
        return(plot_ly() %>% add_annotations(text = em_tr("No data matching the selected filter criteria."), x = 0.5, y = 0.5, showarrow = FALSE))
      }
      if (!"TOTAL_EXPECTED" %in% names(data) || !"TOTAL_EXCESS" %in% names(data) ||
          all(is.na(data$TOTAL_EXPECTED)) || all(is.na(data$TOTAL_EXCESS))) {
        return(plot_ly() %>% add_annotations(text = em_tr("Missing or invalid columns required for P-Score calculation."), x = 0.5, y = 0.5, showarrow = FALSE))
      }

      data <- data %>% filter(abs(TOTAL_EXPECTED) > 1e-6)
      if (nrow(data) == 0) {
        return(plot_ly() %>% add_annotations(text = em_tr("No data with non-zero expected death rates."), x = 0.5, y = 0.5, showarrow = FALSE))
      }

      data <- data %>% mutate(P_SCORE = (TOTAL_EXCESS / TOTAL_EXPECTED) * 100)

      has_ci <- FALSE
      if (is_cause_series(data) && all(c("P_LOWER", "P_UPPER") %in% names(data))) {
        has_ci <- TRUE
      } else if ("EXCESS_LOWER" %in% names(data) && "EXCESS_UPPER" %in% names(data) && "TOTAL_EXPECTED" %in% names(data)) {
        data <- data %>% mutate(
          P_LOWER = (EXCESS_LOWER / TOTAL_EXPECTED) * 100,
          P_UPPER = (EXCESS_UPPER / TOTAL_EXPECTED) * 100
        )
        has_ci <- TRUE
      }

      p <- plot_ly()

      for (model_name in unique(data$Model)) {
        model_data <- data[data$Model == model_name, ]
        hex_col <- if (model_name %in% names(total_model_hex)) total_model_hex[[model_name]] else "#64748B"

        p <- p %>% add_bars(
          data = model_data,
          x = ~Model,
          y = ~P_SCORE,
          name = em_tr(model_name),
          marker = list(color = adjustcolor(hex_col, alpha.f = 0.86)),
          error_y = if (has_ci) {
            list(
              type = "data",
              array = model_data$P_UPPER - model_data$P_SCORE,
              arrayminus = model_data$P_SCORE - model_data$P_LOWER,
              color = "#334155",
              thickness = 1.2,
              width = 5
            )
          } else NULL,
          hoverinfo = "text",
          text = if (has_ci) {
            paste0(
              em_tr("Model: "), em_tr(model_name),
              em_tr("<br>P-Score: "), round(model_data$P_SCORE, 2), "%",
              em_tr("<br>95% CI: "), round(model_data$P_LOWER, 2), "%, ", round(model_data$P_UPPER, 2), "%"
            )
          } else {
            paste(em_tr("Model:"), em_tr(model_name), em_tr("<br>P-Score:"), round(model_data$P_SCORE, 2), "%")
          },
          textposition = "none"
        )
      }

      model_names <- unique(data$Model)
      plot_subtitle <- paste(em_tr("Sex:"), em_stratum(input$selected_sex), em_tr("| Age Group:"), em_stratum(input$selected_age_group))

      p %>% layout(
        title = list(
          text = paste0(
            "<b>", em_tr("Overall P-Score (%)"), "</b><br><span style='font-size:12.5px;color:#64748B;'>",
            htmltools::htmlEscape(plot_subtitle),
            if (is_cause_series(data)) paste0(" | ", htmltools::htmlEscape(paste(data$COUNTRY[1], data$CAUSE[1], sep = " | "))) else "",
            "</span>"
          ),
          font = list(size = 15, color = "#00205C"),
          x = 0.01
        ),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        margin = list(t = 68, b = 75, l = 65, r = 24),
        xaxis = list(
          title = em_tr("Model"),
          tickangle = 0,
          categoryorder = "array",
          categoryarray = model_names,
          tickvals = model_names,
          ticktext = em_tr(model_names),
          type = "category",
          showgrid = FALSE,
          fixedrange = TRUE,
          rangeslider = FALSE
        ),
        yaxis = list(
          title = em_tr("P-Score (%)"),
          tickformat = ".1f",
          gridcolor = "#F1F5F9",
          zeroline = TRUE,
          zerolinecolor = "#334155",
          zerolinewidth = 1.2
        ),
        barmode = "group",
        showlegend = TRUE,
        legend = list(orientation = "h", y = -0.22),
        hovermode = "closest"
      )
    }

    output$excessPlot <- renderPlotly({
      req(data_loaded(), input$selected_sex, input$selected_age_group, input$selected_models)
      tryCatch(
        create_excess_plotly(filtered_overall_data()),
        error = function(e) plot_ly() %>% add_annotations(text = paste("Plot error:", e$message), x = 0.5, y = 0.5, showarrow = FALSE)
      )
    })

    output$pscorePlot <- renderPlotly({
      req(data_loaded(), input$selected_sex, input$selected_age_group, input$selected_models)
      tryCatch(
        create_pscore_plotly(filtered_overall_data()),
        error = function(e) plot_ly() %>% add_annotations(text = paste("Plot error:", e$message), x = 0.5, y = 0.5, showarrow = FALSE)
      )
    })

    output$downloadExcessPlot <- downloadHandler(
      filename = function() paste0("excess_deaths_", input$selected_sex, "_", input$selected_age_group, "_", format(Sys.Date(), "%Y%m%d"), ".pdf"),
      content = function(file) {
        req(data_loaded(), input$selected_sex, input$selected_age_group, input$selected_models)
        temp_file <- tempfile(fileext = ".pdf")
        em_pdf(temp_file, width = 10, height = 7)
        data <- filtered_overall_data()
        if (!is.null(data) && nrow(data) > 0) {
          has_ci <- "EXCESS_LOWER" %in% names(data) && "EXCESS_UPPER" %in% names(data)
          plot_subtitle <- paste(em_tr("Sex:"), em_stratum(input$selected_sex), em_tr("| Age Group:"), em_stratum(input$selected_age_group))
          p <- ggplot(data, aes(x = Model, y = TOTAL_EXCESS, fill = Model)) +
            geom_col(position = "dodge", width = 0.65, alpha = 0.88) +
            geom_hline(yintercept = 0, linetype = "dashed", color = "#334155") +
            {
              if (has_ci) geom_errorbar(aes(ymin = EXCESS_LOWER, ymax = EXCESS_UPPER), position = position_dodge(0.65), width = 0.22, color = "#334155")
            } +
            scale_fill_manual(values = total_model_hex) +
            scale_y_continuous(labels = scales::number_format(big.mark = ",")) +
            labs(
              title = em_tr("Overall Excess Deaths"),
              subtitle = paste(plot_subtitle, if (is_cause_series(data)) paste(data$COUNTRY[1], data$CAUSE[1], sep = " | ") else ""),
              caption = if (is_cause_series(data)) "Error bars show 95% count prediction intervals." else NULL,
              x = em_tr("Model"),
              y = em_tr("Excess Deaths")
            ) +
            theme_minimal(base_size = 12.5) +
            theme(legend.position = "bottom", plot.title = element_text(face = "bold", color = "#00205C"))
          print(p)
        }
        dev.off()
        file.copy(temp_file, file)
      }
    )

    output$downloadPScorePlot <- downloadHandler(
      filename = function() paste0("p_score_", input$selected_sex, "_", input$selected_age_group, "_", format(Sys.Date(), "%Y%m%d"), ".pdf"),
      content = function(file) {
        req(data_loaded(), input$selected_sex, input$selected_age_group, input$selected_models)
        temp_file <- tempfile(fileext = ".pdf")
        em_pdf(temp_file, width = 10, height = 7)
        data <- filtered_overall_data()
        if (!is.null(data) && nrow(data) > 0 && "TOTAL_EXPECTED" %in% names(data) && "TOTAL_EXCESS" %in% names(data)) {
          data <- data %>% filter(abs(TOTAL_EXPECTED) > 1e-6) %>% mutate(P_SCORE = (TOTAL_EXCESS / TOTAL_EXPECTED) * 100)
          if (nrow(data) > 0) {
            has_ci <- "EXCESS_LOWER" %in% names(data) && "EXCESS_UPPER" %in% names(data)
            if (has_ci && !(is_cause_series(data) && all(c("P_LOWER", "P_UPPER") %in% names(data)))) {
              data <- data %>% mutate(P_LOWER = (EXCESS_LOWER / TOTAL_EXPECTED) * 100, P_UPPER = (EXCESS_UPPER / TOTAL_EXPECTED) * 100)
            }
            plot_subtitle <- paste(em_tr("Sex:"), em_stratum(input$selected_sex), em_tr("| Age Group:"), em_stratum(input$selected_age_group))
            p <- ggplot(data, aes(x = Model, y = P_SCORE, fill = Model)) +
              geom_col(position = "dodge", width = 0.65, alpha = 0.88) +
              geom_hline(yintercept = 0, linetype = "dashed", color = "#334155") +
              {
                if (has_ci) geom_errorbar(aes(ymin = P_LOWER, ymax = P_UPPER), position = position_dodge(0.65), width = 0.22, color = "#334155")
              } +
              scale_fill_manual(values = total_model_hex) +
              labs(
                title = em_tr("Overall P-Score (%)"),
                subtitle = paste(plot_subtitle, if (is_cause_series(data)) paste(data$COUNTRY[1], data$CAUSE[1], sep = " | ") else ""),
                x = em_tr("Model"),
                y = em_tr("P-Score (%)")
              ) +
              theme_minimal(base_size = 12.5) +
              theme(legend.position = "bottom", plot.title = element_text(face = "bold", color = "#00205C"))
            print(p)
          }
        }
        dev.off()
        file.copy(temp_file, file)
      }
    )
  })
}
