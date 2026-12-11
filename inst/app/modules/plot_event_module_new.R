# Event-Specific Excess Mortality Plot Module (WHO WPRO Modern UI)
if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")

plot_event_module_ui <- function(id) {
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
          uiOutput(ns("sex_filter_ui")),
          uiOutput(ns("age_group_filter_ui")),
          uiOutput(ns("model_filter_ui")),
          uiOutput(ns("event_filter_ui")),
          hr(),
          p(class = "em-section-label", "Facet Options"),
          checkboxGroupInput(
            ns("facet_variables"),
            em_label("Select Facet Variables (Max 2):"),
            choices = c("Sex" = "SEX", "Age Group" = "AGE_GROUP", "Event" = "event_name", "Model" = "Model"),
            selected = c("SEX", "AGE_GROUP")
          ),
          conditionalPanel(
            condition = paste0("input['", ns("facet_variables"), "'] && input['", ns("facet_variables"), "'].length > 2"),
            tags$div(class = "em-banner-warn", "Maximum of 2 facet variables allowed!")
          ),
          hr(),
          p(class = "em-section-label", "Inner Grouping Options"),
          selectInput(
            ns("primary_group_var"),
            "Primary Inner Grouping Variable (for Fill Color):",
            choices = c("Auto Select" = "auto", "Sex" = "SEX", "Age Group" = "AGE_GROUP", "Event" = "event_name", "Model" = "Model"),
            selected = "auto"
          ),
          selectInput(
            ns("secondary_group_var"),
            "Secondary Inner Grouping Variable (for X-axis Grouping):",
            choices = c("Auto Select" = "auto", "None" = "none", "Sex" = "SEX", "Age Group" = "AGE_GROUP", "Event" = "event_name", "Model" = "Model"),
            selected = "auto"
          ),
          hr(),
          p(class = "em-section-label", "Download Charts (PDF)"),
          div(
            style = "display: flex; flex-direction: column; gap: 8px;",
            downloadButton(ns("downloadExcessPlot"), "Download Excess Death Chart", class = "btn-default btn-sm"),
            downloadButton(ns("downloadPScorePlot"), "Download P-Score Chart", class = "btn-default btn-sm")
          )
        )
      ),
      column(
        9,
        div(
          class = "em-card",
          tabsetPanel(
            id = ns("plotTabs"),
            tabPanel(
              "Excess Deaths",
              br(),
              plotOutput(ns("excessPlot"), height = "580px")
            ),
            tabPanel(
              "P-Score",
              br(),
              plotOutput(ns("pscorePlot"), height = "580px")
            )
          )
        )
      )
    )
  )
}

plot_event_module_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$analysis_context <- renderText(em_context(rv))

    who_discrete_pal <- c("#0072B2", "#D97706", "#059669", "#DC2626", "#7C3AED", "#0284C7", "#EA580C", "#4F46E5")

    output$sex_filter_ui <- renderUI({
      req(rv$summary_by_event)
      unique_sex <- sort(unique(rv$summary_by_event$SEX), na.last = TRUE, decreasing = TRUE)
      default_sex <- if ("Total" %in% unique_sex) "Total" else unique_sex[1]
      em_check_filter(ns("selected_sex"), "Select Sex:", choices = unique_sex, selected = default_sex)
    })

    output$age_group_filter_ui <- renderUI({
      req(rv$summary_by_event)
      unique_age_group <- sort(unique(rv$summary_by_event$AGE_GROUP), na.last = TRUE, decreasing = TRUE)
      default_age <- if ("Total" %in% unique_age_group) "Total" else unique_age_group[1]
      em_check_filter(ns("selected_age_group"), "Select Age Group:", choices = unique_age_group, selected = default_age)
    })

    output$model_filter_ui <- renderUI({
      req(rv$summary_by_event)
      unique_models <- sort(unique(rv$summary_by_event$Model))
      em_check_filter(ns("selected_models"), "Select Models to Display:", choices = unique_models, selected = unique_models)
    })

    output$event_filter_ui <- renderUI({
      req(rv$summary_by_event)
      unique_events <- sort(unique(rv$summary_by_event$event_name))
      checkboxGroupInput(ns("selected_events"), em_label("Select Events:"), choices = unique_events, selected = unique_events)
    })

    observe({
      if (length(input$facet_variables) > 2) {
        updateCheckboxGroupInput(session, "facet_variables", selected = input$facet_variables[1:2])
      }
    })

    filtered_overall_data <- reactive({
      req(rv$summary_by_event, input$selected_sex, input$selected_age_group, input$selected_models)
      rv$summary_by_event %>%
        filter(
          SEX %in% input$selected_sex,
          AGE_GROUP %in% input$selected_age_group,
          Model %in% input$selected_models,
          event_name %in% input$selected_events
        )
    })

    all_group_vars <- reactive(c("SEX", "AGE_GROUP", "event_name", "Model"))

    get_facet_vars <- reactive({
      vars <- input$facet_variables
      if (length(vars) > 2) vars <- vars[1:2]
      vars
    })

    get_inner_group_vars <- reactive({
      setdiff(all_group_vars(), get_facet_vars())
    })

    get_primary_inner_group_var <- reactive({
      inner_vars <- get_inner_group_vars()
      if (length(inner_vars) == 0) return(NULL)
      if (!is.null(input$primary_group_var) && input$primary_group_var != "auto" && input$primary_group_var %in% inner_vars) {
        return(input$primary_group_var)
      }
      if ("Model" %in% inner_vars) return("Model")
      if ("SEX" %in% inner_vars) return("SEX")
      inner_vars[1]
    })

    get_secondary_inner_group_var <- reactive({
      inner_vars <- get_inner_group_vars()
      if (length(inner_vars) <= 1) return(NULL)
      if (!is.null(input$secondary_group_var) && input$secondary_group_var == "none") return(NULL)
      primary_var <- get_primary_inner_group_var()
      if (!is.null(input$secondary_group_var) && input$secondary_group_var != "auto" &&
          input$secondary_group_var %in% inner_vars && !identical(input$secondary_group_var, primary_var)) {
        return(input$secondary_group_var)
      }
      if (!is.null(primary_var)) {
        secondary_vars <- setdiff(inner_vars, primary_var)
        if (length(secondary_vars) > 0) return(secondary_vars[1])
      }
      NULL
    })

    style_event_ggplot <- function(p, fill_var, fill_label) {
      if (!is.null(fill_label)) {
        if (identical(fill_var, "Model") && exists("get_model_colors", mode = "function")) {
          p <- p + scale_fill_manual(name = fill_label, values = get_model_colors())
        } else {
          p <- p + scale_fill_manual(name = fill_label, values = rep(who_discrete_pal, 4))
        }
      }
      p +
        theme_minimal(base_size = 12.5) +
        theme(
          legend.position = "bottom",
          axis.text.x = element_text(angle = 30, hjust = 1, color = "#334155"),
          axis.text.y = element_text(color = "#334155"),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(color = "#F1F5F9"),
          strip.background = element_rect(fill = "#F8FAFC", color = "#E2E8F0"),
          strip.text = element_text(face = "bold", color = "#00205C"),
          plot.title = element_text(size = 15, face = "bold", color = "#00205C"),
          plot.subtitle = element_text(size = 11, color = "#64748B"),
          plot.caption = element_text(size = 9.5, color = "#64748B")
        )
    }

    create_excess_plot <- function(data) {
      if (is.null(data) || nrow(data) == 0) {
        return(ggplot() + annotate("text", x = 0.5, y = 0.5, label = em_tr("No data available for selected filters.")) + theme_void())
      }
      if (!"TOTAL_EXCESS" %in% names(data)) {
        return(ggplot() + annotate("text", x = 0.5, y = 0.5, label = em_tr("TOTAL_EXCESS column missing.")) + theme_void())
      }

      facet_vars <- get_facet_vars()
      primary_inner_var <- tryCatch(get_primary_inner_group_var(), error = function(e) NULL)
      secondary_inner_var <- tryCatch(get_secondary_inner_group_var(), error = function(e) NULL)

      has_ci <- "EXCESS_LOWER" %in% names(data) && "EXCESS_UPPER" %in% names(data)
      ci_caption <- if (has_ci) {
        if (is_cause_series(data)) em_tr("Note: Error bars show 95% count prediction intervals.") else em_tr("Note: Error bars represent 95% confidence intervals.")
      } else NULL

      x_label <- ""
      fill_label <- NULL

      if (!is.null(secondary_inner_var) && !is.null(primary_inner_var) &&
          secondary_inner_var %in% names(data) && primary_inner_var %in% names(data)) {
        data$interaction_group <- interaction(data[[secondary_inner_var]], sep = " - ")
        p <- ggplot(data, aes(x = interaction_group, y = TOTAL_EXCESS, fill = .data[[primary_inner_var]])) +
          geom_col(position = position_dodge(width = 0.85), width = 0.72, alpha = 0.88)
        x_label <- gsub("_", " ", secondary_inner_var)
        fill_label <- gsub("_", " ", em_tr(primary_inner_var))
      } else if (!is.null(primary_inner_var) && primary_inner_var %in% names(data)) {
        p <- ggplot(data, aes(x = .data[[primary_inner_var]], y = TOTAL_EXCESS, fill = .data[[primary_inner_var]])) +
          geom_col(position = position_dodge(width = 0.85), width = 0.68, alpha = 0.88)
        x_label <- gsub("_", " ", em_tr(primary_inner_var))
        fill_label <- gsub("_", " ", em_tr(primary_inner_var))
      } else {
        p <- ggplot(data, aes(x = factor(1), y = TOTAL_EXCESS)) +
          geom_col(width = 0.55, alpha = 0.88, fill = "#0072B2") +
          scale_x_discrete(labels = em_tr("Total"))
      }

      p <- p + geom_hline(yintercept = 0, linetype = "dashed", color = "#334155")

      if (has_ci) {
        p <- p + geom_errorbar(
          aes(ymin = EXCESS_LOWER, ymax = EXCESS_UPPER),
          position = position_dodge(width = 0.85), width = 0.22, color = "#334155", linewidth = 0.45
        )
      }

      p <- p +
        scale_y_continuous(labels = scales::number_format(big.mark = ",")) +
        labs(title = em_tr("Total Excess Deaths"), caption = ci_caption, x = x_label, y = em_tr("Total Excess Deaths"))
      if (is_cause_series(data)) p <- p + labs(subtitle = paste(data$COUNTRY[1], data$CAUSE[1], sep = " | "))
      p <- style_event_ggplot(p, primary_inner_var, fill_label)

      if (length(facet_vars) == 1 && facet_vars[1] %in% names(data)) {
        p <- p + facet_wrap(as.formula(paste("~", facet_vars)), scales = "free_y")
      } else if (length(facet_vars) == 2 && facet_vars[1] %in% names(data) && facet_vars[2] %in% names(data)) {
        p <- p + facet_grid(as.formula(paste(facet_vars[1], "~", facet_vars[2])), scales = "free_y")
      }
      p
    }

    create_pscore_plot <- function(data) {
      if (is.null(data) || nrow(data) == 0) {
        return(ggplot() + annotate("text", x = 0.5, y = 0.5, label = em_tr("No data available.")) + theme_void())
      }
      if (!"TOTAL_EXPECTED" %in% names(data) || !"TOTAL_EXCESS" %in% names(data)) {
        return(ggplot() + annotate("text", x = 0.5, y = 0.5, label = em_tr("Required columns missing for P-Score.")) + theme_void())
      }

      data <- data %>% filter(abs(TOTAL_EXPECTED) > 1e-6)
      if (nrow(data) == 0) {
        return(ggplot() + annotate("text", x = 0.5, y = 0.5, label = em_tr("No data with non-zero expected mortality.")) + theme_void())
      }

      data <- data %>% mutate(P_SCORE = (TOTAL_EXCESS / TOTAL_EXPECTED) * 100)

      facet_vars <- get_facet_vars()
      primary_inner_var <- tryCatch(get_primary_inner_group_var(), error = function(e) NULL)
      secondary_inner_var <- tryCatch(get_secondary_inner_group_var(), error = function(e) NULL)

      has_ci <- FALSE
      ci_caption <- NULL
      if (is_cause_series(data) && all(c("P_LOWER", "P_UPPER") %in% names(data))) {
        has_ci <- TRUE
        ci_caption <- em_tr("Note: Error bars show 95% P-score intervals based on expected-mean uncertainty.")
      } else if ("EXCESS_LOWER" %in% names(data) && "EXCESS_UPPER" %in% names(data)) {
        data <- data %>% mutate(
          P_LOWER = (EXCESS_LOWER / TOTAL_EXPECTED) * 100,
          P_UPPER = (EXCESS_UPPER / TOTAL_EXPECTED) * 100
        )
        has_ci <- TRUE
        ci_caption <- em_tr("Note: Error bars represent 95% confidence intervals for P-Score.")
      }

      x_label <- ""
      fill_label <- NULL

      if (!is.null(secondary_inner_var) && !is.null(primary_inner_var) &&
          secondary_inner_var %in% names(data) && primary_inner_var %in% names(data)) {
        data$interaction_group <- interaction(data[[secondary_inner_var]], sep = " - ")
        p <- ggplot(data, aes(x = interaction_group, y = P_SCORE, fill = .data[[primary_inner_var]])) +
          geom_col(position = position_dodge(width = 0.85), width = 0.72, alpha = 0.88)
        x_label <- gsub("_", " ", secondary_inner_var)
        fill_label <- gsub("_", " ", em_tr(primary_inner_var))
      } else if (!is.null(primary_inner_var) && primary_inner_var %in% names(data)) {
        p <- ggplot(data, aes(x = .data[[primary_inner_var]], y = P_SCORE, fill = .data[[primary_inner_var]])) +
          geom_col(position = position_dodge(width = 0.85), width = 0.68, alpha = 0.88)
        x_label <- gsub("_", " ", em_tr(primary_inner_var))
        fill_label <- gsub("_", " ", em_tr(primary_inner_var))
      } else {
        p <- ggplot(data, aes(x = factor(1), y = P_SCORE)) +
          geom_col(width = 0.55, alpha = 0.88, fill = "#0072B2") +
          scale_x_discrete(labels = em_tr("Total"))
      }

      p <- p + geom_hline(yintercept = 0, linetype = "dashed", color = "#334155")

      if (has_ci) {
        p <- p + geom_errorbar(
          aes(ymin = P_LOWER, ymax = P_UPPER),
          position = position_dodge(width = 0.85), width = 0.22, color = "#334155", linewidth = 0.45
        )
      }

      p <- p +
        scale_y_continuous(labels = scales::percent_format(scale = 1)) +
        labs(title = em_tr("Excess Death P-Score (%)"), caption = ci_caption, x = x_label, y = em_tr("P-Score"))
      if (is_cause_series(data)) p <- p + labs(subtitle = paste(data$COUNTRY[1], data$CAUSE[1], sep = " | "))
      p <- style_event_ggplot(p, primary_inner_var, fill_label)

      if (length(facet_vars) == 1 && facet_vars[1] %in% names(data)) {
        p <- p + facet_wrap(as.formula(paste("~", facet_vars)), scales = "free_y")
      } else if (length(facet_vars) == 2 && facet_vars[1] %in% names(data) && facet_vars[2] %in% names(data)) {
        p <- p + facet_grid(as.formula(paste(facet_vars[1], "~", facet_vars[2])), scales = "free_y")
      }
      p
    }

    output$excessPlot <- renderPlot({
      tryCatch(
        create_excess_plot(filtered_overall_data()),
        error = function(e) ggplot() + annotate("text", x = 0.5, y = 0.5, label = paste("Plot Error:", e$message)) + theme_void()
      )
    }, res = 108)

    output$pscorePlot <- renderPlot({
      tryCatch(
        create_pscore_plot(filtered_overall_data()),
        error = function(e) ggplot() + annotate("text", x = 0.5, y = 0.5, label = paste("Plot Error:", e$message)) + theme_void()
      )
    }, res = 108)

    output$downloadExcessPlot <- downloadHandler(
      filename = function() paste0("Excess_Death_Chart_", Sys.Date(), ".pdf"),
      content = function(file) {
        req(filtered_overall_data())
        ggsave(file, plot = create_excess_plot(filtered_overall_data()), device = em_pdf, width = 12, height = 8, units = "in")
      }
    )

    output$downloadPScorePlot <- downloadHandler(
      filename = function() paste0("P_Score_Chart_", Sys.Date(), ".pdf"),
      content = function(file) {
        req(filtered_overall_data())
        ggsave(file, plot = create_pscore_plot(filtered_overall_data()), device = em_pdf, width = 12, height = 8, units = "in")
      }
    )
  })
}
