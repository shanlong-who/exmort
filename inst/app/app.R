# app.R
library(DT)
library(openxlsx)
library(lubridate)
library(dplyr)
library(ggplot2)
library(scales)
library(plotly)
library(ggrepel)
library(readxl)
library(shinyjs)
library(RColorBrewer)

app_dir <- getwd()
data_dir <- file.path(app_dir, "data")

if (!dir.exists(data_dir)) {
  dir.create(data_dir, recursive = TRUE)
  message("Created data directory: ", data_dir)
}


# All application code is sourced into `app_env` -- the environment in which
# app.R itself is evaluated -- and never into the global environment. CRAN
# policy forbids packages from writing to .GlobalEnv, and every module file
# below therefore uses source_module() instead of a bare source().
app_env <- environment()
app_env$.sourced_modules <- character(0)

# Source a module file into `app_env`. Each file is sourced only once unless
# `force = TRUE`; several modules source their shared helpers themselves, so
# the bookkeeping avoids re-evaluating the same file a dozen times.
source_module <- function(path, force = FALSE) {
  if (!force && path %in% app_env$.sourced_modules) {
    return(invisible(FALSE))
  }
  app_env$.sourced_modules <- union(app_env$.sourced_modules, path)
  source(path, encoding = "UTF-8", local = app_env)
  invisible(TRUE)
}

source_module("modules/interface_language.R")
source_module("modules/utils.R")
source_module("modules/ACM_hist_new.R")
source_module("modules/ACM_his_tr.R")
source_module("modules/ACM_nb.R")
source_module("modules/ACM_quasipoisson.R")
source_module("modules/ACM_zip.R")
source_module("modules/data_process_module.R")
source_module("modules/model_run_module.R")
source_module("modules/model_summary_module.R")
source_module("modules/report_module.R")
source_module("modules/plot_prediction_module_new.R")
source_module("modules/plot_event_module_new.R")
source_module("modules/plot_total_module.R")
source_module("modules/about_module.R")
source_module("modules/major_updates_module.R")
source_module("modules/methods_module.R")
source_module("modules/help_resources_module.R")

ui <- navbarPage(
  title = div(
    class = "em-brand",
    tags$img(
      src = "WHO-WPRO_Logo_PMS_2925.png",
      alt = "WHO Western Pacific Region",
      class = "em-brand-logo"
    ),
    tags$span(class = "em-brand-divider"),
    div(
      class = "em-brand-text",
      tags$span(class = "em-brand-title", "Excess Mortality Calculator"),
      tags$span(class = "em-brand-sub", "All-Cause & Cause-Specific Surveillance")
    )
  ),
  id = "navbar",
  windowTitle = "WPRO All Cause Mortality and Excess Mortality Calculator (2025)",
  collapsible = TRUE,

  header = tagList(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
      em_language_head(),
      if (em_runs_in_browser()) tags$script(src = "report-download.js"),
      tags$script(HTML("
        Shiny.addCustomMessageHandler('navigateTab', function(tabName) {
          $('a[data-value=\"' + tabName + '\"]').click();
        });

        $(document).on('change', '.shiny-bound-input', function() {
          if (this.id.indexOf('tabsetpanel') !== -1) {
            Shiny.setInputValue(this.id + '_changed', new Date().getTime());
          }
        });
      "))
    ),
    tags$span(id = "em-window-title", hidden = "hidden", "WPRO All Cause Mortality and Excess Mortality Calculator (2025)"),
    em_language_control(),
    tags$script(HTML("
      (function() {
        var langCtrl = document.getElementById('em-language-control');
        var navCollapse = document.querySelector('.navbar .navbar-collapse') || document.querySelector('.navbar .container-fluid');
        if (langCtrl && navCollapse) {
          navCollapse.appendChild(langCtrl);
        }
      })();
    ")),
    div(class = "em-context-bar-wrap", uiOutput("global_context_bar"))
  ),

  tabPanel("Overview", about_module_ui("about_mod"), value = "tab1"),
  tabPanel(
    "1. Data",
    value = "Data",
    useShinyjs(),
    data_process_module_ui("data_process_mod")
  ),
  tabPanel("2. Model", model_run_module_ui("model_run_mod"), value = "tab3"),
  tabPanel("3. Tables", model_summary_module_ui("model_summary_mod"), value = "tab4"),
  tabPanel(
    "4. Plots",
    value = "tab6",
    fluidRow(
      column(
        12,
        conditionalPanel(
          condition = "!output.has_merged_data",
          div(
            class = "em-empty-state",
            div(class = "em-empty-icon", icon("database")),
            h3("Data is not ready. Please process data first..."),
            p("Import an Excel mortality workbook or load a built-in country dataset to unlock visualizations."),
            actionButton("goto_data_tab", "Go to Data tab", class = "btn-primary")
          )
        ),
        conditionalPanel(
          condition = "output.has_merged_data && !output.has_prediction_data",
          div(
            class = "em-empty-state",
            div(class = "em-empty-icon", icon("sliders")),
            h3("Expected Death Data is not ready. Please run model first..."),
            p("Configure subgroups and fit at least one baseline model to compare recorded vs. expected mortality."),
            actionButton("goto_model_tab", "Go to Model tab", class = "btn-primary")
          )
        ),
        conditionalPanel(
          condition = "output.has_merged_data && output.has_prediction_data",
          tabsetPanel(
            id = "plottabs",
            tabPanel(
              "Model prediction results",
              plot_prediction_module_ui("plot_prediction_mod")
            ),
            tabPanel(
              "Event-specific excess mortality",
              plot_event_module_ui("plot_event_mod")
            ),
            tabPanel(
              "Total excess mortality",
              plot_total_module_ui("plot_total_mod")
            )
          )
        )
      )
    )
  ),
  tabPanel("5. Report", report_module_ui("report_mod"), value = "tab5"),
  tabPanel("Methods", methods_module_ui("methods_mod"), value = "Methods"),
  tabPanel("Help and Resources", help_resources_module_ui("help_resources_mod"), value = "Help and Resources")
)

ui <- em_ui(ui)

server <- function(input, output, session) {
  session$userData$em_language <- reactive(input$ui_language)


  rv <- reactiveValues(
    acm_data = NULL,
    acm_rawdata = NULL,
    acm_temp = NULL,
    data_description = NULL,
    merged_data = NULL,
    event_data = NULL,
    sheet_name = NULL,
    merged_data_ext = NULL,
    total_prediction = NULL,
    plot_time_data = NULL,
    model_aic = NULL,
    summary_by_event = NULL,
    overall_summary = NULL
  )

  # Global Context & Workflow Status Bar
  output$global_context_bar <- renderUI({
    has_data <- !is.null(rv$merged_data) && nrow(rv$merged_data) > 0
    has_models <- !is.null(rv$overall_summary) && nrow(rv$overall_summary) > 0

    if (!has_data) {
      return(div(
        class = "em-context-bar",
        div(
          class = "em-step-hint",
          span(class = "em-step-dot", "1"),
          span(em_label("Workflow: Select or upload mortality data -> Fit baseline models -> Compare excess mortality & export report."))
        ),
        div(
          class = "em-context-actions",
          actionButton("ctx_goto_data", em_label("Open Data Workspace"), class = "btn-default btn-xs")
        )
      ))
    }

    df <- rv$merged_data
    country_lbl <- if (!is.null(rv$selected_country)) rv$selected_country else df$COUNTRY[1]
    cause_lbl <- if (!is.null(rv$selected_cause)) rv$selected_cause else df$CAUSE[1]
    freq_lbl <- if ("WM_IDENTIFIER" %in% names(df) && length(df$WM_IDENTIFIER) > 0) em_tr(df$WM_IDENTIFIER[1]) else ""
    yr_span <- sprintf("%d–%d", min(df$YEAR, na.rm = TRUE), max(df$YEAR, na.rm = TRUE))
    n_base <- length(unique(period_date(df[df$event_index %in% "0", , drop = FALSE])))

    model_chip <- if (has_models) {
      n_mod <- length(unique(rv$overall_summary$Model))
      span(
        class = "em-chip em-chip-success",
        icon("check-circle"),
        sprintf(em_tr("%d model(s) fitted"), n_mod)
      )
    } else {
      span(
        class = "em-chip em-chip-warn",
        icon("clock"),
        em_label("Models not run yet")
      )
    }

    next_btn <- if (!has_models) {
      actionButton("ctx_goto_model", em_label("Run Models ->"), class = "btn-primary btn-xs")
    } else {
      tagList(
        actionButton("ctx_goto_plots", em_label("View Plots"), class = "btn-primary btn-xs"),
        actionButton("ctx_goto_report", em_label("Export Report"), class = "btn-default btn-xs")
      )
    }

    div(
      class = "em-context-bar",
      div(
        class = "em-context-pills",
        span(class = "em-chip em-chip-primary", icon("globe"), strong(em_tr(country_lbl))),
        span(class = "em-chip", icon("heartbeat"), strong(em_tr(cause_lbl))),
        span(class = "em-chip", icon("calendar"), paste0(yr_span, " · ", freq_lbl, " (", n_base, " ", em_tr("baseline periods"), ")")),
        model_chip
      ),
      div(class = "em-context-actions", next_btn)
    )
  })

  observeEvent(input$ctx_goto_data, {
    updateNavbarPage(session, "navbar", selected = "Data")
  })
  observeEvent(input$ctx_goto_model, {
    updateNavbarPage(session, "navbar", selected = "tab3")
  })
  observeEvent(input$ctx_goto_plots, {
    updateNavbarPage(session, "navbar", selected = "tab6")
  })
  observeEvent(input$ctx_goto_report, {
    updateNavbarPage(session, "navbar", selected = "tab5")
  })

  about_module_server("about_mod", rv)
  data_process_module_server("data_process_mod", rv)

  observe({
    rv$merged_data_ext <- if (is.null(rv$merged_data)) NULL else prepare_mortality_model_input(rv$merged_data)
  })

  model_results <- model_run_module_server("model_run_mod", rv)

  observe({
    req(model_results$model_results())
    results <- model_results$model_results()
    if (!is.null(results)) {
      message("Model results updated successfully")
    }
  })

  model_summary_module_server("model_summary_mod", rv)
  report_module_server("report_mod", rv)

  plot_prediction_module_server("plot_prediction_mod", rv)
  plot_event_module_server("plot_event_mod", rv)
  plot_total_module_server("plot_total_mod", rv)

  methods_module_server("methods_mod", rv)
  help_resources_module_server("help_resources_mod", rv)

  output$has_merged_data <- reactive({
    !is.null(rv$merged_data)
  })
  outputOptions(output, "has_merged_data", suspendWhenHidden = FALSE)

  output$has_prediction_data <- reactive({
    is.data.frame(rv$total_prediction) && nrow(rv$total_prediction) > 0L
  })
  outputOptions(output, "has_prediction_data", suspendWhenHidden = FALSE)

  observeEvent(input$goto_data_tab, {
    updateNavbarPage(session, "navbar", selected = "Data")
  })

  observeEvent(input$goto_model_tab, {
    updateNavbarPage(session, "navbar", selected = "tab3")
  })
}

shinyApp(ui = ui, server = server)
