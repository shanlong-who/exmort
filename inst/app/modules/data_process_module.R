if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")
library(shiny)
library(DT)
library(openxlsx)
library(lubridate)
library(dplyr)
library(shinyjs)
library(zoo)

source_module("modules/utils.R")
source_module("modules/data_validation.R")
source_module("modules/cause_data.R")
source_module("modules/analysis_design.R")

country_catalog_ui <- function(id) {
  catalog <- wpr_app_catalog()
  tags$div(id = id, style = "max-height: 26rem; overflow: auto;",
    tags$table(class = "table table-condensed",
      tags$thead(tags$tr(lapply(c("Country", "Collection", "Verified coverage", "Source"),
        function(label) tags$th(em_label(label))))),
      tags$tbody(lapply(seq_len(nrow(catalog)), function(i) {
        row <- catalog[i, ]
        dates <- if (is.na(row$First)) em_label("No verified monthly series") else paste(row$First, row$Last, sep = " – ")
        tags$tr(tags$td(row$Country), tags$td(em_label(row$Collection)), tags$td(dates),
                tags$td(tags$a(href = row$Source, target = "_blank", rel = "noopener noreferrer", em_label("Source"))))
      }))))
}

data_process_module_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    tags$head(
      tags$style(HTML("
        .dt-buttons { margin-bottom: 10px; }
        .download-btn { margin-top: 12px; }
      "))
    ),
    fluidRow(
      # Left Configuration Column (4 cols)
      column(
        4,
        div(
          class = "em-card",
          div(
            class = "em-card-header",
            div(
              h3(class = "em-card-title", icon("database"), "1. Data Source"),
              p(class = "em-card-subtitle", "Upload a WHO Excel workbook or load an official built-in dataset.")
            )
          ),
          selectInput(
            ns("filetype"),
            label = "Open a data set",
            choices = c(
              "Built-in example data" = 2,
              "Excel spreadsheet (*.xls or *.xlsx)" = 1
            ),
            selected = 2
          ),
          conditionalPanel(
            condition = paste0("input['", ns("filetype"), "'] == 1"),
            fileInput(ns("rawdatafile"), label = "Upload Excel file (.xls / .xlsx)", accept = c(".xls", ".xlsx")),
            uiOutput(ns("selectsheet")),
            uiOutput(ns("selecteventsheet")),
            actionButton(ns("loadEvents"), "Merge Mortality/Events Data", icon = icon("check"), class = "btn-primary btn-block"),
            div(id = ns("progress_upload"), style = "color: #007EB8; font-weight: 600; margin-top: 10px;")
          ),
          conditionalPanel(
            condition = paste0("input['", ns("filetype"), "'] == 2"),
            radioButtons(ns("dataset_collection"), "Data collection",
              choices = c("COVID-19 baseline datasets" = "Default",
                          "Supplementary data" = "Supplementary",
                          "Earlier examples and cause-specific data" = "examples"),
              selected = "Default"),
            selectizeInput(
              ns("samplecountry"),
              label = "Choose a country",
              choices = c("Choose a dataset" = "", names(builtin_mortality_registry("Default")))
            ),
            tags$details(tags$summary(em_label("Sources for all 28 countries")),
                        country_catalog_ui(ns("country_catalog"))),
            uiOutput(ns("selectbuiltinsheet")),
            uiOutput(ns("selectbuiltineventsheet")),
            actionButton(ns("loadBuiltinEvents"), "Merge Built-in Data", icon = icon("play"), class = "btn-primary btn-block"),
            div(id = ns("progress_builtin"), style = "color: #007EB8; font-weight: 600; margin-top: 10px;")
          ),
          uiOutput(ns("analysis_selection"))
        ),

        # Collapsible Templates Card
        tags$details(
          class = "em-accordion",
          tags$summary(span(icon("file-excel", style = "color:#059669; margin-right:8px;"), "Download Standardized Excel Templates")),
          div(
            class = "em-accordion-body",
            p(
              style = "font-size: 12.5px; color: #475569;",
              "Please upload a *.xls or *.xlsx file following the WHO standardized template."
            ),
            selectizeInput(
              ns("template_country"),
              label = "Download a template:",
              choices = c(
                "Choose a template" = "",
                "Generic Monthly template",
                "Generic Weekly template",
                "Cause-specific monthly template",
                "Australia (empty template)",
                "Philippines (empty template)",
                "French Polynesia (empty template)",
                "Australia (example workbook)" = "Australia (filled up to August 2020)",
                "Japan (example workbook)" = "Japan (filled up to August 2020)",
                "Republic of Korea (example workbook)" = "Republic of Korea (filled up to August 2020)",
                "New Zealand (example workbook)" = "New Zealand (filled up to August 2020)",
                "Philippines (example workbook)" = "Philippines (filled up to August 2020)"
              )
            ),
            downloadButton(ns("download_templates"), "Download template", class = "btn-default btn-block")
          )
        )
      ),

      # Right Inspection, Timeline & Data Explorer Column (8 cols)
      column(
        8,
        uiOutput(ns("design_ui")),
        uiOutput(ns("data_overview_panel")),

        # Online Interactive Event Editor (shown once data is loaded)
        uiOutput(ns("online_event_editor_ui")),

        # Data Tables Card
        div(
          class = "em-card",
          div(
            class = "em-card-header",
            div(
              h3(class = "em-card-title", icon("table"), "View Data"),
              p(class = "em-card-subtitle", "The table shows the selected country and cause. Counts of zero are retained. Missing counts remain blank.")
            )
          ),
          tabsetPanel(
            id = ns("datatabs"),
            tabPanel(
              "Merged Data Table",
              br(),
              DTOutput(ns("ACM_table"), width = "100%"),
              div(
                class = "download-btn",
                downloadButton(ns("downloadMergedData"), "Download selected series", class = "btn-default btn-sm")
              )
            ),
            tabPanel(
              "Events Data",
              br(),
              DTOutput(ns("events_table"), width = "100%"),
              div(
                class = "download-btn",
                downloadButton(ns("downloadEventsData"), "Download Full Data", class = "btn-default btn-sm")
              )
            ),
            tabPanel(
              "Raw Mortality Data",
              br(),
              DTOutput(ns("raw_mortality_table"), width = "100%"),
              div(
                class = "download-btn",
                downloadButton(ns("downloadRawData"), "Download Full Data", class = "btn-default btn-sm")
              )
            ),
            tabPanel(
              "Data Summary",
              br(),
              verbatimTextOutput(ns("ACMsum"))
            )
          )
        )
      )
    )
  )
}

data_process_module_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observeEvent(input$dataset_collection, {
      choices <- names(builtin_mortality_registry(input$dataset_collection))
      selected <- input$samplecountry
      if (!isTRUE(selected %in% choices)) selected <- ""
      updateSelectizeInput(session, "samplecountry",
        choices = c(stats::setNames("", em_tr("Choose a dataset")), choices), selected = selected)
    })

    data <- reactiveValues(
      acm_rawdata = NULL,
      acm_data = NULL,
      event_data = NULL,
      original_event_data = NULL,
      merged_data = NULL,
      data_description = NULL
    )

    selected_mortality <- reactive({
      req(data$merged_data)
      all_data <- data$merged_data
      countries <- unique(all_data$COUNTRY)
      country <- if (isTRUE(input$selected_country %in% countries)) input$selected_country else countries[1]
      country_data <- all_data[all_data$COUNTRY == country, , drop = FALSE]
      causes <- unique(country_data$CAUSE)
      preferred <- if ("Total" %in% causes) "Total" else causes[1]
      cause <- if (isTRUE(input$selected_cause %in% causes)) input$selected_cause else preferred
      country_data[country_data$CAUSE == cause, , drop = FALSE]
    })

    limits <- reactiveVal(NULL)
    active <- reactive({
      x <- selected_mortality()
      l <- limits()
      tryCatch(design_series(x, l$start, l$end, l$exclude), error = function(e) {
        x$event_index[] <- NA_character_
        attr(x, "issue") <- conditionMessage(e)
        x
      })
    })
    output$design_ui <- renderUI({
      req(data$merged_data)
      x <- selected_mortality()
      l <- limits()
      events <- x[x$event_index != "0", , drop = FALSE]
      if (!nrow(events)) return(div(class = "alert alert-warning", em_tr("No observed period overlaps the event.")))
      earliest <- min(period_date(x))
      first <- min(period_date(events))
      end <- max(period_end(events))
      tagList(div(class = "em-card em-design",
        if (identical(validation_state()$ok, FALSE)) div(class = "alert alert-warning", em_label("Replacement failed. The previous validated workbook is still active.")),
        h3(class = "em-card-title", em_label("Analysis settings")),
        if (any(grepl("Example holdout", events$event_name, fixed = TRUE)))
          div(class = "alert alert-warning", em_label("Demonstration only. The last year is a sample event. Confirm the dates before interpreting results.")),
        div(class = "em-review-actions",
          actionButton(ns("covid"), em_label("Use COVID-19 preset"), icon = icon("calendar"), class = "btn-primary"),
          actionButton(ns("reset_design"), em_label("Restore workbook"), class = "btn-default")),
        p(em_label("COVID-19 uses available 2015–2019 history and 2020–2022 observations. Edit dates for other events.")),
        div(class = "em-date-grid",
          dateRangeInput(ns("base_range"), em_label("Baseline period"), start = if (is.null(l$start)) earliest else l$start,
            end = if (is.null(l$end)) first - 1 else l$end, separator = " – ", width = "100%"),
          dateRangeInput(ns("target_range"), em_label("Single event period"), start = first,
            end = end, separator = " – ", width = "100%")),
        textInput(ns("target_name"), em_label("Event name"), value = if (length(unique(events$event_index)) == 1) events$event_name[1] else "Event"),
        checkboxInput(ns("omit_dates"), em_label("Exclude a baseline interval"), !is.null(l$exclude)),
        conditionalPanel("input.omit_dates", ns = ns,
          dateRangeInput(ns("exclude_range"), em_label("Excluded period"), start = if (is.null(l$exclude)) earliest else l$exclude[1],
            end = if (is.null(l$exclude)) earliest else l$exclude[2])),
        div(class = "em-review-actions",
          actionButton(ns("apply_design"), em_label("Apply dates and replace events"), class = "btn-primary"),
          actionButton(ns("apply_baseline"), em_label("Apply baseline only"), class = "btn-default")),
        p(em_label("Apply changes before fitting. Baseline dates select period starts. Events include each overlapping period.")),
        uiOutput(ns("readiness"))))
    })
    output$readiness <- renderUI({
      x <- active()
      if (!is.null(attr(x, "issue"))) return(div(class = "alert alert-danger", em_tr(attr(x, "issue"))))
      b <- x[x$event_index %in% "0", , drop = FALSE]
      event <- x[!is.na(x$event_index) & x$event_index != "0", , drop = FALSE]
      excluded <- x[is.na(x$event_index), , drop = FALSE]
      fmt <- function(z) paste(window_label(z), "·", length(unique(period_date(z))), em_tr("Periods"))
      fields <- list(
        "Baseline period" = fmt(b),
        "Event period" = paste(vapply(split(event, event$event_index), fmt, character(1)), collapse = " / "),
        "Excluded periods" = if (nrow(excluded)) {
          dates <- sort(unique(period_date(x)))
          i <- sort(unique(match(period_date(excluded), dates)))
          paste(vapply(split(i, cumsum(c(TRUE, diff(i) > 1))), function(j)
            window_label(excluded[period_date(excluded) %in% dates[j], , drop = FALSE]), character(1)), collapse = " / ")
        } else "—")
      div(class = "em-design-summary", strong(em_label("Active analysis windows")),
          lapply(names(fields), function(k) div(tags$b(em_label(k)), span(fields[[k]]))))
    })
    apply_dates <- function(covid = FALSE, only_base = FALSE) {
      tryCatch({
        x <- selected_mortality()
        range <- if (covid) as.Date(c("2015-01-01","2019-12-31")) else req(input$base_range)
        target <- if (covid) as.Date(c("2020-01-01","2022-12-31")) else req(input$target_range)
        omitted <- if (!covid && isTRUE(input$omit_dates)) req(input$exclude_range)
        for (v in list(range, target, omitted)) if (length(v) && (length(v) != 2 || anyNA(v) || v[1] > v[2]))
          stop("Check the date ranges.")
        if (!only_base) {
          label <- if (covid) "COVID-19" else trimws(input$target_name)
          if (!nzchar(label)) label <- "Event"
          target[1] <- max(target[1], min(period_date(x)))
          target[2] <- min(target[2], max(period_end(x)))
          if (target[1] > target[2]) stop("No observed period overlaps the event.")
          event <- data.frame(event_name = label, start_date = target[1], end_date = target[2])
          merged <- mergeEventsData(data$acm_data, event)
          x <- merged[merged$COUNTRY == x$COUNTRY[1] & merged$CAUSE == x$CAUSE[1], , drop = FALSE]
        }
        if (covid) range[2] <- min(range[2], min(period_date(x)[x$event_index != "0"]) - 1)
        design_series(x, range[1], range[2], omitted)
        if (!only_base) {
          data$event_data <- event
          data$merged_data <- merged
        }
        limits(list(start = range[1], end = range[2], exclude = omitted))
        clear_mortality_results(rv)
      }, error = function(e) showNotification(em_tr(conditionMessage(e)), type = "error", duration = 10))
    }
    observeEvent(input$covid, apply_dates(TRUE))
    observeEvent(input$apply_design, apply_dates())
    observeEvent(input$apply_baseline, apply_dates(only_base = TRUE))
    observeEvent(input$reset_design, {
      limits(NULL)
      apply_custom_events(data$original_event_data)
    })

    validation_state <- reactiveVal(NULL)

    output$analysis_selection <- renderUI({
      req(data$merged_data)
      countries <- unique(data$merged_data$COUNTRY)
      country <- if (isTRUE(input$selected_country %in% countries)) input$selected_country else countries[1]
      causes <- unique(data$merged_data$CAUSE[data$merged_data$COUNTRY == country])
      selected <- if (isTRUE(input$selected_cause %in% causes)) input$selected_cause else if ("Total" %in% causes) "Total" else causes[1]
      tagList(
        tags$hr(),
        p(class = "em-section-label", em_label("2. Analysis Scope")),
        selectInput(ns("selected_country"), em_label("Country"), countries, selected = country),
        selectizeInput(ns("selected_cause"), em_label("Cause of death"), causes, selected = selected),
        helpText(em_label("One country and one cause are analysed at a time. Changing either selection clears the previous results.")),
        div(class = "em-banner-info", textOutput(ns("selection_coverage"))),
        if (!is.null(data$source_note) && nzchar(data$source_note)) helpText(data$source_note)
      )
    })

    output$selection_coverage <- renderText({
      selected <- active()
      missing <- sum(is.na(selected$NO_DEATHS))
      selected <- selected[!duplicated(period_date(selected)), , drop = FALSE]
      baseline <- selected[selected$event_index %in% "0", , drop = FALSE]
      summary <- sprintf(
        em_tr("%d-%d; %d periods; %d missing counts; %d baseline periods."),
        min(selected$YEAR), max(selected$YEAR), nrow(selected), missing, nrow(baseline)
      )
      if (nrow(baseline) < 24 && any(selected$CAUSE != "Total")) {
        summary <- paste(summary, em_tr("Cause-specific modelling needs at least two complete baseline years. You can inspect and download these data."))
      }
      summary
    })

    # Live Data Health KPI Cards + Visual Baseline/Event Timeline Ribbon
    output$data_overview_panel <- renderUI({
      if (is.null(data$merged_data)) {
        return(div(
          class = "em-card",
          style = "text-align: center; padding: 32px 24px;",
          div(class = "em-empty-icon", icon("folder-open")),
          h3(style = "margin: 0 0 8px; font-size: 18px;", em_label("Ready to Load Mortality Data")),
          p(
            style = "color: #64748B; max-width: 520px; margin: 0 auto 18px;",
            em_label("Select a built-in WHO WPRO dataset on the left (or upload your own Excel workbook) and click Merge to inspect baseline readiness and event windows.")
          )
        ))
      }

      sel <- active()
      # Prefer national/total subgroup for timeline & death KPI so multi-stratum series don't double-count
      tl_df <- sel
      for (field in c("SEX","AGE_GROUP")) {
        choices <- unique(tl_df[[field]])
        target <- c(grep("^(total|all ages)", choices, value = TRUE, ignore.case = TRUE), choices)[1]
        tl_df <- tl_df[tl_df[[field]] == target, , drop = FALSE]
      }
      if ("AREA" %in% names(tl_df) && "National level" %in% tl_df$AREA) {
        tl_df <- tl_df[tl_df$AREA == "National level", , drop = FALSE]
      } else if ("AREA" %in% names(tl_df)) {
        tl_df <- tl_df[tl_df$AREA == tl_df$AREA[1], , drop = FALSE]
      }
      tl_df <- tl_df[order(tl_df$YEAR, tl_df$PERIOD), , drop = FALSE]

      yr_range <- sprintf("%d – %d", min(sel$YEAR, na.rm = TRUE), max(sel$YEAR, na.rm = TRUE))
      freq_txt <- if ("WM_IDENTIFIER" %in% names(sel)) em_tr(sel$WM_IDENTIFIER[1]) else ""
      n_periods <- nrow(tl_df)
      n_base <- sum(tl_df$event_index == "0" & !is.na(tl_df$NO_DEATHS), na.rm = TRUE)
      n_miss <- sum(is.na(tl_df$NO_DEATHS))
      total_deaths <- if (all(is.na(tl_df$NO_DEATHS))) "N/A" else format(round(sum(tl_df$NO_DEATHS, na.rm = TRUE)), big.mark = ",")
      n_events <- length(unique(tl_df$event_name[!is.na(tl_df$event_index) & tl_df$event_index != "0"]))

      base_ok <- n_base >= if (sel$WM_IDENTIFIER[1] == "Week") 104 else 24

      # Build visual timeline segments
      segs <- lapply(seq_len(nrow(tl_df)), function(i) {
        r <- tl_df[i, ]
        cls <- if (is.na(r$NO_DEATHS)) {
          "em-tl-seg em-tl-missing"
        } else if (is.na(r$event_index)) {
          "em-tl-seg em-tl-excluded"
        } else if (!is.na(r$event_index) && r$event_index != "0") {
          "em-tl-seg em-tl-event"
        } else {
          "em-tl-seg em-tl-baseline"
        }
        tip <- sprintf(
          "%d-%02d | %s | Deaths: %s",
          r$YEAR, r$PERIOD,
          if (is.na(r$event_index)) "Excluded" else if (r$event_index != "0") r$event_name else "Baseline",
          ifelse(is.na(r$NO_DEATHS), "Missing", format(r$NO_DEATHS, big.mark = ","))
        )
        tags$div(class = cls, title = tip)
      })

      tagList(
        div(
          class = "em-kpi-grid",
          div(
            class = "em-kpi-card kpi-navy",
            div(class = "em-kpi-label", em_label("Coverage & Frequency"), icon("calendar-alt")),
            div(class = "em-kpi-value", yr_range),
            div(class = "em-kpi-meta", paste0(freq_txt, " · ", n_periods, " ", em_tr("Periods")))
          ),
          div(
            class = paste("em-kpi-card", if (base_ok) "kpi-ok" else "kpi-warn"),
            div(class = "em-kpi-label", em_label("Baseline Periods"), icon("check-circle")),
            div(class = paste("em-kpi-value", if (base_ok) "val-ok" else ""), n_base),
            div(class = "em-kpi-meta", paste0(n_events, " ", em_tr("Events annotated")))
          ),
          div(
            class = "em-kpi-card",
            div(class = "em-kpi-label", em_label("Recorded deaths · full series"), icon("users")),
            div(class = "em-kpi-value", total_deaths),
            div(class = "em-kpi-meta", paste(sel$COUNTRY[1], tl_df$SEX[1], tl_df$AGE_GROUP[1], sep = " · "))
          ),
          div(
            class = paste("em-kpi-card", if (n_miss == 0) "kpi-ok" else "kpi-warn"),
            div(class = "em-kpi-label", em_label("Missing death counts"), icon("clipboard-check")),
            div(class = "em-kpi-value", n_miss),
            div(class = "em-kpi-meta", if (n_miss == 0) em_label("Complete series") else em_label("Blank values retained as NA"))
          )
        ),
        div(
          class = "em-card",
          div(
            class = "em-card-header",
            div(
              h3(class = "em-card-title", icon("stream"), em_label("Series Timeline: Baseline vs. Event Windows")),
              p(class = "em-card-subtitle", em_label("Hover over any period block to inspect date, assignment, and recorded death count."))
            ),
            actionButton(ns("proceed_to_model"), em_label("Proceed to Model Selection ->"), class = "btn-primary btn-sm")
          ),
          div(
            class = "em-timeline-wrap",
            div(class = "em-timeline-track", segs),
            div(
              class = "em-timeline-legend",
              div(
                class = "em-legend-items",
                span(span(class = "em-legend-dot", style = "background:#0284C7;"), em_label("Baseline (Training)")),
                span(span(class = "em-legend-dot", style = "background:#EA580C;"), em_label("Event Analysis Period")),
                span(span(class = "em-legend-dot", style = "background:#ddd6fe;"), em_label("Excluded periods")),
                span(span(class = "em-legend-dot", style = "background:#94A3B8;"), em_label("Missing Count (NA)"))
              ),
              span(sprintf("%d → %d", min(tl_df$YEAR, na.rm = TRUE), max(tl_df$YEAR, na.rm = TRUE)))
            )
          )
        )
      )
    })

    # Online Event Window Quick Editor (no need to leave browser to adjust event dates!)
    output$online_event_editor_ui <- renderUI({
      req(data$acm_data)
      tags$details(
        class = "em-accordion",
        tags$summary(span(icon("calendar-plus", style = "color:#009ADE; margin-right:8px;"), em_label("Customize Event Periods Online (Sensitivity Analysis)"))),
        div(
          class = "em-accordion-body",
          p(
            style = "font-size: 12.5px; color: #475569; margin-bottom: 12px;",
            em_label("Add or replace incident periods directly in the browser without editing the Excel file. Periods outside event windows with observed counts before events serve as the baseline.")
          ),
          fluidRow(
            column(4, textInput(ns("new_ev_name"), em_label("Event Name"), placeholder = "e.g. 2022 Winter Wave")),
            column(4, dateInput(ns("new_ev_start"), em_label("Start Date"), value = "2020-01-01")),
            column(4, dateInput(ns("new_ev_end"), em_label("End Date"), value = "2022-12-31"))
          ),
          div(
            style = "display: flex; gap: 8px; flex-wrap: wrap;",
            actionButton(ns("btn_add_event"), em_label("Add Event Window"), icon = icon("plus"), class = "btn-primary btn-sm"),
            actionButton(ns("btn_replace_events"), em_label("Use Only This Event"), icon = icon("sync"), class = "btn-default btn-sm"),
            actionButton(ns("btn_reset_events"), em_label("Reset to Workbook Events"), icon = icon("undo"), class = "btn-default btn-sm")
          )
        )
      )
    })

    apply_custom_events <- function(new_ev_df) {
      tryCatch({
        validation_msg <- validate_uploaded_data(data$acm_data, new_ev_df)
        if (!is.null(validation_msg)) stop(validation_msg, call. = FALSE)
        merged <- mergeEventsData(data$acm_data, new_ev_df)
        data$event_data <- new_ev_df
        data$merged_data <- merged
        clear_mortality_results(rv)
        showNotification(em_tr("Data merged successfully!"), type = "message", duration = 4)
      }, error = function(e) {
        showNotification(em_tr(conditionMessage(e)), type = "error", duration = 10)
      })
    }

    observeEvent(input$btn_add_event, {
      req(data$acm_data, data$event_data, input$new_ev_start, input$new_ev_end)
      nm <- trimws(input$new_ev_name %||% "")
      if (!nzchar(nm)) nm <- paste0("Event ", nrow(data$event_data) + 1L)
      if (as.Date(input$new_ev_end) < as.Date(input$new_ev_start)) {
        showNotification(em_tr("Event end date must be on or after start date."), type = "error")
        return()
      }
      cur <- data$event_data
      new_row <- cur[1, , drop = FALSE]
      new_row[] <- NA
      if ("event_name" %in% names(new_row)) new_row$event_name <- nm
      if ("start_date" %in% names(new_row)) new_row$start_date <- as.Date(input$new_ev_start)
      if ("end_date" %in% names(new_row)) new_row$end_date <- as.Date(input$new_ev_end)
      if ("event_index" %in% names(new_row)) new_row$event_index <- as.character(nrow(cur) + 1L)
      updated <- dplyr::bind_rows(
        dplyr::mutate(cur, across(any_of(c("start_date", "end_date")), as.Date)),
        new_row
      )
      apply_custom_events(updated)
    })

    observeEvent(input$btn_replace_events, {
      req(data$acm_data, input$new_ev_start, input$new_ev_end)
      nm <- trimws(input$new_ev_name %||% "")
      if (!nzchar(nm)) nm <- "Analysis Period"
      if (as.Date(input$new_ev_end) < as.Date(input$new_ev_start)) {
        showNotification(em_tr("Event end date must be on or after start date."), type = "error")
        return()
      }
      single_ev <- data.frame(
        event_name = nm,
        start_date = as.Date(input$new_ev_start),
        end_date = as.Date(input$new_ev_end),
        event_index = "1",
        stringsAsFactors = FALSE
      )
      apply_custom_events(single_ev)
    })

    observeEvent(input$btn_reset_events, {
      req(data$acm_data, data$original_event_data)
      apply_custom_events(data$original_event_data)
    })

    observeEvent(input$proceed_to_model, {
      session$sendCustomMessage("navigateTab", "tab3")
    })

    observeEvent(active(), {
      clear_mortality_results(rv)
      rv$selected_country <- selected_mortality()$COUNTRY[1]
      rv$selected_cause <- selected_mortality()$CAUSE[1]
    }, ignoreNULL = TRUE)

    observe({
      rv$display_source <- data$display_source
      rv$acm_rawdata <- data$acm_rawdata
      rv$acm_data <- data$acm_data
      rv$event_data <- data$event_data
      rv$source_note <- data$source_note
      rv$merged_data <- if (is.null(data$merged_data)) NULL else active()
      rv$data_description <- if (is.null(data$merged_data)) data$data_description else
        paste(data$data_description, "-", selected_mortality()$COUNTRY[1], "-", selected_mortality()$CAUSE[1])
    })

    output$selectsheet <- renderUI({
      req(input$rawdatafile)
      sheets <- mortality_sheet_names(input$rawdatafile$datapath)
      selected_sheet <- ifelse("National level" %in% sheets, "National level", sheets[1])
      selectInput(ns("sheetname"), em_label("Select mortality data sheet"), choices = sheets, selected = selected_sheet)
    })

    output$selecteventsheet <- renderUI({
      req(input$rawdatafile, input$sheetname)
      sheets <- readxl::excel_sheets(input$rawdatafile$datapath)
      event_sheets <- setdiff(sheets, input$sheetname)
      selected_event_sheets <- ifelse("events" %in% sheets, "events", event_sheets)
      selectInput(ns("eventsheetname"), em_label("Select events data sheet"), choices = selected_event_sheets)
    })

    output$selectbuiltinsheet <- renderUI({
      req(input$samplecountry)
      file_path <- builtin_mortality_path(input$samplecountry)
      if (file.exists(file_path)) {
        sheets <- mortality_sheet_names(file_path)
        selected_sheet <- ifelse("National level" %in% sheets, "National level", sheets[1])
        selectInput(ns("builtinsheetname"), em_label("Select mortality data sheet"), choices = sheets, selected = selected_sheet)
      }
    })

    output$selectbuiltineventsheet <- renderUI({
      req(input$samplecountry, input$builtinsheetname)
      file_path <- builtin_mortality_path(input$samplecountry)
      if (file.exists(file_path)) {
        sheets <- readxl::excel_sheets(file_path)
        event_sheets <- setdiff(sheets, input$builtinsheetname)
        selected_event_sheet <- ifelse("events" %in% event_sheets, "events", event_sheets)
        selectInput(ns("builtineventsheetname"), em_label("Select events data sheet"), choices = event_sheets, selected = selected_event_sheet)
      }
    })

    reset_loaded <- function() {
      # Keep the validated workbook until the replacement has passed validation.
      clear_mortality_results(rv)
    }
    observeEvent(input$loadEvents, {
      req(input$rawdatafile, input$sheetname, input$eventsheetname)
      reset_loaded()

      shinyjs::html(ns("progress_upload"), em_tr("Processing data, please wait..."))
      shinyjs::show(ns("progress_upload"))

      req(input$rawdatafile$datapath)
      temp_file <- tempfile(pattern = "upload_", fileext = ".xlsx")
      file.copy(input$rawdatafile$datapath, temp_file, overwrite = TRUE)

      withProgress(message = em_tr("Merging uploaded data..."), value = 0, {
        tryCatch({
          incProgress(0.2, detail = em_tr("Reading mortality data..."))
          raw_data_new <- openxlsx::read.xlsx(temp_file, sheet = input$sheetname, colNames = FALSE)

          incProgress(0.4, detail = em_tr("Processing mortality data..."))
          acm_data_new <- read_mortality_sheet(temp_file, input$sheetname)

          incProgress(0.6, detail = em_tr("Loading events data..."))
          event_data_new <- loadEventsData(temp_file, input$eventsheetname)

          # Schema check BEFORE committing anything to shared state. On failure
          # the previously loaded data$acm_data / event_data / merged_data are
          # left untouched, so the preview tables stay consistent instead of
          # showing a half-loaded rejected file.
          validation_msg <- validate_uploaded_data(acm_data_new, event_data_new)
          if (!is.null(validation_msg)) {
            validation_state(list(ok = FALSE, msg = validation_msg))
            shinyjs::html(ns("progress_upload"), em_tr("Validation failed. See dialog for details."))
            shinyalert::shinyalert(
              title = em_tr("Data validation failed"),
              text  = paste0("<pre style='text-align:left;'>", htmltools::htmlEscape(em_validation_text(validation_msg)), "</pre>"),
              type  = "error",
              html  = TRUE,
              confirmButtonText = em_tr("OK")
            )
            return(invisible(NULL))
          }

          merged <- mergeEventsData(acm_data_new, event_data_new)
          data$source_note <- mortality_source_note(temp_file)
          data$acm_rawdata <- raw_data_new
          data$acm_data <- acm_data_new
          data$event_data <- event_data_new
          limits(NULL)
          data$original_event_data <- event_data_new

          incProgress(0.8, detail = em_tr("Merging data..."))
          data$merged_data <- merged
          data$display_source <- list(type = "upload", name = input$rawdatafile$name)
          data$data_description <- paste("Uploaded data from", input$rawdatafile$name)
          validation_state(list(ok = TRUE))

          # Clear downstream results after a valid data change.
          rv$total_prediction <- NULL
          rv$plot_time_data   <- NULL
          rv$summary_by_event <- NULL
          rv$overall_summary  <- NULL
          rv$model_aic        <- NULL
          rv$best_model       <- NULL

          shinyjs::html(ns("progress_upload"), em_tr("Data merged successfully!"))
        },
        error = function(e) {
          validation_state(list(ok = FALSE, msg = conditionMessage(e)))
          showNotification(em_tr(conditionMessage(e)), type = "error", duration = 15)
        },
        finally = {
          if (file.exists(temp_file)) {
            unlink(temp_file)
          }
        })

        incProgress(0.2, detail = em_tr("Complete!"))
      })

      shinyjs::delay(2000, shinyjs::hide(ns("progress_upload")))
    })

    # Load and merge built-in country data, with the same validation step.
    observeEvent(input$loadBuiltinEvents, {
      req(input$samplecountry, input$builtinsheetname, input$builtineventsheetname)
      reset_loaded()

      shinyjs::html(ns("progress_builtin"), em_tr("Loading built-in data, please wait..."))
      shinyjs::show(ns("progress_builtin"))

      file_path <- builtin_mortality_path(input$samplecountry)

      withProgress(message = em_tr("Loading built-in data..."), value = 0, {
        tryCatch({
        if (file.exists(file_path)) {
          incProgress(0.2, detail = em_tr("Reading mortality data..."))
          raw_data_new <- openxlsx::read.xlsx(file_path, sheet = input$builtinsheetname, colNames = FALSE)

          incProgress(0.4, detail = em_tr("Processing mortality data..."))
          acm_data_new <- read_mortality_sheet(file_path, input$builtinsheetname)
          # Older bundled workbooks omit country identifiers.
          country <- sub(":.*$", "", input$samplecountry)
          iso3 <- c(Australia = "AUS", Japan = "JPN", "Republic of Korea" = "KOR",
                    "New Zealand" = "NZL", Philippines = "PHL")
          if (all(acm_data_new$COUNTRY == "Unspecified country")) acm_data_new$COUNTRY <- country
          if (all(acm_data_new$ISO3 == "UNK")) acm_data_new$ISO3 <- unname(iso3[country])

          incProgress(0.6, detail = em_tr("Loading events data..."))
          event_data_new <- loadEventsData(file_path, input$builtineventsheetname)

          validation_msg <- validate_uploaded_data(acm_data_new, event_data_new)
          if (!is.null(validation_msg)) {
            validation_state(list(ok = FALSE, msg = validation_msg))
            shinyjs::html(ns("progress_builtin"), em_tr("Validation failed. See dialog for details."))
            shinyalert::shinyalert(
              title = em_tr("Data validation failed"),
              text  = paste0("<pre style='text-align:left;'>", htmltools::htmlEscape(em_validation_text(validation_msg)), "</pre>"),
              type  = "error",
              html  = TRUE,
              confirmButtonText = em_tr("OK")
            )
            return(invisible(NULL))
          }

          merged <- mergeEventsData(acm_data_new, event_data_new)
          data$acm_rawdata <- raw_data_new
          data$acm_data <- acm_data_new
          data$event_data <- event_data_new
          limits(NULL)
          data$original_event_data <- event_data_new

          incProgress(0.8, detail = em_tr("Merging data..."))
          data$merged_data <- merged
          data$source_note <- mortality_source_note(file_path)
          data$display_source <- list(type = "example", name = input$samplecountry)
          data$data_description <- paste("Built-in", input$samplecountry, "data")
          validation_state(list(ok = TRUE))

          rv$total_prediction <- NULL
          rv$plot_time_data   <- NULL
          rv$summary_by_event <- NULL
          rv$overall_summary  <- NULL
          rv$model_aic        <- NULL
          rv$best_model       <- NULL

          shinyjs::html(ns("progress_builtin"), em_tr("Built-in data loaded successfully!"))
        } else {
          shinyjs::html(ns("progress_builtin"), em_tr("Error: File not found."))
        }

        incProgress(0.2, detail = em_tr("Complete!"))
        }, error = function(e) {
          validation_state(list(ok = FALSE, msg = conditionMessage(e)))
          showNotification(em_tr(conditionMessage(e)), type = "error", duration = 15)
        })
      })

      shinyjs::delay(2000, shinyjs::hide(ns("progress_builtin")))
    })

    output$ACM_table <- renderDT({
      if (is.null(data$merged_data)) {
        return(em_datatable(
          data.frame(Message = em_tr("No mortality data loaded yet")),
          options = list(dom = "t"),
          rownames = FALSE
        ))
      }
      em_datatable(
        active(),
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          autoWidth = FALSE,
          scrollCollapse = TRUE,
          dom = "Blfrtip",
          buttons = list(list(extend = "copy", text = "Copy")),
          columnDefs = list(list(className = "dt-center", targets = "_all"))
        ),
        rownames = FALSE,
        extensions = "Buttons"
      )
    })

    output$raw_mortality_table <- renderDT({
      if (is.null(data$acm_rawdata)) {
        em_datatable(data.frame(Message = em_tr("No mortality data loaded yet")), options = list(dom = "t"), rownames = FALSE)
      } else {
        em_datatable(
          data$acm_rawdata,
          options = list(
            pageLength = 10,
            scrollX = TRUE,
            autoWidth = FALSE,
            scrollCollapse = TRUE,
            dom = "Blfrtip",
            buttons = list(list(extend = "copy", text = "Copy")),
            columnDefs = list(list(className = "dt-center", targets = "_all"))
          ),
          rownames = FALSE,
          extensions = "Buttons"
        )
      }
    })

    output$events_table <- renderDT({
      if (is.null(data$event_data)) {
        em_datatable(data.frame(Message = em_tr("No events data loaded yet")), options = list(dom = "t"), rownames = FALSE)
      } else {
        em_datatable(
          data$event_data,
          options = list(
            pageLength = 10,
            scrollX = TRUE,
            autoWidth = FALSE,
            scrollCollapse = TRUE,
            dom = "Blfrtip",
            buttons = list(list(extend = "copy", text = "Copy")),
            columnDefs = list(list(className = "dt-center", targets = "_all"))
          ),
          rownames = FALSE,
          extensions = "Buttons"
        )
      }
    })

    output$downloadMergedData <- downloadHandler(
      filename = function() paste0("Merged_Data_", format(Sys.Date(), "%Y-%m-%d"), ".xlsx"),
      content = function(file) {
        req(selected_mortality())
        openxlsx::write.xlsx(active(), file, rowNames = FALSE)
      }
    )

    output$downloadRawData <- downloadHandler(
      filename = function() paste0("Raw_Mortality_Data_", format(Sys.Date(), "%Y-%m-%d"), ".xlsx"),
      content = function(file) {
        req(data$acm_rawdata)
        openxlsx::write.xlsx(data$acm_rawdata, file, rowNames = FALSE)
      }
    )

    output$downloadEventsData <- downloadHandler(
      filename = function() paste0("Events_Data_", format(Sys.Date(), "%Y-%m-%d"), ".xlsx"),
      content = function(file) {
        req(data$event_data)
        openxlsx::write.xlsx(data$event_data, file, rowNames = FALSE)
      }
    )

    output$ACMsum <- renderPrint({
      if (is.null(data$merged_data)) {
        cat(em_tr("No data loaded yet."), "\n", sep = "")
      } else {
        selected <- selected_mortality()
        cat(em_tr("Country:"), selected$COUNTRY[1], "\n", em_tr("Cause:"), selected$CAUSE[1], "\n", sep = " ")
        cat(em_tr("Years:"), min(selected$YEAR), "-", max(selected$YEAR), "\n\n")
        summary <- selected |>
          group_by(AREA, SEX, AGE_GROUP) |>
          summarise(
            Periods = n(),
            Missing = sum(is.na(NO_DEATHS)),
            Recorded_deaths = if (all(is.na(NO_DEATHS))) NA_real_ else sum(NO_DEATHS, na.rm = TRUE),
            .groups = "drop"
          )
        names(summary) <- em_tr(names(summary))
        print(summary)
      }
    })

    output$download_templates <- downloadHandler(
      filename = function() {
        if (identical(input$template_country, "Cause-specific monthly template")) return("Cause_specific_monthly_template.xlsx")
        paste0(c(
          "Australia (empty template).xlsx", "Philippines (empty template).xlsx", "French Polynesia (empty template).xlsx",
          "Data Entry Template - monthly.xlsx", "Data Entry Template - weekly.xlsx",
          "Australia_built_in_data.xlsx", "Japan_built_in_data.xlsx",
          "Republic_of_Korea_built_in_data.xlsx", "New_Zealand_built_in_data.xlsx",
          "Philippines_built_in_data.xlsx"
        )[
          match(input$template_country, c(
            "Australia (empty template)", "Philippines (empty template)", "French Polynesia (empty template)",
            "Generic Monthly template", "Generic Weekly template",
            "Australia (filled up to August 2020)", "Japan (filled up to August 2020)",
            "Republic of Korea (filled up to August 2020)", "New Zealand (filled up to August 2020)",
            "Philippines (filled up to August 2020)"
          ))
        ])
      },
      content = function(file) {
        if (identical(input$template_country, "Cause-specific monthly template")) {
          file.copy("XLSX/Cause_specific_monthly_template.xlsx", file)
          return(invisible(NULL))
        }
        file.copy(
          from = paste0(
            "./XLSX/",
            # Portable (CRAN-safe) file names on disk; the download-as names
            # above keep the friendlier spaced labels.
            c(
              "Australia_empty_template.xlsx", "Philippines_empty_template.xlsx", "French_Polynesia_empty_template.xlsx",
              "Data_Entry_Template_monthly.xlsx", "Data_Entry_Template_weekly.xlsx",
              "Australia_built_in_data.xlsx", "Japan_built_in_data.xlsx",
              "Republic_of_Korea_built_in_data.xlsx", "New_Zealand_built_in_data.xlsx",
              "Philippines_built_in_data.xlsx"
            )[
              match(input$template_country, c(
                "Australia (empty template)", "Philippines (empty template)", "French Polynesia (empty template)",
                "Generic Monthly template", "Generic Weekly template",
                "Australia (filled up to August 2020)", "Japan (filled up to August 2020)",
                "Republic of Korea (filled up to August 2020)", "New Zealand (filled up to August 2020)",
                "Philippines (filled up to August 2020)"
              ))
            ]
          ),
          to = file
        )
      }
    )

  }) # End moduleServer
} # Add this closing bracket for the data_process_module_server function
