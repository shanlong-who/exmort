# Report Generation & Document Preview Module (WHO WPRO Modern UI)
if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")
library(shiny)
library(dplyr)
library(DT)
library(ggplot2)
library(plotly)
library(htmltools)
library(scales)
library(RColorBrewer)
library(base64enc)

source_module("modules/plot_functions_report.R")
source_module("modules/report_export.R")

report_module_ui <- function(id) {
  ns <- NS(id)
  formats <- c(HTML = "html", "Word (docx)" = "docx")
  if (nzchar(report_pdf_engine())) formats <- c(formats, PDF = "pdf")
  fluidPage(
    tags$head(
      tags$style(HTML("
        .report-btn { margin-top: 16px; margin-bottom: 10px; }
        .report-print-frame { position: fixed; width: 1px; height: 1px; left: -10000px; border: 0; }
      "))
    ),

    conditionalPanel(
      condition = "!output.has_model_data",
      ns = ns,
      div(
        class = "em-empty-state",
        div(class = "em-empty-icon", icon("file-medical-alt")),
        h3("Model results are not available. Please run the model first..."),
        p("Fit baseline models on the Model tab before building a downloadable analytical report."),
        actionButton(ns("goto_model_tab"), "Go to Model tab", class = "btn-primary")
      )
    ),

    conditionalPanel(
      condition = "output.has_model_data",
      ns = ns,
      fluidRow(
        column(
          3,
          div(
            class = "em-card",
            div(
              class = "em-card-header",
              div(
                h3(class = "em-card-title", icon("file-export"), "Report Options"),
                p(class = "em-card-subtitle", "Configure strata, models, and sections to include.")
              )
            ),
            uiOutput(ns("sex_filter")),
            uiOutput(ns("age_group_filter")),
            uiOutput(ns("model_filter")),
            uiOutput(ns("event_filter")),
            hr(),
            p(class = "em-section-label", "Report Sections"),
            checkboxInput(ns("include_summary"), "Include Summary", value = TRUE),
            checkboxInput(ns("include_tables"), "Include Tables", value = TRUE),
            checkboxInput(ns("include_plots"), "Include Plots", value = TRUE),
            div(
              class = "report-btn",
              actionButton(ns("generate_report"), "Generate Report", icon = icon("magic"), class = "btn-primary btn-block")
            ),
            conditionalPanel(
              condition = "output.report_ready",
              ns = ns,
              selectInput(ns("output_format"), "Download Format", choices = formats, selectize = FALSE),
              if (em_runs_in_browser()) {
                tagList(
                  actionButton(ns("download_report_browser"), "Prepare report download", class = "btn-default btn-block"),
                  uiOutput(ns("report_file"))
                )
              } else {
                downloadButton(ns("download_report"), "Download Report", class = "btn-success btn-block")
              },
              tags$button(
                type = "button", class = "btn btn-default btn-block",
                onclick = sprintf("var frame = document.getElementById('%s'); if (frame) frame.contentWindow.print();", ns("report_frame")),
                "Print / Save as PDF"
              )
            )
          )
        ),

        column(
          9,
          div(
            class = "em-card",
            div(
              class = "em-card-header",
              div(
                h3(class = "em-card-title", icon("eye"), "Report Preview"),
                tags$small(
                  class = "em-chinese-only em-report-language",
                  lang = "zh-CN",
                  em_tr("The report preview and downloads are in English.", "zh-CN")
                )
              )
            ),
            htmlOutput(ns("report_preview"))
          )
        )
      )
    )
  )
}

report_module_server <- function(id, rv) {
  moduleServer(
    id,
    function(input, output, session) {
      output$has_model_data <- reactive({
        !is.null(rv$total_prediction) && !is.null(rv$summary_by_event) && !is.null(rv$overall_summary)
      })
      outputOptions(output, "has_model_data", suspendWhenHidden = FALSE)

      report_generated <- reactiveVal(FALSE)
      report_content <- reactiveVal(NULL)
      report_file_path <- reactiveVal(NULL)

      observeEvent(list(rv$total_prediction, rv$review, input$selected_sex, input$selected_age_group, input$selected_models,
                        input$selected_event, input$include_summary, input$include_tables, input$include_plots), {
        previous <- report_file_path()
        if (!is.null(previous)) unlink(previous)
        report_generated(FALSE)
        report_content(NULL)
        report_file_path(NULL)
      }, ignoreNULL = FALSE)
      session$onSessionEnded(function() {
        previous <- isolate(report_file_path())
        if (!is.null(previous)) unlink(previous)
      })

      output$report_ready <- reactive(report_generated())
      outputOptions(output, "report_ready", suspendWhenHidden = FALSE)

      output$sex_filter <- renderUI({
        req(rv$overall_summary)
        choices <- unique(rv$overall_summary$SEX)
        em_select_filter(session$ns("selected_sex"), "Select Sex:", choices = choices, selected = if ("Total" %in% choices) "Total" else choices[1])
      })

      output$age_group_filter <- renderUI({
        req(rv$overall_summary)
        choices <- unique(rv$overall_summary$AGE_GROUP)
        em_select_filter(session$ns("selected_age_group"), "Select Age Group:", choices = choices, selected = if ("Total" %in% choices) "Total" else choices[1])
      })

      output$model_filter <- renderUI({
        req(rv$overall_summary)
        choices <- unique(rv$overall_summary$Model)
        em_check_filter(session$ns("selected_models"), "Select Models:", choices = choices, selected = choices)
      })

      output$event_filter <- renderUI({
        req(rv$summary_by_event)
        choices <- unique(rv$summary_by_event$event_name)
        em_select_filter(session$ns("selected_event"), "Select Event:", translate = "All", choices = c("All", choices), selected = "All")
      })

      filtered_total_predictions <- reactive({
        req(rv$total_prediction, input$selected_sex, input$selected_age_group, input$selected_models)
        rv$total_prediction %>%
          filter(SEX == input$selected_sex, AGE_GROUP == input$selected_age_group, Model %in% input$selected_models)
      })

      filtered_summary_by_event <- reactive({
        req(rv$summary_by_event, input$selected_sex, input$selected_age_group, input$selected_models)
        data <- rv$summary_by_event %>%
          filter(SEX == input$selected_sex, AGE_GROUP == input$selected_age_group, Model %in% input$selected_models)
        if (!is.null(input$selected_event) && input$selected_event != "All") {
          data <- data %>% filter(event_name == input$selected_event)
        }
        data
      })

      filtered_overall_summary <- reactive({
        req(rv$overall_summary, input$selected_sex, input$selected_age_group, input$selected_models)
        rv$overall_summary %>%
          filter(SEX == input$selected_sex, AGE_GROUP == input$selected_age_group, Model %in% input$selected_models)
      })

      create_summary_text <- function(overall_summary, summary_by_event) {
        overall_text <- ""

        if (nrow(overall_summary) > 0) {
          overall_text <- "<h3>Overall Summary</h3>"
          excess_col <- intersect(c("TOTAL_EXCESS", "total_excess", "EXCESS_DEATHS"), names(overall_summary))[1]
          pscore_col <- intersect(c("P_SCORE", "p_score", "p_score_pct"), names(overall_summary))[1]

          if (!is.na(excess_col) && !is.na(pscore_col)) {
            overall_text <- paste0(
              overall_text,
              "<table class='table table-striped table-bordered'>",
              "<thead><tr><th>Model</th><th>Total Excess Deaths (95% prediction interval)</th><th>Cumulative P-Score (%) (95% CI)</th></tr></thead>",
              "<tbody>"
            )

            models <- unique(overall_summary$Model)
            for (model in models) {
              model_data <- overall_summary %>% filter(Model == model)
              model_excess <- NA
              model_pscore <- NA
              model_excess_lower <- NA
              model_excess_upper <- NA
              model_pscore_lower <- NA
              model_pscore_upper <- NA

              if (nrow(model_data) > 0 && excess_col %in% names(model_data)) {
                model_excess <- model_data[[excess_col]][1]
                if ("EXCESS_LOWER" %in% names(model_data) && "EXCESS_UPPER" %in% names(model_data)) {
                  model_excess_lower <- model_data[["EXCESS_LOWER"]][1]
                  model_excess_upper <- model_data[["EXCESS_UPPER"]][1]
                }
              }

              if (nrow(model_data) > 0 && pscore_col %in% names(model_data)) {
                model_pscore <- model_data[[pscore_col]][1]
                if (all(c("P_LOWER", "P_UPPER") %in% names(model_data))) {
                  model_pscore_lower <- model_data$P_LOWER[1]
                  model_pscore_upper <- model_data$P_UPPER[1]
                } else if ("EXCESS_LOWER" %in% names(model_data) && "EXCESS_UPPER" %in% names(model_data) && "TOTAL_EXPECTED" %in% names(model_data)) {
                  total_expected <- model_data[["TOTAL_EXPECTED"]][1]
                  if (!is.na(total_expected) && total_expected > 0) {
                    model_pscore_lower <- 100 * model_data[["EXCESS_LOWER"]][1] / total_expected
                    model_pscore_upper <- 100 * model_data[["EXCESS_UPPER"]][1] / total_expected
                  }
                }
              }

              digits <- if (is_cause_series(model_data)) 2L else 0L
              excess_text <- if (!is.na(model_excess)) {
                if (!is.na(model_excess_lower) && !is.na(model_excess_upper)) {
                  paste0(round(model_excess, digits), " (", round(model_excess_lower, digits), ", ", round(model_excess_upper, digits), ")")
                } else as.character(round(model_excess, digits))
              } else "N/A"

              pscore_text <- if (!is.na(model_pscore)) {
                if (!is.na(model_pscore_lower) && !is.na(model_pscore_upper)) {
                  paste0(round(model_pscore, 2), " (", round(model_pscore_lower, 2), ", ", round(model_pscore_upper, 2), ")")
                } else as.character(round(model_pscore, 2))
              } else "N/A"

              overall_text <- paste0(
                overall_text,
                "<tr><td><strong>", htmltools::htmlEscape(model), "</strong></td><td>", excess_text, "</td><td>", pscore_text, "</td></tr>"
              )
            }
            overall_text <- paste0(overall_text, "</tbody></table>")
          } else {
            overall_text <- paste0(overall_text, "<p>Unable to display summary data due to missing columns.</p>")
          }
        }

        event_text <- ""
        if (nrow(summary_by_event) > 0) {
          event_text <- "<h3>Event-Specific Summary</h3>"
          events <- unique(summary_by_event$event_name)
          for (event in events) {
            event_text <- paste0(event_text, "<h4>", htmltools::htmlEscape(event), "</h4>")
            event_data <- summary_by_event %>% filter(event_name == event)
            if (nrow(event_data) > 0) {
              excess_col <- intersect(c("TOTAL_EXCESS", "excess", "EXCESS", "EXCESS_DEATHS"), names(event_data))[1]
              pscore_col <- intersect(c("P_SCORE", "p_score", "p_score_pct"), names(event_data))[1]
              if (!is.na(excess_col) && !is.na(pscore_col)) {
                event_text <- paste0(
                  event_text,
                  "<table class='table table-striped table-bordered'>",
                  "<thead><tr><th>Model</th><th>Excess Deaths (95% prediction interval)</th><th>P-Score (%) (95% CI)</th></tr></thead><tbody>"
                )
                models <- unique(event_data$Model)
                for (model in models) {
                  model_data <- event_data %>% filter(Model == model)
                  model_excess <- NA
                  model_pscore <- NA
                  model_excess_lower <- NA
                  model_excess_upper <- NA
                  model_pscore_lower <- NA
                  model_pscore_upper <- NA

                  if (nrow(model_data) > 0 && excess_col %in% names(model_data)) {
                    model_excess <- model_data[[excess_col]][1]
                    if ("EXCESS_LOWER" %in% names(model_data) && "EXCESS_UPPER" %in% names(model_data)) {
                      model_excess_lower <- model_data[["EXCESS_LOWER"]][1]
                      model_excess_upper <- model_data[["EXCESS_UPPER"]][1]
                    }
                  }
                  if (nrow(model_data) > 0 && pscore_col %in% names(model_data)) {
                    model_pscore <- model_data[[pscore_col]][1]
                    if (all(c("P_LOWER", "P_UPPER") %in% names(model_data))) {
                      model_pscore_lower <- model_data$P_LOWER[1]
                      model_pscore_upper <- model_data$P_UPPER[1]
                    } else if ("EXCESS_LOWER" %in% names(model_data) && "EXCESS_UPPER" %in% names(model_data) && "TOTAL_EXPECTED" %in% names(model_data)) {
                      total_expected <- model_data[["TOTAL_EXPECTED"]][1]
                      if (!is.na(total_expected) && total_expected > 0) {
                        model_pscore_lower <- 100 * model_data[["EXCESS_LOWER"]][1] / total_expected
                        model_pscore_upper <- 100 * model_data[["EXCESS_UPPER"]][1] / total_expected
                      }
                    }
                  }

                  digits <- if (is_cause_series(model_data)) 2L else 0L
                  excess_text <- if (!is.na(model_excess)) {
                    if (!is.na(model_excess_lower) && !is.na(model_excess_upper)) {
                      paste0(round(model_excess, digits), " (", round(model_excess_lower, digits), ", ", round(model_excess_upper, digits), ")")
                    } else as.character(round(model_excess, digits))
                  } else "N/A"

                  pscore_text <- if (!is.na(model_pscore)) {
                    if (!is.na(model_pscore_lower) && !is.na(model_pscore_upper)) {
                      paste0(round(model_pscore, 2), " (", round(model_pscore_lower, 2), ", ", round(model_pscore_upper, 2), ")")
                    } else as.character(round(model_pscore, 2))
                  } else "N/A"

                  event_text <- paste0(
                    event_text,
                    "<tr><td><strong>", htmltools::htmlEscape(model), "</strong></td><td>", excess_text, "</td><td>", pscore_text, "</td></tr>"
                  )
                }
                event_text <- paste0(event_text, "</tbody></table>")
              } else {
                event_text <- paste0(event_text, "<p>Unable to display event data due to missing columns.</p>")
              }
            }
          }
        }
        paste0(overall_text, event_text)
      }

      render_df_html <- function(df) {
        labels <- c(WM_IDENTIFIER = "Frequency", AGE_GROUP = "Age group", NO_DEATHS = "Recorded",
                    EXP_DEATHS = "Expected", LOWER_LIMIT = "Expected low", UPPER_LIMIT = "Expected high",
                    EXCESS_DEATHS = "Excess", TOTAL_DEATHS = "Recorded", TOTAL_EXPECTED = "Expected",
                    TOTAL_EXCESS = "Excess", TOTAL_SE = "SE", EXCESS_LOWER = "Excess low",
                    EXCESS_UPPER = "Excess high", P_SCORE = "P-score (%)", P_LOWER = "P-score low",
                    P_UPPER = "P-score high", event_name = "Event", event_index = "Event ID",
                    DATE_TO_SPECIFY_WEEK = "Week date", INTERVAL_TYPE = "Interval type")
        headings <- names(df)
        matched <- headings %in% names(labels)
        headings[matched] <- labels[headings[matched]]
        lengths <- vapply(df, function(column) max(nchar(as.character(column)), 0L, na.rm = TRUE), numeric(1L))
        weights <- pmax(5, pmin(28, pmax(nchar(headings), lengths)))
        widths <- sprintf("<col style='width: %.2f%%'>", 100 * weights / sum(weights))
        columns <- paste0("<colgroup>", paste(widths, collapse = ""), "</colgroup>")
        header <- paste0("<thead><tr>", paste0("<th>", htmltools::htmlEscape(headings), "</th>", collapse = ""), "</tr></thead>")
        rows <- vapply(seq_len(nrow(df)), function(i) {
          cells <- vapply(seq_len(ncol(df)), function(j) {
            v <- df[i, j]
            paste0("<td>", if (is.na(v)) "" else htmltools::htmlEscape(as.character(v)), "</td>")
          }, character(1))
          paste0("<tr>", paste(cells, collapse = ""), "</tr>")
        }, character(1))
        paste0("<div style='overflow-x:auto;'><table class='table table-striped table-bordered'>", columns, header, "<tbody>", paste(rows, collapse = ""), "</tbody></table></div>")
      }

      render_detail_tables <- function(data) {
        if (ncol(data) <= 10L) return(render_df_html(data))
        ids <- intersect(c("Model", "AREA", "YEAR", "PERIOD", "event_name"), names(data))
        fields <- setdiff(names(data), ids)
        groups <- split(fields, (seq_along(fields) - 1L) %/% (10L - length(ids)))
        paste(vapply(groups, function(columns) render_df_html(data[c(ids, columns)]), character(1L)), collapse = "")
      }

      create_tables_html <- function(total_predictions, summary_by_event, overall_summary) {
        tables_html <- ""
        if (nrow(overall_summary) > 0) {
          tables_html <- paste0(tables_html, "<h3>Overall Summary</h3>", render_detail_tables(overall_summary))
        }
        if (nrow(summary_by_event) > 0) {
          tables_html <- paste0(tables_html, "<h3>Summary by Event</h3>", render_detail_tables(summary_by_event))
        }
        if (nrow(total_predictions) > 0) {
          display_rows <- min(15, nrow(total_predictions))
          tables_html <- paste0(
            tables_html,
            "<h3>Total Prediction Results</h3>",
            "<p style='color:#64748B;font-size:13px;'>Showing first ", display_rows, " rows of ", nrow(total_predictions), " total rows.</p>",
            render_detail_tables(head(total_predictions, display_rows))
          )
        }
        tables_html
      }

      observeEvent(input$generate_report, {
        withProgress(message = em_tr("Generating report..."), {
          total_predictions <- filtered_total_predictions()
          summary_by_event <- filtered_summary_by_event()
          overall_summary <- filtered_overall_summary()

          report_html <- paste0(
            "<div class='who-report-doc'>",
            "<div style='border-top:4px solid #009ADE; padding-top:16px; margin-bottom:20px;'>",
            "<div class='report-meta' style='font-size:12px; font-weight:700; color:#009ADE; text-transform:uppercase; letter-spacing:0.06em;'>WHO Western Pacific Region · Analytical Surveillance Output</div>",
            "<h1 style='margin:6px 0 4px; color:#00205C; font-size:24px;'>Excess Mortality Analysis Report</h1>",
            "<div class='report-meta' style='color:#64748B; font-size:13px;'>Generated on ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "</div>",
            "</div>"
          )

          if ("event_index" %in% names(total_predictions)) {
            b <- total_predictions[total_predictions$event_index == "0", , drop = FALSE]
            ev <- total_predictions[total_predictions$event_index != "0" & is.finite(total_predictions$NO_DEATHS), , drop = FALSE]
            note <- if ("FIT_FAMILY" %in% names(total_predictions) && any(total_predictions$FIT_FAMILY == "Poisson fallback", na.rm = TRUE))
              "The ZIP option used a Poisson fallback for one or more series." else ""
            report_html <- paste0(report_html, "<p>Baseline · ", window_label(b), " (", length(unique(period_date(b))),
              " periods). Events · ", paste(vapply(split(ev, ev$event_index), window_label, character(1)), collapse = " / "),
              ". Only eligible pre-event observations were used. ", note,
              if (anyNA(total_predictions$NO_DEATHS)) " Trailing blank periods are excluded from totals." else "", "</p>",
              "<p>Count intervals use predictive uncertainty. P-score bounds use uncertainty in the expected mean when available. ARIMA P-score bounds are unavailable.</p>")
            if (!is.null(rv$review) && identical(rv$review$series,
                paste(total_predictions$AREA[1], input$selected_sex, input$selected_age_group, sep = " · "))) {
              review <- rv$review
              tbl <- if (!is.null(review$ranking)) review$ranking else review$rows
              tbl <- tbl[tbl$Model %in% input$selected_models, , drop = FALSE]
              if (nrow(tbl)) report_html <- paste0(report_html, "<h3>",
                if (review$sensitivity) "Baseline sensitivity" else "Historical validation",
                "</h3>", as.character(knitr::kable(tbl, format = "html", digits = 2, escape = TRUE)))
            }
          }
          if ("CAUSE" %in% names(total_predictions) && any(total_predictions$CAUSE != "Total")) {
            report_html <- paste0(
              report_html,
              "<div class='report-meta' style='background:#EBF7FD; border-left:4px solid #009ADE; padding:12px 16px; border-radius:6px; margin-bottom:18px;'>",
              "<strong>Country:</strong> ", htmltools::htmlEscape(paste(unique(total_predictions$COUNTRY), collapse = ", ")),
              " &nbsp;|&nbsp; <strong>Cause:</strong> ", htmltools::htmlEscape(paste(unique(total_predictions$CAUSE), collapse = ", ")),
              if (!is.null(rv$source_note)) paste0("<br><small style='color:#475569;'>", htmltools::htmlEscape(paste(rv$source_note, collapse = " ")), "</small>") else "",
              "<br><small style='color:#475569;'>Excess-death intervals are 95% counterfactual count prediction intervals. P-score intervals reflect uncertainty in the expected mean. These are approximate model-based intervals.</small>",
              if ("Historical Average" %in% input$selected_models) "<br><small>Historical Average is a descriptive seasonal baseline. Check its predictive performance using known baseline periods.</small>" else "",
              "</div>"
            )
          }

          report_html <- paste0(
            report_html,
            "<div class='report-meta' style='background:#F8FAFC; border:1px solid #E2E8F0; border-radius:8px; padding:12px 16px; margin-bottom:20px;'>",
            "<strong style='color:#00205C;'>Filter Settings:</strong> ",
            "Sex: <strong>", htmltools::htmlEscape(input$selected_sex), "</strong> &nbsp;·&nbsp; ",
            "Age Group: <strong>", htmltools::htmlEscape(input$selected_age_group), "</strong> &nbsp;·&nbsp; ",
            "Models: <strong>", htmltools::htmlEscape(paste(input$selected_models, collapse = ", ")), "</strong>",
            if (!is.null(input$selected_event) && input$selected_event != "All") paste0(" &nbsp;·&nbsp; Event: <strong>", htmltools::htmlEscape(input$selected_event), "</strong>") else "",
            "</div>"
          )

          if (input$include_summary) {
            incProgress(0.2, detail = em_tr("Adding summary..."))
            summary_text <- create_summary_text(overall_summary, summary_by_event)
            if ("CAUSE" %in% names(total_predictions) && any(total_predictions$CAUSE != "Total")) {
              summary_text <- gsub("Average P-Score", "P-Score", summary_text, fixed = TRUE)
              summary_text <- gsub("(95% CI)", "(95% interval)", summary_text, fixed = TRUE)
            }
            report_html <- paste0(report_html, "<div class='summary-section'><h2>Executive Summary</h2>", summary_text, "</div><hr>")
          }

          if (input$include_tables) {
            incProgress(0.4, detail = em_tr("Adding tables..."))
            report_html <- paste0(report_html, "<div class='tables-section'><h2>Detailed Tables</h2>", create_tables_html(total_predictions, summary_by_event, overall_summary), "</div><hr>")
          }

          if (input$include_plots) {
            incProgress(0.7, detail = em_tr("Adding plots..."))
            figures <- shiny::withReactiveDomain(NULL, create_plots_html(total_predictions, input$selected_models))
            report_html <- paste0(report_html, "<div class='plots-section'><h2>Figures</h2>", figures, "</div>")
          }

          report_html <- paste0(report_html, "</div>")
          report_content(report_html)

          temp_file <- tempfile(fileext = ".html")
          css_style <- "
          <style>
            body { font-family: 'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', Arial, sans-serif; line-height: 1.6; margin: 0; background: #F4F7FA; color: #0F172A; }
            .who-report-doc { max-width: 1060px; margin: 28px auto; background: #FFFFFF; padding: 40px 48px; border-radius: 12px; box-shadow: 0 4px 16px rgba(15,23,42,0.06); }
            h1, h2, h3, h4 { color: #00205C; }
            h2 { border-bottom: 1px solid #E2E8F0; padding-bottom: 8px; margin-top: 28px; font-size: 19px; }
            h3 { font-size: 16px; margin-top: 20px; }
            hr { border: 0; height: 1px; background: #E2E8F0; margin: 28px 0; }
            table { border-collapse: collapse; width: 100%; margin-bottom: 18px; font-size: 13px; }
            th, td { text-align: left; padding: 9px 12px; border: 1px solid #E2E8F0; }
            th { background-color: #F8FAFC; color: #334155; font-weight: 650; }
            tr:nth-child(even) { background-color: #FCFDFE; }
            @page { size: A4 landscape; margin: 12mm; }
            @media print {
              body { background: #FFFFFF; }
              .who-report-doc { box-shadow: none; margin: 0; padding: 0; }
              .tables-section > div { overflow: visible !important; }
              table { table-layout: auto; font-size: 8.5px; }
              th, td { padding: 3px; overflow-wrap: anywhere; }
              thead { display: table-header-group; }
              h2, h3, h4 { break-after: avoid; }
              img, tr { break-inside: avoid; }
            }
          </style>
          "
          writeLines(enc2utf8(paste0("<!DOCTYPE html><html lang='en'><head><meta charset='UTF-8'><title>Excess Mortality Report</title>", css_style, "</head><body>", report_html, "</body></html>")), temp_file, useBytes = TRUE)
          previous <- report_file_path()
          if (!is.null(previous)) unlink(previous)
          report_file_path(temp_file)
          report_generated(TRUE)
          incProgress(1, detail = em_tr("Report complete!"))
        })
      })

      output$report_preview <- renderUI({
        if (report_generated()) {
          div(class = "em-report-paper-frame",
              div(class = "em-report-paper", HTML(report_content())),
              tags$iframe(id = session$ns("report_frame"), class = "report-print-frame", tabindex = "-1",
                          `aria-hidden` = "true", title = em_tr("Report for printing"),
                          srcdoc = paste(readLines(report_file_path(), encoding = "UTF-8"), collapse = "\n")))
        } else {
          div(
            class = "em-empty-state",
            style = "margin: 24px auto;",
            div(class = "em-empty-icon", icon("file-invoice")),
            h3(em_label("Click 'Generate Report' to create a report based on your selected options."))
          )
        }
      })

      report_format <- function() switch(input$output_format %||% "html", docx = "docx", pdf = "pdf", "html")
      report_filename <- function() paste0("Excess_Mortality_Report_", Sys.Date(), ".", report_format())
      write_report <- function(file) {
        req(report_generated(), report_file_path())
        switch(report_format(),
               docx = render_report_docx(report_file_path(), file),
               pdf = render_report_pdf(report_file_path(), file),
               stopifnot(file.copy(report_file_path(), file, overwrite = TRUE)))
      }
      if (em_runs_in_browser()) {
        prepared <- reactiveVal(NULL)
        observeEvent(list(report_file_path(), input$output_format), prepared(NULL), ignoreNULL = FALSE)
        output$report_file <- renderUI(prepared())
        observeEvent(input$download_report_browser, {
          file <- tempfile(fileext = paste0(".", report_format()))
          on.exit(unlink(file), add = TRUE)
          tryCatch({
            write_report(file)
            mime <- if (report_format() == "docx") "application/vnd.openxmlformats-officedocument.wordprocessingml.document" else "text/html"
            prepared(em_browser_file_link(file, report_filename(), mime, "Save report file"))
          }, shiny.silent.error = function(e) NULL, error = function(e) {
            message(conditionMessage(e))
            showNotification(em_tr("Unable to export the report."), type = "error")
          })
        })
      } else {
        output$download_report <- downloadHandler(filename = report_filename, content = write_report)
      }

      observeEvent(input$goto_model_tab, {
        session$sendCustomMessage("navigateTab", "tab3")
      })
    }
  )
}
