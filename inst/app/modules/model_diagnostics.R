summarize_count_aic <- function(results, labels) {
  fits <- lapply(results, attr, which = "count_aic", exact = TRUE)
  available <- vapply(fits, function(groups) {
    length(groups) > 0L && all(vapply(groups, Negate(is.null), logical(1)))
  }, logical(1))
  samples <- lapply(fits[available], function(groups) sort(unlist(lapply(groups, `[[`, "rows"), use.names = FALSE)))

  diagnostics <- data.frame(
    Model = unname(labels),
    `Fit family` = NA_character_,
    `Baseline observations` = NA_integer_,
    AIC = NA_real_,
    `Delta AIC` = NA_real_,
    check.names = FALSE
  )
  diagnostics$`Fit family`[available] <- vapply(fits[available], function(groups) {
    paste(unique(vapply(groups, `[[`, character(1), "family")), collapse = ", ")
  }, character(1))
  diagnostics$`Baseline observations`[available] <- lengths(samples)
  diagnostics$AIC[available] <- vapply(fits[available], function(groups) {
    sum(vapply(groups, `[[`, numeric(1), "aic"))
  }, numeric(1))

  if (length(samples) > 1L && all(vapply(samples, identical, logical(1), y = samples[[1L]]))) {
    diagnostics$`Delta AIC`[available] <- diagnostics$AIC[available] - min(diagnostics$AIC[available])
  }
  diagnostics
}

model_diagnostics_ui <- function(id) {
  ns <- NS(id)
  conditionalPanel(
    condition = "output.has_diagnostics",
    ns = ns,
    div(
      class = "em-card",
      h3(class = "em-card-title", "Model diagnostics"),
      p("AIC assesses fit in the baseline period. Delta AIC is shown when at least two count models used the same baseline observations."),
      p("A lower AIC indicates a better balance between fit and model complexity for those observations."),
      textOutput(ns("comparison_status")),
      DT::DTOutput(ns("aic_table")),
      if (em_runs_in_browser()) {
        tagList(
          actionButton(ns("download_aic_browser"), "Prepare AIC download", class = "btn-default btn-sm"),
          uiOutput(ns("aic_file"))
        )
      } else {
        downloadButton(ns("download_aic"), "Download AIC table", class = "btn-default btn-sm")
      }
    )
  )
}

model_diagnostics_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    output$has_diagnostics <- reactive(!is.null(rv$model_aic) && nrow(rv$model_aic) > 0L)
    outputOptions(output, "has_diagnostics", suspendWhenHidden = FALSE)

    output$comparison_status <- renderText({
      req(rv$model_aic)
      if (any(is.finite(rv$model_aic$`Delta AIC`))) return(NULL)
      n.aic <- sum(is.finite(rv$model_aic$AIC))
      em_tr(if (n.aic == 0L) {
        "The fitted models do not have a comparable count-model AIC."
      } else if (n.aic == 1L) {
        "One count model has a finite AIC. A comparison requires at least two."
      } else {
        "The count models used different baseline observations. Their AIC values are shown individually."
      })
    })

    output$aic_table <- DT::renderDT({
      req(rv$model_aic)
      data <- rv$model_aic
      data$Model <- em_tr(data$Model)
      data$`Fit family` <- em_tr(data$`Fit family`)
      data[c("AIC", "Delta AIC")] <- lapply(data[c("AIC", "Delta AIC")], round, 2L)
      em_datatable(data, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE))
    })

    aic_filename <- function() paste0("Model_AIC_", Sys.Date(), ".xlsx")
    write_aic <- function(file) {
      req(rv$model_aic)
      sheets <- list(AIC = rv$model_aic)
      if (!is.null(rv$fit_status)) sheets$Status <- rv$fit_status
      if (!is.null(rv$review)) {
        if (!is.null(rv$review$ranking)) sheets$Validation <- rv$review$ranking
        sheets$Scenarios <- data.frame(Series = rv$review$series, rv$review$rows)
      }
      openxlsx::write.xlsx(sheets, file, rowNames = FALSE)
    }
    if (em_runs_in_browser()) {
      prepared <- reactiveVal(NULL)
      observeEvent(list(rv$model_aic, rv$review), prepared(NULL), ignoreNULL = FALSE)
      output$aic_file <- renderUI(prepared())
      observeEvent(input$download_aic_browser, {
        file <- tempfile(fileext = ".xlsx")
        on.exit(unlink(file), add = TRUE)
        write_aic(file)
        prepared(em_browser_file_link(file, aic_filename(),
                                      "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet", "Save AIC table"))
      })
    } else {
      output$download_aic <- downloadHandler(filename = aic_filename, content = write_aic)
    }
  })
}
