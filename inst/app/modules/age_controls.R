age_controls_server <- function(input, output, session, rv_data) {
  combined <- shiny::reactive(isTRUE(input$age_mode %in% c("custom", "reported")))
  bands <- shiny::reactive(age_catalog(rv_data()))
  shortcuts <- shiny::reactive({
    choices <- age_presets(bands())
    data <- rv_data()
    unknown <- bands()$group[!bands()$total & is.na(bands()$lower)]
    relevant <- data$AGE_GROUP %in% unknown & data$SEX %in% input$sex
    if (any(relevant & (is.na(data$NO_DEATHS) | data$NO_DEATHS != 0))) {
      choices[["All ages (reconstructed)"]] <- NULL
    }
    choices
  })
  chosen <- shiny::reactive(if (identical(input$age_mode, "reported")) input$reported_age else input$age_parts)
  output$age_controls <- shiny::renderUI({
    shiny::req(combined())
    catalog <- tryCatch(bands(), error = identity)
    if (inherits(catalog, "error")) return(NULL)
    if (identical(input$age_mode, "reported")) {
      totals <- catalog$group[catalog$total]
      if (length(totals)) return(shiny::selectInput(session$ns("reported_age"), em_label("Reported all-ages record"), totals))
      return(NULL)
    }
    quick <- names(shortcuts())
    shiny::tagList(
      if (length(quick)) em_select_filter(session$ns("age_preset"), "Exact age ranges",
        c("Choose a range" = "", stats::setNames(quick, quick)), selectize = FALSE,
        translate = c("Choose a range", "All ages (reconstructed)", "Under 5")),
      shiny::selectizeInput(session$ns("age_parts"), em_label("Age groups to combine"),
        catalog$group[!catalog$total], multiple = TRUE),
      shiny::actionButton(session$ns("clear_parts"), em_label("Clear selection"), class = "btn-default btn-xs")
    )
  })
  shiny::observeEvent(input$age_preset, {
    shiny::req(nzchar(input$age_preset))
    selected <- shortcuts()[[input$age_preset]]
    if (length(selected)) {
      shiny::updateSelectizeInput(session, "age_parts", selected = selected)
      shiny::updateSelectInput(session, "age_preset", selected = "")
    }
  })
  shiny::observeEvent(input$clear_parts, shiny::updateSelectizeInput(session, "age_parts", selected = character()))
  result <- shiny::reactive({
    shiny::req(input$sex)
    tryCatch({
      if (identical(input$age_mode, "reported")) {
        if (!any(bands()$total)) stop("No reported all-ages record is available.")
        if (!all(chosen() %in% bands()$group[bands()$total])) stop("Select a reported all-ages record.")
      }
      x <- dplyr::filter(rv_data(), SEX %in% input$sex)
      if (anyNA(x$event_index)) {
        # Only explicitly excluded dates may bridge a gap.
        skip <- unique(period_date(x[is.na(x$event_index), , drop = FALSE]))
        x <- x[!is.na(x$event_index), , drop = FALSE]
        aggregate_age_series(x, chosen(), excluded_dates = skip)
      } else aggregate_age_series(x, chosen())
    }, error = identity)
  })
  output$age_coverage <- shiny::renderUI({
    shiny::req(combined())
    data <- result()
    if (inherits(data, "error")) return(shiny::div(class = "text-warning", age_error_text(data)))
    sel <- age_selection(bands(), chosen())
    shiny::tagList(shiny::strong(em_tr(sel$label)), shiny::p(paste(sel$groups, collapse = " + ")),
      if (sel$gap) shiny::p(class = "text-warning", em_tr("Coverage is discontinuous. Only the listed ages are included.")),
      if ("POPULATION" %in% names(data) && any(is.na(data$POPULATION) | data$POPULATION == 0))
        shiny::p(class = "text-warning", em_tr("Rates are unavailable for periods without a complete positive population.")))
  })
  list(combined = combined, result = result)
}

age_error_text <- function(error) {
  lines <- strsplit(conditionMessage(error), "\n", fixed = TRUE)[[1]]
  paste(c(em_tr(lines[1]), lines[-1]), collapse = " ")
}
