major_updates_module_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$details(id = ns("history"), class = "em-card",
    shiny::tags$summary(em_label("Major updates"), " · exmort 0.3.0"),
    shiny::tags$dl(
      shiny::tags$dt("0.3.0 · ", em_label("Baseline settings and model validation")),
      shiny::tags$dd(em_label("Set pre-event windows, check data readiness, test forecasts on past years and compare alternative baselines. Updated uncertainty intervals and ISO week 53 support.")),
      shiny::tags$dt("0.2.0 · ", em_label("Western Pacific data and custom age groups")),
      shiny::tags$dd(em_label("Explore 10 default national datasets, two supplementary series and sources for 28 countries. Combine compatible age bands before fitting a model.")),
      shiny::tags$dt("0.2.0 · ", em_label("Model comparison and report downloads")),
      shiny::tags$dd(em_label("Compare baselines and event plots, download model AIC in Excel and export reports in Word, HTML or PDF.")),
      shiny::tags$dt("0.1.2 · ", em_label("Cause-specific mortality and language selection")),
      shiny::tags$dd(em_label("Analyse monthly deaths by cause for Australia and the Philippines, and switch between English and Simplified Chinese."))
    )
  )
}
