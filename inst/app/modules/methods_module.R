# Statistical Methodology Reference Module (WHO WPRO Modern UI)
if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")
library(readxl)
library(knitr)
library(kableExtra)
model_info <- dplyr::bind_rows(
  read_excel("www/model-info.xlsx"),
  data.frame(
    Model = c("GAM Spline Model", "Karlinsky-Kobak Model"),
    `Brief description` = c("Negative binomial model with a smooth long-term trend and smooth seasonality.",
                            "Linear model with a year trend and fixed effects for the time of year."),
    `When to use` = c("Compare a flexible baseline when the long-term trend may be nonlinear.",
                      "Compare with the baseline used in the World Mortality Dataset."),
    check.names = FALSE
  )
)

methods_module_ui <- function(id) {
  ns <- NS(id)

  div(
    style = "max-width: 1120px; margin: 0 auto;",

    div(
      class = "em-card",
      div(
        class = "em-card-header",
        div(
          h3(class = "em-card-title", icon("microscope"), "Definitions"),
          p(class = "em-card-subtitle", "This page has a description of the statistical methods used in the calculator to compute the expected and excess deaths in countries.")
        )
      ),
      div(
        class = "em-feature-grid",
        div(
          class = "em-feature-item",
          div(class = "em-feature-icon", icon("notes-medical")),
          p(
            strong("All-cause mortality"), " ",
            "refers to the total number of recorded deaths from all causes, regardless of age, sex, or underlying condition."
          )
        ),
        div(
          class = "em-feature-item",
          div(class = "em-feature-icon", icon("balance-scale")),
          p(
            strong("Excess mortality"), " ",
            "is the difference between the observed number of all-cause deaths during a user-defined ",
            strong("incident period"), " (e.g., 2020–2021) and the ",
            strong("expected number of deaths"), " for the same period, based on historical data."
          )
        ),
        div(
          class = "em-feature-item",
          div(class = "em-feature-icon", icon("percentage")),
          p(
            strong("P-Score (%)"), " — ",
            "Expresses excess deaths as a percentage of expected baseline deaths: 100 × (Observed − Expected) / Expected, enabling standardized cross-group comparisons."
          )
        )
      ),
      div(
        class = "em-banner-info",
        style = "margin-top: 16px; margin-bottom: 0;",
        p(
          style = "margin: 0 0 6px;",
          "In other words, excess mortality estimates how many additional deaths occurred compared to the number that would have been expected ",
          strong("had no unusual event or incident occurred"), "."
        ),
        tags$ul(
          style = "margin: 0; padding-left: 20px;",
          tags$li("Select a ", strong("baseline period"), " (commonly the 5 years immediately before the incident, though other ranges can be used)."),
          tags$li("Only pre-event records train the models. Week 53 keeps its observed count and borrows the seasonal effect of week 52 where applicable."),
          tags$li("Cumulative intervals use 1,000 joint trajectories. P-score bounds use uncertainty in the expected mean. ARIMA simulates future paths conditional on fitted parameters and omits P-score bounds."),
          tags$li("Quasi-Poisson uses a moment-matched distribution. Seasonal averages use independent seasonal means shared across years. Intervals are approximate and exclude model selection uncertainty."),
          tags$li("Historical validation moves forward one year at a time. MASE uses seasonal differences in the training data. Small samples may give unstable rankings."),
          tags$li("Choose one or more ", strong("forecasting models"), " to calculate the expected deaths.")
        )
      )
    ),

    div(
      class = "em-card",
      div(
        class = "em-card-header",
        div(
          h3(class = "em-card-title", icon("project-diagram"), "Forecasting Models"),
          p(class = "em-card-subtitle", "Summary of statistical counterfactual models available in the calculator.")
        )
      ),
      div(style = "overflow-x: auto;", tableOutput(ns("model_information")))
    ),

    div(
      class = "em-card",
      div(
        class = "em-card-header",
        div(
          h3(class = "em-card-title", icon("file-pdf"), "Detailed Statistical Specification (PDF)"),
          p(
            class = "em-card-subtitle",
            "Below is a detailed description of the methods in statistical language. It is in PDF format and can be saved for separate study."
          )
        ),
        downloadButton(ns("downloadMethodsPDF"), "Download Methodology PDF", class = "btn-default btn-sm")
      ),
      tags$iframe(
        src = "ACMCalculator_Methodology_210407.pdf",
        width = "100%",
        height = "640px",
        style = "border: 1px solid #E2E8F0; border-radius: 8px;"
      )
    )
  )
}

methods_module_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    output$downloadMethodsPDF <- downloadHandler(
      filename = function() "ACMCalculator_Methodology_210407.pdf",
      content = function(file) file.copy(from = "www/ACMCalculator_Methodology_210407.pdf", to = file)
    )

    output$model_information <- renderTable(
      {
        info <- model_info
        info[] <- lapply(info, em_tr)
        names(info) <- em_tr(names(info))
        info
      },
      striped = TRUE,
      hover = TRUE,
      bordered = TRUE,
      spacing = "s",
      width = "100%",
      rownames = FALSE
    )
  })
}
