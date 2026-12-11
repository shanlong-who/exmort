# Help & User Guide Module (WHO WPRO Modern UI)

help_resources_module_ui <- function(id) {
  ns <- NS(id)
  li <- tags$li

  fluidRow(
    column(
      8,
      div(
        class = "em-card",
        div(
          class = "em-card-header",
          div(
            h3(class = "em-card-title", icon("question-circle"), "Help with the WPRO All-Cause-of-Mortality & Excess Death Calculator"),
            p(
              class = "em-card-subtitle",
              "This app is maintained on GitHub. To request new features or report a bug, please open an issue in the ",
              a("repository", href = "https://github.com/WorldHealthOrganization/ACMCalculator", target = "_blank"),
              " or email us at ",
              a(icon("envelope"), " dings@who.int", href = "mailto:dings@who.int"),
              ", ",
              a(icon("envelope"), " sedait@who.int", href = "mailto:sedait@who.int"), "."
            )
          )
        ),

        tags$details(
          class = "em-accordion",
          open = "open",
          tags$summary("📖 ACM Excess Mortality Model User Guide (click to expand)"),
          div(
            class = "em-accordion-body",
            h4("1 Introduction"),
            p(
              "This guide explains how to use the Historical Average, Negative-Binomial, ",
              "and other models to estimate excess mortality correctly."
            ),

            h4("2 Basic Model Assumptions"),
            tags$ul(
              li(strong("Event impact:"), " major health events (e.g. COVID-19) may raise deaths."),
              li(strong("Intervention impact:"), " control measures may reduce deaths."),
              li(strong("Baseline prediction:"), " models learn from pre-event ‘normal’ data to predict expected deaths during the event.")
            ),

            h4("3 Key Points & Tips"),
            h5("3.1 Data Input & Event-Period Consistency"),
            p(
              "Define the event period precisely; training data should exclude that period ",
              "and any abnormal post-event weeks unless they truly represent a new baseline."
            ),
            div(
              class = "em-banner-info",
              "Tip: mis-setting the event period (e.g. including data to Dec 2023 when analysing up to Aug 2023) will under-estimate excess mortality."
            ),
            tags$ul(
              li(
                strong("Checklist before running:"),
                tags$ul(
                  li("Event start & end dates set?"),
                  li("Training data excludes event & unstable post-event weeks?"),
                  li("Preview the automatic ", code("event_index"), " column in the upload preview.")
                )
              )
            ),

            h5("3.2 Why different event dates give different results"),
            tags$ul(
              li("Changing dates changes the training set → different expected deaths."),
              li("Keep the definition consistent across all analyses unless justified.")
            ),

            h5("3.3 Including post-event data in training"),
            tags$ul(
              li("May distort baseline if trends shifted after the event."),
              li("Generally avoid unless mortality clearly returned to normal.")
            ),

            h4("4 Conclusion"),
            p(
              "Careful data preparation and correct event-period definition are key to reliable ",
              "excess-mortality estimates. For details see the methodology page or contact us."
            )
          )
        ),

        tags$details(
          class = "em-accordion",
          open = "open",
          tags$summary("Ways to use the calculator"),
          div(
            class = "em-accordion-body",
            h4("Local R package (offline after setup)"),
            p("Choose one installation method and run its commands in the RStudio console. Installation needs an internet connection. After setup, run exmort::run_app() to work offline on your computer."),
            h5("Install from CRAN"),
            tags$pre('install.packages("exmort")\nexmort::run_app()', .noWS = c("after-begin", "before-end")),
            p(a("exmort package on CRAN", href = "https://cran.r-project.org/package=exmort", target = "_blank", rel = "noopener")),
            h5("Install the latest GitHub release"),
            tags$pre('install.packages("remotes")\nremotes::install_github("shanlong-who/exmort@*release")\nexmort::run_app()', .noWS = c("after-begin", "before-end")),
            p(a("exmort releases on GitHub", href = "https://github.com/shanlong-who/exmort/releases/latest", target = "_blank", rel = "noopener")),
            h4("Shinylive (runs in your browser)"),
            p("The first visit downloads the R runtime and app files. Your data is processed in the browser on your device."),
            p(a("Open the Shinylive calculator", href = "https://shanlong-who.github.io/excess-mortality/", target = "_blank", rel = "noopener")),
            h4("WPRO hosted calculator (shinyapps.io)"),
            p("The hosted version runs on a remote server. Uploaded workbooks are sent to that server for processing."),
            p(a(
              "Open the WPRO hosted calculator",
              href = "https://worldhealthorg.shinyapps.io/WPRO-all-cause-of-mortality-and-excess-death-calculator/",
              target = "_blank", rel = "noopener"
            ))
          )
        )
      )
    ),

    column(
      4,
      div(
        class = "em-card",
        div(
          class = "em-card-header",
          h3(class = "em-card-title", icon("external-link-alt"), "Resources")
        ),
        tags$ul(
          style = "list-style: none; padding-left: 0; margin: 0;",
          tags$li(
            style = "padding: 9px 0; border-bottom: 1px solid #F1F5F9;",
            div(
              title = "Wiki page for the calculator",
              a(
                "About WPRO all-cause-of-mortality and excess death calculator",
                href = "https://github.com/WorldHealthOrganization/ACMCalculator/wiki",
                target = "_blank"
              )
            )
          ),
          tags$li(
            style = "padding: 9px 0; border-bottom: 1px solid #F1F5F9;",
            div(
              title = "WPRO all-cause mortality dashboard",
              a(
                "WPRO all-cause mortality dashboard",
                href = "https://lynx.wpro.who.int/viz/allcausedeath.asp",
                target = "_blank"
              )
            )
          ),
          tags$li(
            style = "padding: 9px 0; border-bottom: 1px solid #F1F5F9;",
            div(
              title = "Information on the methodology used in the calculator",
              a(
                "About the methodology used in the tool.",
                href = "https://github.com/WorldHealthOrganization/ACMCalculator/wiki/Methodology-used-in-ACMCalculator/",
                target = "_blank"
              )
            )
          ),
          tags$li(
            style = "padding: 9px 0; border-bottom: 1px solid #F1F5F9;",
            a(
              "WPRO all-cause-of-mortality and excess death calculator on GitHub",
              href = "https://github.com/WorldHealthOrganization/ACMCalculator",
              target = "_blank"
            )
          ),
          tags$li(
            style = "padding: 9px 0;",
            a("Shiny: a web application framework for R", href = "https://shiny.posit.co/", target = "_blank")
          )
        )
      )
    )
  )
}

help_resources_module_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  })
}
