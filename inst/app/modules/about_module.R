# Overview / Landing Module (WHO WPRO Modern UI)

about_module_ui <- function(id) {
  ns <- NS(id)

  div(
    class = "em-overview-page",

    # Hero Section
    div(
      class = "em-hero",
      div(class = "em-hero-eyebrow", icon("shield-alt"), span("WHO Western Pacific Region · Routine & Emergency Surveillance")),
      h1("WPRO All-Cause & Excess Mortality Calculator"),
      p(
        "Initially developed by the ",
        a("World Health Organization, Western Pacific Region", href = "https://www.who.int/westernpacific/", target = "_blank"),
        " in collaboration with the ",
        a("Department of Statistics at UCLA", href = "http://statistics.ucla.edu/", target = "_blank"),
        ", this upgraded platform supports Member States in estimating expected baselines and excess deaths across epidemics, extreme weather events, and routine cause-specific surveillance."
      ),
      div(
        class = "em-hero-actions",
        actionButton(ns("startButton"), "Get Started", icon = icon("arrow-right"), class = "btn em-btn-hero-primary"),
        actionButton(ns("methodsLinkBtn"), "Statistical Methods", icon = icon("book-open"), class = "btn em-btn-hero-ghost"),
        actionButton(ns("citeButton"), "Citing the calculator", icon = icon("quote-left"), class = "btn em-btn-hero-ghost"),
        actionButton(ns("aboutButton"), "About the calculator", class = "btn em-btn-hero-ghost active", style = "display:none;")
      )
    ),

    div(class = "em-stats em-coverage",
        div(strong("10"), span("Built-in country datasets")),
        div(strong("28"), span("Countries with documented sources")),
        div(strong("8"), span("All-cause models")),
        div(strong("2"), span("Languages"))),
    # 4-Step Visual Workflow Strip
    div(
      class = "em-workflow-grid",
      div(
        class = "em-step-card",
        div(class = "em-step-num", "01"),
        h4("Import & Validate Data"),
        p("Upload weekly or monthly Excel templates—or explore built-in national and cause-specific official datasets.")
      ),
      div(
        class = "em-step-card",
        div(class = "em-step-num", "02"),
        h4("Define Baseline & Events"),
        p("Inspect baseline completeness visually and customize incident windows for any epidemic or health event.")
      ),
      div(
        class = "em-step-card",
        div(class = "em-step-num", "03"),
        h4("Fit Statistical Models"),
        p("Compare Historical Average, Negative Binomial GAM, Quasi-Poisson, ZIP, Trend, and ARIMA baselines.")
      ),
      div(
        class = "em-step-card",
        div(class = "em-step-num", "04"),
        h4("Visualize & Export Report"),
        p("Examine interactive counterfactual trajectories, P-scores, subgroup tables, and export standalone reports.")
      )
    ),

    major_updates_module_ui(ns("major_updates")),

    # Main Content Grid
    fluidRow(
      column(
        8,
        div(
          id = ns("aboutbox"),
          class = "em-card",
          div(
            class = "em-card-header",
            div(
              h3(class = "em-card-title", icon("layer-group"), "Key Capabilities"),
              p(class = "em-card-subtitle", "Designed for Ministries of Health, national statistics offices, and public health researchers.")
            )
          ),
          div(
            class = "em-feature-grid",
            div(
              class = "em-feature-item",
              div(class = "em-feature-icon", icon("calendar-check")),
              p(strong("Flexible Event Windows"), " — Define single or multiple event periods (pandemics, heatwaves, seasonal influenza, or interventions) against pre-event baselines.")
            ),
            div(
              class = "em-feature-item",
              div(class = "em-feature-icon", icon("chart-line")),
              p(strong("Model comparison"), " — Compare excess mortality estimates from different models using the same event periods.")
            ),
            div(
              class = "em-feature-item",
              div(class = "em-feature-icon", icon("heartbeat")),
              p(strong("All-Cause & Cause-Specific"), " — Supports national, subnational (provincial/district), age-sex stratified, and monthly cause-of-death surveillance.")
            ),
            div(
              class = "em-feature-item",
              div(class = "em-feature-icon", icon("lock")),
              p(strong("Where data is processed"), " — The R package and Shinylive process data on your device. The shinyapps.io version processes uploaded workbooks on a remote server.")
            ),
            div(
              class = "em-feature-item",
              div(class = "em-feature-icon", icon("chart-bar")),
              p(strong("Publication-Ready Visuals"), " — Interactive Plotly time-series ribbons, event-specific comparisons, and vector PDF chart exports.")
            ),
            div(
              class = "em-feature-item",
              div(class = "em-feature-icon", icon("file-alt")),
              p(strong("Automated Reporting"), " — Generate structured HTML analytical summaries combining executive tables, confidence/prediction intervals, and figures.")
            )
          )
        ),

        # Citation Panel (Toggled via Citing button)
        shinyjs::hidden(
          div(
            id = ns("citebox"),
            class = "em-card",
            div(
              class = "em-card-header",
              div(
                h3(class = "em-card-title", icon("quote-left"), "Citing the calculator"),
                p(class = "em-card-subtitle", "If you use ACMCalculator in surveillance bulletins or publications, please cite:")
              ),
              actionButton(ns("closeCiteBtn"), "Back to Overview", class = "btn-default btn-sm")
            ),
            tabsetPanel(
              tabPanel(
                "BibTeX",
                br(),
                p(strong("ACMCalculator Core Methodology")),
                tags$pre(id = ns("scitation"), '@Manual{handcock:ACMCalculator,
  title = {ACMCalculator: Software tools for the Statistical Analysis of Excess Mortality from All Cause Mortality Data},
  author = {Mark S. Handcock},
  year = {2021},
  address = {Los Angeles, CA},
  url = {http://hpmrg.org/}
}'),
                p(strong("ACMCalculator Graphical Interface")),
                tags$pre(id = ns("swcitation"), '@Manual{beylerian:ACMCalculator,
  title = {\\pkg{ACMCalculator}: A Graphical User Interface for Analyzing Excess Mortality from All Cause Mortality Data},
  author = {Mark S. Handcock},
  year = {2021},
  note = {\\proglang{R}~package version~0.1},
  address = {Los Angeles, CA},
  url = {https://cran.r-project.org/web/packages/WPROACM/}
}')
              ),
              tabPanel(
                "Other",
                br(),
                tags$pre("Mark S. Handcock (2021). ACMCalculator: Software tools for the Statistical Analysis of Excess Mortality from All Cause Mortality Data. URL http://hpmrg.org"),
                tags$pre("WHO Regional Office for the Western Pacific (2025). WPRO All-Cause and Excess Mortality Calculator. https://github.com/WorldHealthOrganization/ACMCalculator")
              )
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
            h3(class = "em-card-title", icon("compass"), "Resources & Support")
          ),
          tags$ul(
            style = "list-style: none; padding-left: 0; margin-bottom: 16px;",
            tags$li(
              style = "padding: 8px 0; border-bottom: 1px solid #F1F5F9;",
              icon("chart-area", style = "color:#009ADE; margin-right:8px;"),
              a("WPRO all-cause mortality dashboard", href = "https://lynx.wpro.who.int/viz/allcausedeath.asp", target = "_blank")
            ),
            tags$li(
              style = "padding: 8px 0; border-bottom: 1px solid #F1F5F9;",
              icon("github", style = "color:#00205C; margin-right:8px;"),
              a("The calculator on GitHub", href = "https://github.com/WorldHealthOrganization/ACMCalculator", target = "_blank")
            ),
            tags$li(
              style = "padding: 8px 0; border-bottom: 1px solid #F1F5F9;",
              icon("life-ring", style = "color:#009ADE; margin-right:8px;"),
              actionLink(ns("helpLink"), "User Guide & Help Documentation")
            ),
            tags$li(
              style = "padding: 8px 0;",
              icon("code", style = "color:#64748B; margin-right:8px;"),
              a("Shiny: a web application framework for R", href = "https://shiny.posit.co/", target = "_blank")
            )
          ),
          div(
            class = "em-card-subtle",
            p(
              style = "margin: 0; font-size: 12.5px; color: #475569;",
              strong("Acknowledgement: "),
              "The development of the updated ACM/EM Calculator was supported by a voluntary contribution from the Government of the Republic of Korea, through its Ministry of Health and Welfare."
            )
          )
        )
      )
    )
  )
}

about_module_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$startButton, {
      session$sendCustomMessage(type = "navigateTab", message = "Data")
    })

    observeEvent(input$startButtonLink, {
      session$sendCustomMessage(type = "navigateTab", message = "Data")
    })

    observeEvent(input$methodsLinkBtn, {
      session$sendCustomMessage(type = "navigateTab", message = "Methods")
    })

    observeEvent(input$helpLink, {
      session$sendCustomMessage(type = "navigateTab", message = "Help and Resources")
    })

    observeEvent(input$aboutButton, {
      shinyjs::show(id = "aboutbox")
      shinyjs::hide(id = "citebox")
    })

    observeEvent(input$closeCiteBtn, {
      shinyjs::show(id = "aboutbox")
      shinyjs::hide(id = "citebox")
    })

    observeEvent(input$citeButton, {
      shinyjs::toggle(id = "citebox")
      shinyjs::toggle(id = "aboutbox")
    })
  })
}
