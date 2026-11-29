# Local Shiny app for dhsTFGBV. Runs entirely on the user's machine; no data
# are uploaded anywhere. Launch with dhsTFGBV::run_tfgbv_app().

library(shiny)
library(dhsTFGBV)

ui <- fluidPage(
  titlePanel("dhsTFGBV - TFGBV latent class explorer"),
  tags$p(
    style = "color:#555;",
    "All processing is local. Files you select are read from this computer ",
    "only and are never uploaded. DHS microdata remain subject to the DHS ",
    "Program data-use agreement."
  ),
  sidebarLayout(
    sidebarPanel(
      selectInput("preset", "Survey preset",
                  choices = c("Kenya 2025-26" = "KE_2025",
                              "Nigeria 2024"  = "NG_2024")),
      radioButtons("src", "Data source",
                   choices = c("Bundled synthetic data" = "synthetic",
                               "My DHS .dta file"        = "file")),
      conditionalPanel(
        "input.src == 'file'",
        fileInput("dta", "DHS women's recode (.dta)", accept = ".dta")
      ),
      sliderInput("kmax", "Maximum number of classes", 2, 6, 5, step = 1),
      numericInput("nrep", "Random starts", 10, min = 1, max = 100),
      checkboxInput("wt", "Use survey weight", TRUE),
      actionButton("go", "Harmonize and fit", class = "btn-primary")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Harmonized prevalence",
                 tableOutput("prev"),
                 h4("Survey-only items (excluded from shared panel)"),
                 tableOutput("surveyonly")),
        tabPanel("Fit statistics", tableOutput("fit")),
        tabPanel("Class profiles",
                 selectInput("kshow", "Classes to display", choices = NULL),
                 plotOutput("profiles", height = "420px"))
      )
    )
  )
)

server <- function(input, output, session) {

  raw <- eventReactive(input$go, {
    if (input$src == "synthetic") {
      data("tfgbv_synthetic", package = "dhsTFGBV", envir = environment())
      load_dhs_tfgbv(tfgbv_synthetic, country_preset = input$preset)
    } else {
      req(input$dta)
      load_dhs_tfgbv(input$dta$datapath, country_preset = input$preset)
    }
  })

  harmonized <- reactive(harmonize_tfgbv(raw(), country_preset = input$preset))

  fits <- reactive({
    withProgress(message = "Fitting latent class models...", {
      fit_tfgbv_lca(harmonized(), classes = 1:input$kmax,
                    weights = input$wt, nrep = input$nrep)
    })
  })

  output$prev <- renderTable({
    h <- harmonized(); dom <- attr(h, "tfgbv_domains")
    data.frame(domain = dom,
               prevalence = round(colMeans(h[, dom], na.rm = TRUE), 3))
  })

  output$surveyonly <- renderTable({
    so <- attr(harmonized(), "tfgbv_survey_only")
    if (is.null(so)) data.frame(note = "none for this survey") else so
  })

  output$fit <- renderTable({ fits()$fit })

  observeEvent(fits(), {
    updateSelectInput(session, "kshow",
                      choices = names(fits()$models),
                      selected = tail(names(fits()$models), 1))
  })

  output$profiles <- renderPlot({
    req(input$kshow)
    plot_tfgbv_profiles(fits(), k = as.integer(input$kshow))
  })
}

shinyApp(ui, server)
