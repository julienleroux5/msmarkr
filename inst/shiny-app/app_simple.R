#' Markertable Shiny Application - Version Simplifiée
#'
#' @description Version simplifiée de l'application Markertable Shiny.
#' Cette version est conçue pour fonctionner comme une application Shiny standard.
#'
#' @import shiny
#' @import bs4Dash
#' @import DT
#' @import shinyjs
#' @import plotly
#' @import ggplot2
#' @import data.table
#' @import dplyr
#' @import stringr
#' @import forcats
NULL

# Les fonctions sont déjà disponibles depuis le namespace du package
# Pas besoin de les charger avec source()

# Define UI
ui <- fluidPage(
  titlePanel("MarkerTable Analysis"),
  sidebarLayout(
    sidebarPanel(
      fileInput("file1", "Choose CSV File", accept = ".csv"),
      actionButton("load", "Load Data"),
      verbatimTextOutput("dataInfo")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Data", tableOutput("dataTable")),
        tabPanel("Summary", plotly::plotlyOutput("summaryPlot")),
        tabPanel("PCA", plotly::plotlyOutput("pcaPlot"))
      )
    )
  )
)

# Define server logic
server <- function(input, output, session) {
  
  rv <- reactiveValues(data = NULL)

  observeEvent(input$load, {
    req(input$file1)
    datafile <- fread(input$file1$datapath)
    rv$data <- markertable_prep(datafile, input$file1$name)
    output$dataInfo <- renderText({
      paste("Loaded data:", nrow(rv$data[[1]]), "markers,", ncol(rv$data[[1]]), "samples")
    })
  })

  output$dataTable <- renderTable({
    req(rv$data)
    rv$data[[3]]  # sample metadata
  })

  output$summaryPlot <- renderPlotly({
    req(rv$data)
    NbMarker(rv$data, rv$data[[3]])
  })

  output$pcaPlot <- renderPlotly({
    req(rv$data)
    dt <- rv$data[[1]]
    # Replace zeros
    for(i in seq_along(dt)) dt[[i]][dt[[i]] <= 0] <- runif(nrow(dt), 0, 0.0000000001)
    tdt <- t(dt)
    res.pca <- Morpho::prcompfast(tdt, center = TRUE, scale = TRUE)
    pcaIndPlot(res.pca, 1, 2, rv$data[[3]])
  })
}

# Create Shiny app
shinyApp(ui = ui, server = server)