#' Markertable Shiny Application
#'
#' @description Main application file for the markertable Shiny app.
#' This app provides a comprehensive interface for analyzing marker table data
#' from various sources including UNIFI, MZmine, and patRoon.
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

# Define UI
ui <- function(request) {
  ns <- NS(request)
  
  bs4DashPage(
    title = "MarkerTable Analysis",
    theme = bs4Dash::bs_theme(
      bootswatch = "cerulean",
      bg = "light",
      skin = "blue"
    ),
    navbar = bs4DashNavbar(
      title = "MarkerTable Analysis",
      bs4DashNavItem(
        tabName = "dashboard",
        icon = shiny::icon("tachometer-alt"),
        "Dashboard"
      ),
      bs4DashNavItem(
        tabName = "data",
        icon = shiny::icon("table"),
        "Data Loading"
      ),
      bs4DashNavItem(
        tabName = "preprocessing",
        icon = shiny::icon("cogs"),
        "Preprocessing"
      ),
      bs4DashNavItem(
        tabName = "summary",
        icon = shiny::icon("chart-bar"),
        "Summary Stats"
      ),
      bs4DashNavItem(
        tabName = "pca",
        icon = shiny::icon("project-diagram"),
        "PCA Analysis"
      ),
      bs4DashNavItem(
        tabName = "oplsda",
        icon = shiny::icon("chart-line"),
        "OPLS-DA"
      ),
      bs4DashNavItem(
        tabName = "foldchange",
        icon = shiny::icon("exchange-alt"),
        "Fold Change"
      ),
      bs4DashNavItem(
        tabName = "kendrick",
        icon = shiny::icon("atom"),
        "Kendrick Analysis"
      ),
      bs4DashNavItem(
        tabName = "rawplot",
        icon = shiny::icon("wave-square"),
        "Raw Data Plot"
      ),
      bs4DashNavItem(
        tabName = "degradation",
        icon = shiny::icon("vial"),
        "Degradation Products"
      )
    ),
    sidebar = bs4DashSidebar(
      width = 300,
      collapsed = FALSE,
      bs4DashSidebarMenu(
        id = ns("tabs"),
        open = "dashboard"
      )
    ),
    body = bs4DashBody(
      tabItems(
        tabItem(
          tabName = "dashboard",
          h2("MarkerTable Analysis Dashboard"),
          p("Welcome to the MarkerTable Analysis application. Use the menu above to navigate through different analysis modules.")
        ),
        tabItem(
          tabName = "data",
          h2("Data Loading"),
          fluidRow(
            column(6,
                   radioButtons(ns("dataType"), "Data Source:",
                               c("UNIFI CSV" = 1, "MZmine CSV" = 2, "RDS File" = 3, "Example Data" = 4),
                               selected = 4)
            )
          ),
          fluidRow(
            column(12,
                   conditionalPanel(
                     condition = "input.dataType == 1",
                     fileInput(ns("file0"), "Choose UNIFI CSV File", accept = ".csv")
                   ),
                   conditionalPanel(
                     condition = "input.dataType == 2",
                     fileInput(ns("file1"), "Choose MZmine CSV File", accept = ".csv")
                   ),
                   conditionalPanel(
                     condition = "input.dataType == 3",
                     fileInput(ns("file2"), "Choose RDS File", accept = ".rds")
                   )
            )
          ),
          fluidRow(
            column(12,
                   actionButton(ns("loadData"), "Load Data")
            )
          ),
          fluidRow(
            column(12,
                   h4("Current Data:"),
                   verbatimTextOutput(ns("mtname")),
                   h4("Number of Markers:"),
                   verbatimTextOutput(ns("markernumber")),
                   h4("Number of Samples:"),
                   verbatimTextOutput(ns("samplenumber")),
                   h4("Sample Metadata:"),
                   tableOutput(ns("samplemetadata"))
            )
          )
        ),
        tabItem(
          tabName = "preprocessing",
          h2("Data Preprocessing"),
          fluidRow(
            column(6,
                   checkboxInput(ns("applyRepFilter"), "Apply Replicate Filter", FALSE),
                   checkboxInput(ns("applyBlankSub"), "Subtract Blank Samples", FALSE),
                   conditionalPanel(
                     condition = "input.applyBlankSub == true",
                     selectInput(ns("blankSamples"), "Select Blank Samples:",
                                choices = NULL, multiple = TRUE)
                   )
            ),
            column(6,
                   radioButtons(ns("normMethod"), "Normalization Method:",
                               c("None" = "none", "Internal Standard" = "is", "Total Intensity" = "ti"),
                               selected = "none"),
                   conditionalPanel(
                     condition = "input.normMethod == 'is'",
                     textInput(ns("isMarker"), "Internal Standard Marker ID:", "")
                   )
            )
          ),
          fluidRow(
            column(12,
                   actionButton(ns("applyPreprocessing"), "Apply Preprocessing")
            )
          ),
          fluidRow(
            column(12,
                   h4("Preprocessed Data Info:"),
                   verbatimTextOutput(ns("prepInfo"))
            )
          )
        ),
        tabItem(
          tabName = "summary",
          h2("Summary Statistics"),
          fluidRow(
            column(6,
                   plotlyOutput(ns("nbMarkerPlot"))
            ),
            column(6,
                   plotlyOutput(ns("totalIntensityPlot"))
            )
          ),
          fluidRow(
            column(12,
                   selectInput(ns("distSamples"), "Select Samples for Distribution:",
                              choices = NULL, multiple = TRUE),
                   radioButtons(ns("distAxis"), "Distribution Axis:",
                               c("m/z" = 1, "Retention Time" = 2, "Drift Time" = 3, "log(Intensity)" = 4),
                               selected = 1),
                   plotlyOutput(ns("distributionPlot"))
            )
          ),
          fluidRow(
            column(12,
                   selectInput(ns("avgSamples"), "Select Samples for Averages:",
                              choices = NULL, multiple = TRUE),
                   tabsetPanel(
                     tabPanel("Average", tableOutput(ns("averageTable"))),
                     tabPanel("Median", tableOutput(ns("medianTable")))
                   )
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("summaryBoxplot"))
            )
          )
        ),
        tabItem(
          tabName = "pca",
          h2("PCA Analysis"),
          fluidRow(
            column(6,
                   checkboxInput(ns("pcaScale"), "Scale Data", TRUE),
                   actionButton(ns("runPCA"), "Run PCA")
            ),
            column(6,
                   numericInput(ns("pcaXdim"), "X Dimension:", 1, min = 1, max = 10),
                   numericInput(ns("pcaYdim"), "Y Dimension:", 2, min = 1, max = 10)
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("pcaIndPlot"))
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("pcaScreePlot"))
            )
          ),
          fluidRow(
            column(6,
                   numericInput(ns("pca3dXdim"), "X Dimension:", 1, min = 1, max = 10),
                   numericInput(ns("pca3dYdim"), "Y Dimension:", 2, min = 1, max = 10),
                   numericInput(ns("pca3dZdim"), "Z Dimension:", 3, min = 1, max = 10),
                   sliderInput(ns("pca3dMarkerSize"), "Marker Size:", 5, 1, 20)
            ),
            column(6,
                   actionButton(ns("runPCA3d"), "Run 3D PCA")
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("pca3dPlot"))
            )
          )
        ),
        tabItem(
          tabName = "oplsda",
          h2("OPLS-DA Analysis"),
          fluidRow(
            column(6,
                   selectInput(ns("oplsGroup1"), "Group 1 Samples:", choices = NULL, multiple = TRUE),
                   selectInput(ns("oplsGroup2"), "Group 2 Samples:", choices = NULL, multiple = TRUE)
            ),
            column(6,
                   actionButton(ns("runOPLS"), "Run OPLS-DA")
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("oplsScorePlot"))
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("oplsSPlot"))
            )
          )
        ),
        tabItem(
          tabName = "foldchange",
          h2("Fold Change Analysis"),
          fluidRow(
            column(6,
                   selectInput(ns("fcGroup1"), "Group 1 Samples:", choices = NULL, multiple = TRUE),
                   selectInput(ns("fcGroup2"), "Group 2 Samples:", choices = NULL, multiple = TRUE)
            ),
            column(6,
                   actionButton(ns("calcFC"), "Calculate Fold Change")
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("fcPlot"))
            )
          ),
          fluidRow(
            column(12,
                   selectInput(ns("fcVar"), "Variable to Plot:",
                              choices = c("mz", "RetentionTime", "DriftTime"),
                              selected = "mz"),
                   radioButtons(ns("fcPlotType"), "Plot Type:",
                               c("Density" = 1, "Histogram" = 2),
                               selected = 1),
                   plotlyOutput(ns("fcPropPlot"))
            )
          )
        ),
        tabItem(
          tabName = "kendrick",
          h2("Kendrick Mass Analysis"),
          fluidRow(
            column(6,
                   selectInput(ns("kendrickSamples"), "Select Samples:", choices = NULL, multiple = TRUE),
                   textInput(ns("kendrickRatio"), "Kendrick Ratio Group:", "CH2")
            ),
            column(6,
                   sliderInput(ns("kendrickThreshold"), "Intensity Threshold:", 0, 0, 10000),
                   numericInput(ns("kendrickThresholdNum"), "Threshold:", 0),
                   sliderInput(ns("kendrickBubbleSize"), "Bubble Size Range:", c(1, 50), 1, 100)
            )
          ),
          fluidRow(
            column(12,
                   actionButton(ns("runKendrick"), "Run Kendrick Analysis")
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("kendrickPlot"))
            )
          )
        ),
        tabItem(
          tabName = "rawplot",
          h2("Raw Data Plot"),
          fluidRow(
            column(6,
                   selectInput(ns("rawSamples"), "Select Samples:", choices = NULL, multiple = TRUE),
                   radioButtons(ns("rawPlotType"), "Plot Type:",
                               c("Scatter" = 1, "Line" = 2),
                               selected = 1)
            ),
            column(6,
                   radioButtons(ns("rawXaxis"), "X Axis:",
                               c("m/z" = 1, "Retention Time" = 2),
                               selected = 1),
                   radioButtons(ns("rawYaxis"), "Y Axis:",
                               c("Intensity" = 1, "Drift Time" = 2),
                               selected = 1)
            )
          ),
          fluidRow(
            column(12,
                   actionButton(ns("runRawPlot"), "Create Raw Plot")
            )
          ),
          fluidRow(
            column(12,
                   plotlyOutput(ns("rawPlotOutput"))
            )
          )
        ),
        tabItem(
          tabName = "degradation",
          h2("Degradation Products Analysis"),
          fluidRow(
            column(12,
                   h4("This module allows you to analyze degradation products in your marker tables."),
                   br(),
                   # The degradation products module will be rendered here
                   uiOutput(ns("degradationUI"))
            )
          )
        )
      )
    ),
    title = "MarkerTable Analysis"
  )
}

# Define server logic
server <- function(input, output, session) {
  ns <- session$ns

  # Reactive values to store data
  rv <- reactiveValues(
    dataTable0 = NULL,
    preprocessedData = NULL,
    pcaResult = NULL,
    oplsResult = NULL,
    fcValues = NULL,
    kendrickData = NULL
  )

  # Data loading
  observeEvent(input$loadData, {
    req(input$dataType)
    
    if (input$dataType == 1) {
      inFile <- input$file0
      if (!is.null(inFile)) {
        datafile <- fread(inFile$datapath)
        rv$dataTable0 <- markertable_prep(datafile, inFile$name)
      }
    } else if (input$dataType == 2) {
      inFile <- input$file1
      if (!is.null(inFile)) {
        datafile <- fread(inFile$datapath)
        rv$dataTable0 <- markertable_prep_mzmine(datafile, inFile$name)
      }
    } else if (input$dataType == 3) {
      inFile <- input$file2
      if (!is.null(inFile)) {
        datafile <- readRDS(inFile$datapath)
        rv$dataTable0 <- markertable_prep_rds(datafile, inFile$name)
      }
    } else {
      # Load example data
      datafile <- fread(system.file("extdata", "markertablePFA.csv", package = "msmarkr"))
      rv$dataTable0 <- markertable_prep(datafile, "markertablePFA.csv")
    }
  })

  # Update sample metadata choices
  observe({
    if (!is.null(rv$dataTable0)) {
      sample_names <- rv$dataTable0$samplemetadata$SampleName
      updateSelectInput(session, "distSamples", choices = sample_names)
      updateSelectInput(session, "avgSamples", choices = sample_names)
      updateSelectInput(session, "oplsGroup1", choices = sample_names)
      updateSelectInput(session, "oplsGroup2", choices = sample_names)
      updateSelectInput(session, "fcGroup1", choices = sample_names)
      updateSelectInput(session, "fcGroup2", choices = sample_names)
      updateSelectInput(session, "kendrickSamples", choices = sample_names)
      updateSelectInput(session, "rawSamples", choices = sample_names)
      updateSelectInput(session, "blankSamples", choices = sample_names)
    }
  })

  # Display basic data info
  output$mtname <- renderText({
    req(rv$dataTable0)
    if (!is.null(rv$dataTable0[[4]]$rawmtname)) {
      rv$dataTable0[[4]]$rawmtname
    } else {
      "Unknown"
    }
  })

  output$markernumber <- renderText({
    req(rv$dataTable0)
    nrow(rv$dataTable0[[1]])
  })

  output$samplenumber <- renderText({
    req(rv$dataTable0)
    ncol(rv$dataTable0[[1]])
  })

  output$samplemetadata <- renderTable({
    req(rv$dataTable0)
    rv$dataTable0[[3]]
  })

  # Preprocessing
  observeEvent(input$applyPreprocessing, {
    req(rv$dataTable0)
    
    dt <- rv$dataTable0[[1]]
    variablemetadata <- rv$dataTable0[[2]]
    samplemetadata <- rv$dataTable0[[3]]

    # Apply replicate filter
    if (input$applyRepFilter) {
      filtered <- repfilter(dt, variablemetadata, samplemetadata)
      dt <- filtered[[2]]
      variablemetadata <- filtered[[1]]
    }

    # Apply blank subtraction
    if (input$applyBlankSub && !is.null(input$blankSamples)) {
      mt_list <- list(dt, variablemetadata, samplemetadata)
      mt_filtered <- substractblank(mt_list, input$blankSamples)
      dt <- mt_filtered[[1]]
      variablemetadata <- mt_filtered[[2]]
      samplemetadata <- mt_filtered[[3]]
    }

    # Apply normalization
    if (input$normMethod == "is" && nzchar(input$isMarker)) {
      dt <- ISNormalization(dt, input$isMarker)
    } else if (input$normMethod == "ti") {
      dt <- TINormalization(dt)
    }

    rv$preprocessedData <- list(dt, variablemetadata, samplemetadata, rv$dataTable0[[4]])
  })

  output$prepInfo <- renderText({
    req(rv$preprocessedData)
    paste("Preprocessed data:", nrow(rv$preprocessedData[[1]]), "markers,", 
          ncol(rv$preprocessedData[[1]]), "samples")
  })

  # Summary statistics
  output$nbMarkerPlot <- renderPlotly({
    req(rv$dataTable0)
    NbMarker(rv$dataTable0, rv$dataTable0[[3]])
  })

  output$totalIntensityPlot <- renderPlotly({
    req(rv$dataTable0)
    totalIntensity(rv$dataTable0, rv$dataTable0[[3]])
  })

  output$distributionPlot <- renderPlotly({
    req(input$distSamples, rv$dataTable0)
    datamatrix <- cbind(rv$dataTable0[[2]], rv$dataTable0[[1]])
    distribution(datamatrix, input$distSamples, input$distAxis)
  })

  output$averageTable <- renderTable({
    req(input$avgSamples, rv$dataTable0)
    datamatrix <- cbind(rv$dataTable0[[2]], rv$dataTable0[[1]])
    Propaverage(datamatrix, input$avgSamples)
  })

  output$medianTable <- renderTable({
    req(input$avgSamples, rv$dataTable0)
    datamatrix <- cbind(rv$dataTable0[[2]], rv$dataTable0[[1]])
    Propmedian(datamatrix, input$avgSamples)
  })

  output$summaryBoxplot <- renderPlotly({
    req(rv$dataTable0)
    datamatrix <- cbind(rv$dataTable0[[2]], rv$dataTable0[[1]])
    dtstackfiltered <- melt(datamatrix, id = c("PrimaryId", "mz", "RetentionTime", "DriftTime"))
    summaryBoxplots(dtstackfiltered)
  })

  # PCA analysis
  observeEvent(input$runPCA, {
    req(rv$preprocessedData)
    dt <- rv$preprocessedData[[1]]
    rv$pcaResult <- pcaCalc(list(dt), input$pcaScale)
  })

  output$pcaIndPlot <- renderPlotly({
    req(rv$pcaResult, rv$preprocessedData)
    pcaIndPlot(rv$pcaResult, input$pcaXdim, input$pcaYdim, rv$preprocessedData[[3]])
  })

  output$pcaScreePlot <- renderPlotly({
    req(rv$pcaResult)
    screePlot(rv$pcaResult)
  })

  observeEvent(input$runPCA3d, {
    req(rv$pcaResult, rv$preprocessedData)
    output$pca3dPlot <- renderPlotly({
      pca3dIndPlot(rv$pcaResult, input$pca3dXdim, input$pca3dYdim, input$pca3dZdim, 
                  input$pca3dMarkerSize, rv$preprocessedData[[3]])
    })
  })

  # OPLS-DA analysis
  observeEvent(input$runOPLS, {
    req(input$oplsGroup1, input$oplsGroup2, rv$preprocessedData)
    
    # Create factors vector
    all_samples <- rv$preprocessedData[[3]]$SampleName
    factors <- rep(1, length(all_samples))
    names(factors) <- all_samples
    factors[names(factors) %in% input$oplsGroup2] <- 2
    
    dt <- rv$preprocessedData[[1]]
    rv$oplsResult <- oplsCalc(list(dt), factors, rv$preprocessedData[[2]])
  })

  output$oplsScorePlot <- renderPlotly({
    req(rv$oplsResult)
    samplenames <- rv$preprocessedData[[3]]$SampleName
    groups <- rv$preprocessedData[[3]]$GroupID
    oplsScorePlot(rv$oplsResult, samplenames, groups)
  })

  output$oplsSPlot <- renderPlotly({
    req(rv$oplsResult, rv$preprocessedData)
    splot_data <- oplsSPlotCalc(rv$preprocessedData[[2]], rv$oplsResult)
    oplsSPlot(splot_data, "scattergl", 1)
  })

  # Fold change analysis
  observeEvent(input$calcFC, {
    req(input$fcGroup1, input$fcGroup2, rv$preprocessedData)
    rv$fcValues <- fcValuesCalc(rv$preprocessedData, input$fcGroup1, input$fcGroup2)
  })

  output$fcPlot <- renderPlotly({
    req(rv$fcValues)
    fcPlotGen(rv$fcValues)
  })

  output$fcPropPlot <- renderPlotly({
    req(rv$fcValues, rv$preprocessedData, input$fcVar, input$fcPlotType)
    fcpropPlot(rv$fcValues, rv$preprocessedData, input$fcVar, input$fcPlotType)
  })

  # Kendrick analysis
  observeEvent(input$runKendrick, {
    req(input$kendrickSamples, rv$preprocessedData, input$kendrickRatio)
    
    # Calculate Kendrick masses
    masses <- kendrickMassCalc(input$kendrickRatio)
    datamatrix <- cbind(rv$preprocessedData[[2]], rv$preprocessedData[[1]])
    rv$kendrickData <- calcKendrick(datamatrix, masses)
  })

  output$kendrickPlot <- renderPlotly({
    req(rv$kendrickData)
    kendrickPlot(rv$kendrickData, input$kendrickThresholdNum, input$kendrickBubbleSize)
  })

  # Raw data plot
  observeEvent(input$runRawPlot, {
    req(input$rawSamples, rv$preprocessedData)
    datamatrix <- cbind(rv$preprocessedData[[2]], rv$preprocessedData[[1]])
    output$rawPlotOutput <- renderPlotly({
      rawPlot(datamatrix, input$rawSamples, input$rawPlotType, input$rawXaxis, input$rawYaxis)
    })
  })

  # Degradation Products Module
  degradationProductsServer(input, output, session, rv$preprocessedData)
}

# Create Shiny app
markertableApp <- function() {
  shinyApp(ui = ui, server = server)
}

# Run the application
if (interactive()) {
  markertableApp()
}