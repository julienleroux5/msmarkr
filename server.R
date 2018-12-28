
# Define server logic required to draw a histogram
server <- function(input, output) {
  # First tab content : file selection. Calling markertableImport function from load-data.R
  dataTable0 <- reactive(
    {
      #inFile <- input$file0
      #if (is.null(inFile)) return(NULL)
      #df <- compoundChoice(inFile$datapath)

      datafile <- fread("MarkerTable-ozone-pos.csv")
      dt <- markertablePrep(datafile)
      return(dt)
    }
  )
  samplemetadata <- reactive(
    {
      return(dataTable0()[[2]])
      #colnames(dataTable0())[6:ncol(dataTable0())]
    }
  )
  # render number of markers
  output$markernumber <- renderText({
    nrow(dataTable0()[[1]])
  })
  # render number of samples
  output$samplenumber <- renderText({
    ncol(dataTable0()[[1]])-5
  })
  # render text list of samples
 # output$samplelist <- renderText({
#    paste(samplelist(),"; ")
 # })
  # Render the raw data table to display it on the first panel
  output$samplemetadata <- renderTable({
    samplemetadata()
  },
  style = "bootstrap",
  filter = "top",
  options = list(scrollX = TRUE)
  )
# render select dropdown input with detected samples from the raw dataframe
output$sampleList <- renderUI({
#selectInput("Samples", "Select sample:", samplelist())
checkboxGroupInput("Samples", "Select sample:", samplelist()
                   #,selected=samplelist()[1]
                   )

})

  # Render the raw data table to display it on the first panel
  output$datatable0 <- renderDataTable({
    dataTable0()[[1]]
  },
  style = "bootstrap",
  filter = "top",
  options = list(scrollX = TRUE)
  )


    #stat sample choice
  output$statsampleList <- renderUI({
    #selectInput("Samples", "Select sample:", samplelist())
    checkboxGroupInput("statSamples", "Select sample:", samplemetadata()[,1])
  })
  statselectedSample <- eventReactive(input$statSamples, {
    statdf <- dataTable0()[which(dataTable0()$sample==input$statSamples) & dataTable0()$value != 0,]
    return(statdf)
  })

  #stat plot

  output$statplot <- renderPlot({
    StatPlot(statselectedSample(), type=statplotType())
  })
  output$rawPlotly <- renderPlotly({
    StatPlot(statselectedSample(), type=statplotType())
  })

  #raw plot

  output$rawsampleList <- renderUI({
    #selectInput("Samples", "Select sample:", samplelist())
    checkboxGroupInput("rawSamples", "Select sample:", samplelist())

  })

  rawselectedSample <- eventReactive(input$rawSamples, {
    rawdf <- dataTable0()[which(dataTable0()$sample==input$rawSamples) & dataTable0()$value != 0,]
    return(rawdf)
  })

  rawplotType <- reactive({
    if(input$rawplottype == 1) {pt <- "classic"}
    else {pt <- "plotly"}
    return(pt)
  })

  selectedxaxis <- reactive({
    xaxis <- input$xaxis
    return(xaxis)
  })
  selectedyaxis <- reactive({
    yaxis <- input$yaxis
    return(yaxis)
  })


  output$rawplot <- renderPlot({
    RawPlot(rawselectedSample(), selectedxaxis, selectedyaxis, type=rawplotType())
  })
  output$rawPlotly <- renderPlotly({
    RawPlot(rawselectedSample(), selectedxaxis, selectedyaxis, type=rawplotType())
  })


  # calculate KM, NKM, KMD and add columns to a kendrickResults table

  kendrickResults <- reactive({
    df <- dataTable0()
    ratiogroup <- input$ratiogroup
    calculKendrick(df, ratiogroup)
  })
  # dropdown menu for plot type
  plotType <- reactive({
    if(input$plottype == 1) {pt <- "classic"}
    else {pt <- "plotly"}
    return(pt)
    })




  #Choose sample

  selectedSample <- eventReactive(input$calculbutton, {
    df <- kendrickResults()[which(kendrickResults()$sample==input$Samples) & kendrickResults()$value != 0,]
    return(df)
  })

  #Button : plot for the selected sample and formula

  #kendrickPlot <- eventReactive(input$calculbutton, {

  #})

    # render classic Kendrick plot
    output$kendrickPlot <- renderPlot({
      RawKendrickPlot(selectedSample(), type=plotType())
  })
    # render plotly Kendrick plot
    output$kendrickPlotly <- renderPlotly({
      RawKendrickPlot(selectedSample(), type=plotType())
    })

}
