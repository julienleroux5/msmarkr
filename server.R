
# Define server logic required to draw a histogram
server <- function(input, output) {
  # First tab content : file selection
  dataTable0 <- reactive(
    {
      #inFile <- input$file0
      #if (is.null(inFile)) return(NULL)
      #df <- compoundChoice(inFile$datapath)
      
      datafile <- fread("MarkerTable-230518-Atenolol (pos)-reprocess-modifiers.csv")
      #if(nom=="Diclofenac"){df <- fread("MarkerTable-230518-Diclofenac (pos)-reprocess-modifiers.csv") }
      #if(nom=="Paracetamol"){df <- fread("MarkerTable-230518-Paracetamol (pos)-reprocess-modifiers.csv") }
      #if(nom=="BisphenolA"){df <- fread("MarkerTable-290518-BisphenolA (pos)-reprocess-modifiers.csv")}
      #if(nom=="Caffeine"){df <- fread("MarkerTable-290518-Caffeine (pos)-reprocess-modifiers.csv") }
      #if(nom=="Irbesartan"){df <- fread("MarkerTable-290518-Irbesartan (pos)-reprocess-modifiers.csv") }
      
      dt <- compoundChoice(datafile)
      return(dt)
    }
  )
  
  # Render the raw data table to display it on the first panel
  output$datatable0 <- renderDataTable({
    dataTable0()
  },
  style = "bootstrap",
  filter = "top")
  

    #stat sample choice
  output$statsampleList <- renderUI({
    #selectInput("Samples", "Select sample:", samplelist())
    checkboxGroupInput("statSamples", "Select sample:", samplelist())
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
    
    
      # create dropdown menu with list of samples from the dataframe
  samplelist <- reactive({
    df <- dataTable0()
    #df$sample <- as.factor(df$sample)
    samplelist <- NULL
    samplelist <- unique(df$sample)
    #for (i in 1:nlevels(df[, "sample"])) {
    #  sample.i <- levels(df[, "sample"])[i]
    #  sample.i_df <- df[df$sample == sample.i, ]
    #  samples <- append(samples, sample.i)
    #}
    return(samplelist)
  })
  
  # render select dropdown input with detected samples from the raw dataframe
  output$sampleList <- renderUI({
    #selectInput("Samples", "Select sample:", samplelist())
    checkboxGroupInput("Samples", "Select sample:", samplelist() 
                       #,selected=samplelist()[1]
                       )
    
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
  
