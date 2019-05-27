# Define server logic
server <- function(input, output, session) {
  options(shiny.maxRequestSize=100*1024^2)

# First panel content : file selection. Calling markertablePrep function from load-data.R
# =======================
 
  # dropdown menu for plot type
#  dataType <- reactive({
#    if(input$datatype == 1) {datatype <- "csv"}
#    else {datatype <- "rds"}
#    return(datatype)
#  })
  
   dataTable0 <- reactive(
    {
      inFile <- input$file0
      if (is.null(inFile)) return(NULL)
      if (input$dataType == 1) {
        datafile <- fread(inFile$datapath)
        dt <- markertablePrep(datafile)
      }
      else {
        datafile <- readRDS(inFile$datapath)
        dt <- markertablePrepRds(datafile)
      }
      

      
      return(dt)
    }
  )
  dataTable1 <- reactive(
    {
      inFile <- input$file1
      if (is.null(inFile)) return(NULL)
      datafile <- readRDS(inFile$datapath)

      dt <- markertablePrepRds(datafile)
      return(dt)
    }
  )
  samplemetadata <- reactive(
    {
      if (!is.null(dataTable0())) return(dataTable0()[[2]])
      if (!is.null(dataTable1())) return(dataTable1()[[2]])
      #colnames(dataTable0())[6:ncol(dataTable0())]
    }
  )
  # render number of markers
  output$markernumber <- renderText({
    dataTable0()[[1]][,.N]
  })
  # render number of samples
  output$samplenumber <- renderText({
    ncol(dataTable0()[[1]])-5
  })
  # render text list of samples
 # output$samplelist <- renderText({
#    paste(samplelist(),"; ")
 # })
  # Render the sample metadata table to display it on the first panel
  output$samplemetadata <- renderTable({
    samplemetadata()
  },
  style = "bootstrap",
  filter = "top",
  options = list(scrollX = TRUE)
  )
  samplelist <- reactive(
    {
      return(dataTable0()[[2]][[1]])
      #colnames(dataTable0())[6:ncol(dataTable0())]
    }
  )

  # Render the raw data table to display it on the first panel
  output$datatable0 <- renderDataTable({
    dataTable0()[[1]]
  },
  style = "bootstrap",
  filter = "top",
  options = list(scrollX = TRUE)
  )

# 2nd panel - W4M files download
# ==============================
  # export files ready for Workflow4metabolomics: 3 files datamatrix.tsv, variablemetadata.tsv, samplemetadata.tsv
  # The 3 tsv files are zipped into one archive using zip package
  # function to download data matrix as a tsv file when clicking the button:
  output$downloadW4MDatamatrix <- downloadHandler(

    filename = "W4Mfiles.zip",
    content = function(file) {
      library(zip)
      datamatrix <- dataTable0()[[1]]
      variablemetadata <- datamatrix[,1:5]
      datamatrix <- datamatrix[,-(2:5)]

      fwrite(datamatrix, "datamatrix.tsv", sep="\t")
      fwrite(dataTable0()[[2]], "samplemetadata.tsv", sep="\t")
      fwrite(variablemetadata, "variablemetadata.tsv", sep="\t")

      Zip_Files <- list.files(path = getwd(), pattern = ".tsv$")
      zip::zip(zipfile = file, files = Zip_Files)
    }
  )

# Preprocess panel
# ================

# Plots panel
# ===========

# raw plot
# --------

  output$rawsampleList <- renderUI({
    #selectInput("Samples", "Select sample:", samplelist())
    checkboxGroupInput("Samples", "Select sample(s)", (samplelist())
                       ,selected=samplelist()[1]
    )
  })

  rawselectedSample <- eventReactive(input$rawsampleList, {
    intens <- dataTable0()[,.input$Samples]
    return(intens)
  })
  selecteddata <- reactive({
    datamatrix <- dataTable0()[[1]]
    datamatrix[,input$Samples, with=F]
  })

output$rawPlotly3D <- renderPlotly({
    req(input$Samples)
    plotly3Dscatter(dataTable0()[[1]], input$Samples, input$intensitythreshold, input$bubblesize, session)
  })
  output$rawPlotly <- renderPlotly({
    req(input$Samples)
    plotly2Dscattergl(dataTable0()[[1]], input$Samples, input$xaxis, input$yaxis, input$intensitythreshold, input$bubblesize, session)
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


    # render select checkbox input with detected samples from the raw dataframe
    output$kendricksampleList <- renderUI({
    #selectInput("Samples", "Select sample:", samplelist())
    checkboxGroupInput("Samples", "Select sample:", (samplelist())
                       ,selected=samplelist()[1]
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
      RawKendrickPlot(selectedSample(), "RetentionTime", "m/z", type=plotType())
  })
    # render plotly Kendrick plot
    output$kendrickPlotly <- renderPlotly({
      RawKendrickPlot(selectedSample(), type=plotType())
    })


# Stats panel
# ===========

# PCA
# ---

    #PCA sample choice
  output$statsampleList <- renderUI({
    #selectInput("Samples", "Select sample:", samplelist())
    checkboxGroupInput("statSamples", "Select sample(s):", samplelist(),
                      , selected=samplelist())
  })
  #return data table with intensities for samples selected by user in statSamples input
  statselectedSamples <- eventReactive(input$statSamples, {
    statdt <- dataTable0()[[1]][,input$statSamples, with=F]
    return(statdt)
  })

  res.pca <- eventReactive(input$pcaplotbutton,
    {
      req(input$statSamples)
      res.pca <- pcaCalc(statselectedSamples(), input$scale)
      return(res.pca)
    }
  )

    #PCA plot
  output$pcaIndPlotly <- renderPlotly({
      pcaIndPlot(res.pca(), input$xdim, input$ydim, samplemetadata())
    })
    output$screePlotly <- renderPlotly({
        screePlot(res.pca())
      })
    output$pcaVarPlotly <- renderPlotly({
      pcaVarPlot(res.pca(), input$xdim, input$ydim)
    })



output$selectedSamples <- renderText({
      input$Samples
    })
    output$markerSummaryPlotly <- renderPlotly({
      markerSummaryPlot(dataTable0()[[1]], input$selectedmarker)
    })
    output$selectedmarker <- renderUI({
      #datatable <- dataTable0()[[1]]
      textInput("selectedmarker", "Enter a marker ID")
    }) 
}
