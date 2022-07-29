# Button to download tables as .csv file

downloadCsvButton <- function(id, label) {
  ns <- NS(id)
    downloadButton(ns("csvexport"), label = label)
}

downloadCsvTable <- function(id, table) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      output$csvexport <- downloadHandler(
        filename = function() {
              paste(ns("csvexport"), ".csv", sep="")
            },
            content = function(file) {
              write.csv(table(), file, row.names = FALSE)
            }
      )
  })
}

# Button to save tables in memory

saveMtButton <- function(id, label) {
  ns <- NS(id)
  actionButton(ns("savemt"), label = label, icon = icon("database"))
}
 # Save markertable in memory. id = name of saved table, process = process step generating the table, table = new selection of markers to be saved, mt_dataTable = initial table (contains list of samples - samplemetadata), mtmetadata = history of operations, mt_list = list of all markertables, retrieved to add a new item
saveMt <- function(id, process, table, mt_dataTable, mt_list) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      observeEvent(input$savemt, {
      selectedMarkers <- table()
      samplemetadata <- mt_dataTable()[[2]]
      samplemetadata <- samplemetadata[SampleName %in% colnames(selectedMarkers[,-(1:5)]), ]
      mtmetadata <- mt_dataTable()[[3]]
      processid <- process()
      mtmetadata$process <- c(mtmetadata$process, processid)
      mt_list <- mt_list()
      mtname <- substr(ns("savemt"), 1, nchar(ns("savemt"))-7)
      mt_list[[mtname]] <- list(selectedMarkers, samplemetadata, mtmetadata)
      output$savemt <- renderUI({
        tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> Table saved'), style = "color: green")
      })
    })
  })
}

# Button to download plots as .svg file

downloadSvgButton <- function(id, label) {
  ns <- NS(id)
    downloadButton(ns("svgexport"), label = label)
}

downloadSvgPlot <- function(id, plot) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      output$svgexport <- downloadHandler(
        filename = function() {
              paste(ns("svgexport"), ".svg", sep="")
            },
            content = function(file) {
              filepath <- paste("exported_fig/", ns("svgexport"), ".svg", sep="")
              save_image(plot(), filepath)
              file.copy(filepath, file)
            }
      )
  })
}
