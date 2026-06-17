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
              showModal(modalDialog("Preparing the download as CSV table, please wait...", footer=NULL, easyClose = T))
              write.csv(table(), file, row.names = FALSE)
              removeModal()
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
      selectedMarkers <- table()[[1]]
      variablemetadata <- table()[[2]]
      samplemetadata <- mt_dataTable()[[3]]
      samplemetadata <- samplemetadata[SampleName %in% colnames(selectedMarkers), ]
      mtmetadata <- mt_dataTable()[[4]]
      processid <- process()
      mtmetadata$process <- c(mtmetadata$process, processid)
      mt_list <- mt_list()
      mtname <- substr(ns("savemt"), 1, nchar(ns("savemt"))-7)
      mt_list[[mtname]] <- list("dt" = selectedMarkers, "variablemetadata" = variablemetadata, "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
      output$savemt <- renderUI({
        tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> Table saved'), style = "color: green")
      })
    })
  })
}

# Button to download marker tables as csv (Unifi format)

downloadMtButton <- function(id, label) {
  ns <- NS(id)
  downloadButton(ns("downloadmt"), label = label)
}

# Download marker tables as csv (Unifi format). table = marker table to be saved, mt_dataTable = parent mt_dataTable to get samplemetadata.
downloadMt <- function(id, table, mt_dataTable) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      output$downloadmt <- downloadHandler(

        filename = function() {
              paste(ns("mt"), ".csv", sep="")
            },
        content = function(file) {
          showModal(modalDialog("Preparing the download as CSV table, please wait...", footer=NULL, easyClose = TRUE))
          on.exit(removeModal())
          tdt <- table()[[1]]
          variablemetadata <- table()[[2]]
          samplemetadata <- mt_dataTable()[[3]]
          samplemetadata <- samplemetadata[SampleName %in% colnames(tdt), ]
          tdt = cbind(variablemetadata, tdt)
          dt <- transpose(tdt)
          cols <- as.data.frame(names(tdt))
          cols <- as.data.frame(cols[-1,])
          names(cols) <- "PrimaryId"
          nulls <- rep(NA, length(variablemetadata) - 1)
          nulls <- as.data.frame(cbind(nulls,nulls,nulls))
          names(nulls) <- names(samplemetadata)
          samplemetadata <- rbind(nulls, samplemetadata)
          samplemetadata['Item description'] <- NA
          samplemetadata['Gender'] <- NA
          samplemetadata['Species'] <- NA
          samplemetadata['Dose'] <- NA
          samplemetadata['Study ID'] <- NA
          samplemetadata['Subject ID'] <- NA
          samplemetadata <- samplemetadata[,-1]
          colnames(samplemetadata)[1] <- "Group ID"
          colnames(samplemetadata)[2] <- "Sample type"
          top <- cbind(cols, samplemetadata)
          top2 <- rbind(names(top), top)
          names(top2) <- NULL
          finaldt <- cbind(top2, dt)
          write.table(finaldt, file, row.names = FALSE, col.names=FALSE)
        }
      )
    })
  }

# Button to download plots (only plotly objects) as .svg file

downloadSvgButton <- function(id, label) {
  ns <- NS(id)
    downloadButton(ns("svgexport"), label = label)
}

downloadSvgPlot <- function(id, plot) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      if (!file.exists("exported_fig")) {
        dir.create("exported_fig")
      }
      output$svgexport <- downloadHandler(
        filename = function() {
              paste(ns("svgexport"), ".svg", sep="")
            },
            content = function(file) {
              showModal(modalDialog("Downloading SVG plot, please wait...", footer=NULL, easyClose = TRUE))
              on.exit(removeModal())
              filepath <- paste("exported_fig/", ns("svgexport"), ".svg", sep="")
              save_image(plot(), filepath)
              file.copy(filepath, file)
            }
      )
  })
}

# Button to download objects as .RDS file

downloadRdsButton <- function(id, label) {
  ns <- NS(id)
    downloadButton(ns("rdsexport"), label = label)
}

downloadRdsObject <- function(id, object) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      output$rdsexport <- downloadHandler(
        filename = function() {
              paste(ns("rdsexport"), ".RDS", sep="")
            },
            content = function(file) {
              showModal(modalDialog("Preparing the object as RDS file, please wait...", footer=NULL, easyClose = TRUE))
              on.exit(removeModal())
              saveRDS(object(), file)
            }
      )
  })
}
