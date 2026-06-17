`%then%` <- function(a, b) {
  if (is.null(a)) b else a
}


# Define server logic
server <- function(input, output, session) {
  
  # ============================================================================
  # GESTION D'ERREURS GLOBALE - AJOUT IMPORTANT
  # ============================================================================
  
  options(shiny.maxRequestSize=2000*1024^2)

  # Afficher les erreurs dans l'UI sans couper l'appli
 options(shiny.sanitize.errors = FALSE)

  # Logger les erreurs sans crasher la session
  options(shiny.error = function() {
    cat("\n=== ERREUR SHINY DÉTECTÉE ===\n")
    traceback()
  })

  # Intercepter les erreurs non gérées pour éviter le crash de session
  session$onSessionEnded(function() {
    cat("Session terminée\n")
  })

   options(warn = 1)

  # First panel content : file selection. Calling markertablePrep function from load-data.R
  # =======================
  
  #  dropdown menu for plot type
  # dataType <- reactive({
  #   if(input$datatype == 1) {datatype <- "csv"}
  #   else {datatype <- "rds"}
  #   return(datatype)
  # })
  
  dataTable0 <- reactive(
    {
      if (input$dataType == 1) {
        inFile <- input$file0
        if (is.null(inFile)) return(NULL)
        datafile <- fread(inFile$datapath)
        dt <- markertablePrep(datafile, inFile$name)
      }
      else if (input$dataType == 2) {
        inFile <- input$file1
        if (is.null(inFile)) return(NULL)
        datafile <- fread(inFile$datapath)
        dt <- markertablePrepMzmine(datafile, inFile$name)
      }
      else if (input$dataType == 3) {
        inFile <- input$file2
        if (is.null(inFile)) return(NULL)
        datafile <- readRDS(inFile$datapath)
        dt <- markertablePrepRds(datafile, inFile$name)
      }
      else {
        datafile <- fread("markertablePFA.csv")
        dt <- markertablePrep(datafile, "markertablePFA.csv")
      }
      return(dt)
    }
  )
  
  samplemetadata <- reactive(
    {
      if (!is.null(dataTable0())) return(dataTable0()[[3]])
    }
  )
  
  # show markertable name
  output$mtname <- renderText({
    req(dataTable0())
    if (!is.null(dataTable0()[[4]]$rawmtname)) {
      dataTable0()[[4]]$rawmtname
    } else {
      "Unknown"
    }
  })
  
  # render number of markers
  output$markernumber <- renderText({
    req(dataTable0())
    nrow(dataTable0()[[1]])
  })
  
  # render number of samples
  output$samplenumber <- renderText({
    req(dataTable0())
    ncol(dataTable0()[[1]])
  })
  
  # Render the sample metadata table to display it on the first panel
  output$samplemetadata <- renderTable(
    samplemetadata()
  )
  
  observeEvent(mt_dataTable(), {
    if(!is.null(samplemetadata())) {
      output$importationInfobox <- renderInfoBox({
        infoBox("Importation completed",
                HTML('<p style="display:inline">Check the imported data in the</p><a href="#" onclick = "openTab(\'markertables\')" style="display:inline; text-decoration:underline; color:white"> available marker tables</a><p style="display:inline"> tab</p>'),
                icon = icon("thumbs-up", lib = "glyphicon"), color = "success", fill = T
        )
      })
    }
  })
  
  # W4M files download
  # ==============================
  # export files ready for Workflow4metabolomics: 3 files datamatrix.tsv, variablemetadata.tsv, samplemetadata.tsv
  # The 3 tsv files are zipped into one archive using zip package
  # function to download data matrix as a tsv file when clicking the button:
  output$downloadW4MDatamatrix <- downloadHandler(
    
    filename = "W4Mfiles.zip",
    content = function(file) {
      library(zip)
      datamatrix <- mt_dataTable()[[1]]
      variablemetadata <- mt_dataTable()[[2]]
      samplemetadata <- mt_dataTable()[[3]]
      
      fwrite(datamatrix, "datamatrix.tsv", sep="\t")
      fwrite(samplemetadata, "samplemetadata.tsv", sep="\t")
      fwrite(variablemetadata, "variablemetadata.tsv", sep="\t")
      
      Zip_Files <- list.files(path = getwd(), pattern = ".tsv$")
      zip::zip(zipfile = file, files = Zip_Files)
    }
  )
  
  # UNIFI API panel
  # ================
  
  observeEvent(input$opensshtunnels, {
    SysName <- Sys.info()['sysname']
    
    if(SysName=="Linux"){
      system("nohup sh unifi-ssh.sh", intern = FALSE, wait = TRUE, ignore.stdout = FALSE, ignore.stderr = FALSE)
      exitcode = system("echo $?", intern = FALSE, wait = FALSE)
      if(exitcode == 0) {
        output$sshconnectionstatus <- renderUI({
          tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> Connected'), style = "color: green")
        })
      } else {
        output$sshconnectionstatus <- renderUI({
          tags$span(HTML('<i class="fa fa-exclamation" style = "color:red;"></i> Error'), style = "color: red")
        })
      }
    } else {
      output$sshconnectionstatus <- renderUI({
        tags$span(HTML(paste("Error: No cmd given for", SysName, ". Please launch SSH tunnel from command line.")), style = "color: red")
      })
    }
    
  })
  
  observeEvent(input$closesshtunnels, {
    SysName <- Sys.info()['sysname']
    
    if(SysName=="Linux"){
      system("nohup sh close-ssh-tunnels.sh", intern = FALSE, wait = TRUE, ignore.stdout = FALSE, ignore.stderr = FALSE)
      exitcode = system("echo $?", intern = FALSE, wait = FALSE)
      if(exitcode == 0) {
        output$sshconnectionstatus <- renderUI({
          tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> Disconnected'), style = "color: green")
        })
      } else {
        output$sshconnectionstatus <- renderUI({
          tags$span(HTML('<i class="fa fa-exclamation" style = "color:red;"></i> Error'), style = "color: red")
        })
      }
    } else {
      output$sshconnectionstatus <- renderUI({
        tags$span(HTML(paste("Error: No cmd given for", SysName)), style = "color: red")
      })
    }
  })
  
#  observeEvent(input$connecttounifi, {
#    js$getToken(input$authorizationurl)
#  })
  
  observeEvent(input$usetoken, {
    js$useToken()
  })

  # Token callback for UNIFI OAuth path
  observeEvent(input$tokenCallback, {
              output$tokencallback <- renderText(input$tokenCallback)
              # output$authedtext2 <- renderText(jsonlite::prettify(jsonlite::toJSON(input$tokenValidated1, auto_unbox = TRUE),4))
              output$authed <- renderUI({
                  tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> Connected'), style = "color: green")
              })
          }, ignoreNULL = TRUE)

  rv = reactiveValues()

    # Dynamic URL fields depending on platform
  output$dynamic_serverurl <- renderUI({
    if (isTRUE(input$unifi_platform == 1)) {
      textInput("serverurl", label = "Server URL",
                value = "http://localhost:50034/unifi/v1",
                placeholder = "http://localhost:50034/unifi/v1")
    } else {
      textInput("serverurl", label = "Server URL",
                value = "https://localhost:48505/unifi/v1",
                placeholder = "https://localhost:48505/unifi/v1")
    }
  })

  output$dynamic_authorizationurl <- renderUI({
    if (isTRUE(input$unifi_platform == 1)) {
      textInput("authorizationurl", label = "Authorization URL",
                value = "http://localhost:50333/identity/connect/token",
                placeholder = "http://localhost:50333/identity/connect/token")
    } else {
      textInput("authorizationurl", label = "Identity URL",
                value = "https://localhost:48333/connect/token",
                placeholder = "https://localhost:48333/connect/token")
    }
  })

  observeEvent(input$connecttounifi, {
    spsComps::shinyCatch({
        rv$con = arcMS::create_connection_params(apihosturl = input$serverurl, identityurl = input$authorizationurl, username = input$unifiuser, password = input$unifipwd)
    }, prefix = "", blocking_level = "error")
    })

  observeEvent(rv$con, {
    if(!is.null(rv$con)) {
      output$connectionInfobox <- shinydashboard::renderInfoBox({
      shinydashboard::infoBox("Connected to the UNIFI API",
      tags$span(p("Load and navigate into folders below", style = "display: inline")),
        icon = icon("thumbs-up", lib = "glyphicon"), color = "green", fill = T
      )
    })
    }
  })

  observeEvent(input$loadfolders, {

    if (is.null(rv$con)) {
        js$loadFolders('foldersDiv')
    }
    else {
            rv$folders = arcMS::folders_search(rv$con)
            nodes = makeNodes(rv$folders$path)
            output$jstreefolders <- jsTreeR::renderJstree(suppressMessages(jsTreeR::jstree(nodes, theme = "proton")))
         }
      })

  observe({
        rv$sel = input[["jstreefolders_selected"]]
    })

  output$folders <- renderUI({
    tags$span(HTML('<div id="foldersDiv"></div>'))
  })
  analysisList <- shiny::eventReactive({
    input$folders_sel_datatable
    input$jstreefolders_selected
    1
    }, {

          if(length(input$jstreefolders_selected) != 0) {
    df = rv$folders
    selfolder = input$jstreefolders_selected[[1]]$text
    folderid = df[df$name %in% selfolder,]
    folderid = folderid[,c("id")]
    rv$analysislist = arcMS::analysis_search(folderid, rv$con)
    analysisList <- data.table::as.data.table(rv$analysislist)
    return(analysisList)
    } else {

    # Handle case when no folder is selected or JSON is invalid
    if (is.null(input$folders_sel_datatable) || input$folders_sel_datatable == "") {
      return(data.table::data.table(Id = character(), UnifiId = character(), 
                                    `Item Type` = character(), `Item Name` = character(),
                                    Description = character(), JSON = character()))
    }
    
    # Try to parse JSON with error handling
    tryCatch({
      analyses <- jsonlite::fromJSON(input$folders_sel_datatable)
      analysisList <- as.data.table(analyses)
      setnames(analysisList, new = c("Id", "UnifiId", "Item Type", "Item Name", "Description", "JSON"));
      return(analysisList)
    }, error = function(e) {
      # Return empty data.table if JSON parsing fails
      return(data.table::data.table(Id = character(), UnifiId = character(), 
                                    `Item Type` = character(), `Item Name` = character(),
                                    Description = character(), JSON = character()))
    })
    # folders <- input$folders_sel_datatable
    # cat(as.character(input$folders_sel_datatable))
    # cat(folders)
    # request <- lapply(input$folders_sel_datatable, jsonlite::fromJSON)
    # cat(request)
  # foldersList <- lapply(request, function(x) {
  #   x[sapply(x, is.null)] <- NA
  #   # as.data.frame(t(x))
  #   unlist(x)
  # })

    # foldersList <- jsonlite::fromJSON(folders, simplifyDataFrames=TRUE, flatten=T)
    # foldersList <- purrr::map(folders, jsonlite::fromJSON)
    # cat(foldersList)
    # foldersDt <- as.data.table(folders)
  # folders_sel_dataTable <- reactive({
    # req(input$availablemarkertables)
    # folders_sel_datatable <-
    # return(folders_sel_datatable)
    }
  })

  analysisDt <- reactive({
    req(analysisList())
    analysisDt1 <- analysisList()
    # Handle empty data.table case
    if (nrow(analysisDt1) == 0) {
      return(data.table::data.table(id = character(), name = character(), description = character()))
    }
    
    # Handle both arcMS (lowercase) and JSON (mixed case) column names
    cols <- names(analysisDt1)
    id_col <- if ("id" %in% cols) "id" else if ("Id" %in% cols) "Id" else "UnifiId"
    name_col <- if ("name" %in% cols) "name" else if ("Name" %in% cols) "Name" else "Item Name"
    desc_col <- if ("description" %in% cols) "description" else "Description"
    analysisDt <- analysisDt1[, .(id = get(id_col), name = get(name_col), description = get(desc_col))]
    return(analysisDt)
  })

  output$analysis_datatable <- DT::renderDT(
    analysisDt(),
    selection = "single"
  )
  
  # the selected analysis from Unifi
  selAnalysis <- reactive({
    req(input$analysis_datatable_rows_selected)
    s = input$analysis_datatable_rows_selected
    analysisList <- analysisList()
    if(length(s)) {
      sel <- analysisList[s,]
    }
    return(sel)
  })
  
  # when an analysis is selected, compare it to the markertable loaded (number of samples, sample nanes)
  # reactive values needed to get values without rendering
  checkAnalysisResult <- reactiveValues()
  samplesList <- reactiveValues()
  
  observeEvent(selAnalysis(), {
    output$selAnalysisBef <- renderUI({
      p("Selected Analysis:")
    })
    sel <- selAnalysis()

      output$selAnalysis <- renderText({
        req(input$analysis_datatable_rows_selected)
        sel <- unlist(sel[,c("name")])
        sel
      })
      analysisId <- unlist(sel[,c("id")])
      # analysisId <- jsonlite::toJSON(unlist(sel[,c("UnifiId")]))

    if (is.null(rv$con)) {
      js$loadSamples(folderId)
    } else {
      rv$samples_list <- arcMS::get_samples_list(analysisId, rv$con)
    }

      observeEvent(
        {input$samples_datatable
        rv$samples_list
        1
        }, {
        # require that some markertable is loaded or else the checkAnalysis() function will return an error
      if (!is.null(dataTable0())) {
        # req(samplemetadata())
        if (!is.null(input$samples_datatable)) {
          samples <- jsonlite::fromJSON(input$samples_datatable)
          samplesList$list <- as.data.table(samples)
          setnames(samplesList$list, new = c('Item ID In Folder', 'ID', 'Type', 'Sample Type', 'Name', 'Description', 'Well Position', 'Acquisition Run Time', 'Injection Volume', 'Replicate Number', 'JSON'))
          checkAnalysisResult$result <- checkAnalysis(samplesList$list, mt_samplemetadata$samplemetadata)
          
        } else {
          samples <- rv$samples_list
          samplesList$list <- as.data.table(samples)
          samplenames = samplesList$list[,c("sampleName")]
          smpmetadata = mt_samplemetadata$samplemetadata
          checkAnalysisResult$result <- checkAnalysis(samplenames, smpmetadata)
         }

        # Only parse JSON details when available (old UNIFI / JS path)
        if ("JSON" %in% names(samplesList$list)) {
          list <- samplesList$list
          res <- jsonlite::fromJSON(paste0("[", paste(unlist(list$JSON), collapse = ","), "]"), flatten = TRUE)
          setDT(res)
          samplesList$details <- res
        }
      }
    })
  }, ignoreNULL = TRUE)
  
  observe({
    
    output$analysisCheck <- renderUI({
      req(checkAnalysisResult$result)
      if (checkAnalysisResult$result == T) {
        tagList(
          tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> The selected Analysis matches the loaded marker table'), style = "color: green"),
          p(strong("Drift time conversion to CCS values : Please select a sample in the following table and then click on the Convert button"))
        )
      }
      else {
        tags$span(HTML('<i class="fa fa-exclamation" style = "color:red;"></i> The selected Analysis does not match the loaded marker table. You should select the correct Analysis or try exporting the markertable again from the Analysis in Unifi.'), style = "color: red")
      }
    })
  })
  # needed to reset selection of rows
  proxySelAn = dataTableProxy('analysis_datatable')

  observeEvent(input$analysis_resetSelection, {
    proxySelAn %>% selectRows("")
  })
  
  observe({
    req(checkAnalysisResult$result)
    
    if (checkAnalysisResult$result == T) {
      
      # Display table with list of samples in the selected Unifi analysis
      output$samples_list <- renderDT(
        samplesList$list,
        options = list(scrollX = TRUE),
        filter = "top",
        selection = "single"
      )
      
      # the selected sample from the table
      selSample <- reactive({
        req(input$samples_list_rows_selected)
        s = input$samples_list_rows_selected
        slist <- samplesList$list
        if(length(s)) {
          sel <- slist[s,]
        }
        return(sel)
      })
      
      observeEvent(selSample(), {
        
        output$selSampleBef <- renderUI({
          tagList(
            p("Selected Sample ID:"),
            verbatimTextOutput("selSample"),
            actionButton("dtconvert", "Convert drift time to ccs")
          )
        })
        
        sel <- selSample()
        
        output$selSample <- renderText({
          req(input$samples_list_rows_selected)
          # Handle both old UNIFI (JS path, column "ID") and new UNIFI (arcMS path, column "id")
          id_col <- if ("ID" %in% names(sel)) "ID" else "id"
          sel[[id_col]]
        })
        
        # Store as plain string (used directly by R arcMS functions)
        id_col <- if ("ID" %in% names(sel)) "ID" else "id"
        samplesList$sampleId <- sel[[id_col]]
      })
      
      observeEvent(input$dtconvert, {
        req(variableMetadata())
        req(samplesList$sampleId)
        req(rv$con)

        vm         <- variableMetadata()
        sample_id  <- samplesList$sampleId
        n_markers  <- nrow(vm)
        all_bins   <- 1L:200L
        n_bins     <- length(all_bins)

        spsComps::shinyCatch({
          withProgress(message = "Converting drift time to CCS...", value = 0, {

            # Step 1: one API call – aligned DT for every (bin x marker mz) pair.
            # Pairs are constructed so that bin i of marker j maps to row i, column j
            # of the resulting matrix.
            incProgress(0.4,
                        detail = paste0("Fetching bin–aligned DT table for ",
                                        n_markers, " markers (1 API call)..."))
            aligned_dts <- arcMS::convert_bin_to_aligned_drifttime(
              sample_id         = sample_id,
              bins              = rep(all_bins, times = n_markers),
              mzs               = rep(vm$mz,   each  = n_bins),
              connection_params = rv$con
            )

            # Reshape into a n_bins × n_markers matrix, then pick the best bin per marker
            aligned_dt_matrix <- matrix(aligned_dts, nrow = n_bins, ncol = n_markers)

            incProgress(0.1, detail = "Selecting best bin per marker...")
            bins <- integer(n_markers)
            for (i in seq_len(n_markers)) {
              col       <- aligned_dt_matrix[, i]
              valid_idx <- which(col > 0)           # ignore non-positive (invalid) entries
              if (length(valid_idx) == 0) {
                bins[i] <- 1L                        # fallback if calibration returned nothing
              } else {
                best_local <- which.min(abs(col[valid_idx] - vm$DriftTime[i]))
                bins[i]    <- all_bins[valid_idx[best_local]]
              }
            }

            # Step 2: convert all bins to CCS in a single API call
            incProgress(0.4, detail = "Requesting CCS values from UNIFI API...")
            marker_data <- data.table::data.table(
              bin = bins,
              mz  = vm$mz,
              rt  = vm$RetentionTime
            )
            sample_metadata <- data.table::data.table(id = sample_id)

            sd_obj <- new("sample_dataset",
              sample_data            = marker_data,
              sample_metadata        = sample_metadata,
              spectrum_metadata      = data.table::data.table(),
              sample_metadata_json   = "",
              spectrum_metadata_json = ""
            )

            sd_result  <- arcMS::convert_bin_to_ccs(sd_obj, connection_params = rv$con)
            ccs_values <- round(arcMS::get_sample_data(sd_result)$ccs, 2)
            variableMetadata()[, ccs := ccs_values]

            incProgress(0.1, detail = "Done.")
          })
        }, prefix = "", blocking_level = "error")

        output$ccsAdded <- renderUI({
          if ("ccs" %in% names(variableMetadata())) {
            tags$span(
              HTML('<i class="fa fa-check" style="color:green;"></i> CCS values added to the imported marker table'),
              style = "color: green"
            )
          } else {
            tags$span(
              HTML('<i class="fa fa-exclamation" style="color:red;"></i> CCS values were not added to the imported marker table.'),
              style = "color: red"
            )
          }
        })
      })
    }
  })
  
  # ============================================================================
  # Marker tables panel
  # ============================================================================
  
  # creation of a reactiveValues object that will store all new marker tables
  mt_list <- reactiveValues()
  
  observe({
    mt_list[["Imported raw data"]] <- dataTable0()
  })
  
  observe({
    updateSelectInput(session, "availablemarkertables",
                      choices = names(mt_list),
                      selected = last(names(mt_list))
    )
  })
  
  downloadRdsObject("availableMT", mt_dataTable)
  
  # Stores user-defined sample order (NULL = original order)
  sample_order <- reactiveVal(NULL)

  # Reset sample order when markertable changes
  observeEvent(input$availablemarkertables, {
    sample_order(NULL)
  })

  # the raw marker table selected by the user
  mt_dataTable_raw <- reactive({
    req(input$availablemarkertables)
    selected_datatable <- input$availablemarkertables
    mt_datatable <- mt_list[[selected_datatable]]
    return(mt_datatable)
  })

  # the marker table with sample order applied - used everywhere in the app
  mt_dataTable <- reactive({
    mt <- mt_dataTable_raw()
    req(mt)
    new_order <- sample_order()
    if (is.null(new_order)) return(mt)
    # Apply reorder to datamatrix columns and samplemetadata rows
    new_order <- new_order[new_order %in% names(mt[[1]])]
    if (length(new_order) == 0) return(mt)
    mt[[1]] <- mt[[1]][, new_order, with = FALSE]
    sample_names <- as.character(mt[[3]]$SampleName)
    mt[[3]] <- mt[[3]][match(new_order, sample_names), ]
    mt
  })
  
  mt_samplemetadata <- reactiveValues(samplemetadata = NULL)
  
  observeEvent(mt_dataTable(), {
    if (!is.null(mt_dataTable())) {
      mt_samplemetadata$samplemetadata = mt_dataTable()[[3]]
    }
  })
  
  # show markertable name - CORRIGÉ
  output$mt_mtname <- renderText({
    req(mt_dataTable())
    if (!is.null(mt_dataTable()[[4]]$rawmtname)) {
      mt_dataTable()[[4]]$rawmtname
    } else {
      "Unknown"
    }
  })
  
  # show markertable process steps - CORRIGÉ
  output$mt_mtprocess <- renderText({
    req(mt_dataTable())
    mtdata <- mt_dataTable()
    
    if (!is.null(mtdata) && length(mtdata) >= 4 && !is.null(mtdata[[4]])) {
      if (!is.null(mtdata[[4]]$process) && length(mtdata[[4]]$process) > 0) {
        paste(mtdata[[4]]$process, collapse = " > ")
      } else {
        "none"
      }
    } else {
      "none"
    }
  })
  
  # render number of markers
  output$mt_markernumber <- renderText({
    req(mt_dataTable())
    mt_dataTable()[[1]][,.N]
  })
  
  # render number of samples
  output$mt_samplenumber <- renderText({
    req(mt_dataTable())
    ncol(mt_dataTable()[[1]])
  })
  
  # show message if no groupIDs in metadata and propose to generate them with button - CORRIGÉ
  observeEvent(mt_samplemetadata$samplemetadata, {
    req(mt_samplemetadata$samplemetadata)
    
    smt <- mt_samplemetadata$samplemetadata
    
    # Vérification sécurisée de GroupID
    if (!is.null(smt) && "GroupID" %in% names(smt) && nrow(smt) > 0) {
      if (all(is.na(smt$GroupID)) || length(smt$GroupID) == 0) {
        output$groupIDCheckMessage <- renderUI({
          tags$span(HTML('<i class="fa fa-exclamation" style = "color:red;"></i> The imported marker table does not contain groupIDs. Would you like to generate them from sample names?'), style = "color: red")
        })
        output$groupIDCheckButton <- renderUI({
          actionButton("generateGroupIDs", "Generate GroupIDs")
        })
      } else {
        output$groupIDCheckMessage <- renderUI({})
        output$groupIDCheckButton <- renderUI({})
      }
    } else {
      output$groupIDCheckMessage <- renderUI({})
      output$groupIDCheckButton <- renderUI({})
    }
  })
  
  # creation of groupIDs in metadata table, from sample names - CORRIGÉ
  observeEvent(input$generateGroupIDs, {
    req(mt_samplemetadata$samplemetadata)
    
    smt <- mt_samplemetadata$samplemetadata
    smt$GroupID = sub("_.*", "", smt$SampleName)
    mt_samplemetadata$samplemetadata = as.data.table(smt)
    
    # update modified datatable with updated groupIDs and the list of mts
    datamatrix <- mt_dataTable()[[1]]
    samplemetadata <- mt_samplemetadata$samplemetadata
    variablemetadata <- mt_dataTable()[[2]]
    mtmetadata <- mt_dataTable()[[4]]
    
    # Vérification sécurisée avant d'ajouter process
    if (is.null(mtmetadata$process)) {
      mtmetadata$process <- "Updated groupIDs"
    } else {
      mtmetadata$process <- c(mtmetadata$process, "Updated groupIDs")
    }
    
    mtname <- "Markertable with updated groupIDs"
    mt_list[[mtname]] <- list("dt" = datamatrix, "variablemetadata" = variablemetadata, "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
  })
  
  # Render the sample metadata table
  output$mt_samplemetadata <- renderDT(
    mt_samplemetadata$samplemetadata
    , editable = T, options = list(scrollX = TRUE))
  
  proxy = dataTableProxy('mt_samplemetadata')

  # Render drag-and-drop sample reorder UI
  output$sample_ranklist_ui <- renderUI({
    req(mt_dataTable_raw())
    samples <- mt_dataTable_raw()[[3]]$SampleName
    rank_list(
      text = NULL,
      labels = samples,
      input_id = "sample_rank_order",
      css_id = "sample_rank_order",
      options = sortable_options(multiDrag = FALSE)
    )
  })

  observeEvent(input$apply_sample_order, {
    req(input$sample_rank_order)
    sample_order(input$sample_rank_order)
  })

  observeEvent(input$reset_sample_order, {
    sample_order(NULL)
  })
  
  observeEvent(input$mt_samplemetadata_cell_edit, {
    info = input$mt_samplemetadata_cell_edit
    i = info$row
    j = info$col
    v = info$value
    
    smt = as.data.frame(mt_samplemetadata$samplemetadata)
    smt[i, j] <- isolate(DT::coerceValue(v, smt[i, j]))
    # update samplemetadata reactive object
    mt_samplemetadata$samplemetadata = as.data.table(smt)
    
    # update modified datatable with updated groupIDs and the list of mts
    datamatrix <- mt_dataTable()[[1]]
    samplemetadata <- mt_samplemetadata$samplemetadata
    variablemetadata <- mt_dataTable()[[2]]
    mtmetadata <- mt_dataTable()[[4]]
    
    # Vérification sécurisée
    if (is.null(mtmetadata$process)) {
      mtmetadata$process <- "Updated groupIDs"
    } else {
      mtmetadata$process <- c(mtmetadata$process, "Updated groupIDs")
    }
    
    mtname <- "Markertable with updated groupIDs"
    mt_list[[mtname]] <- list("dt" = datamatrix, "variablemetadata" = variablemetadata, "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
  })
  
  mt_samplelist <- reactive(
    {
      return(mt_dataTable()[[3]][[1]])
    }
  )
  
  # Render the data table
  output$mt_datatable <- renderDT(
    cbind(mt_dataTable()[[2]], mt_dataTable()[[1]]),
    filter = "top",
    options = list(scrollX = TRUE)
  )
  
  # download current marker table as csv file (same format than output from Unifi)
  downloadMt("available", mt_dataTable, mt_dataTable)
  
  # needed to reset selection of rows
  proxyMt = dataTableProxy('mt_datatable')
  
  observeEvent(input$mt_resetSelection, {
    proxyMt %>% selectRows("")
  })
  
  output$mt_selectedMarkerPlot = renderPlotly({
    req(input$mt_datatable_rows_selected)
    s = input$mt_datatable_rows_selected
    datamatrix <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
    
    if(length(s)) {
      p <- datamatrix[s, , drop = F]
      pm <- melt(p, id = c("PrimaryId"))
      pp <- pm %>%
        plot_ly()
      
      pp <- add_trace(pp, data = pm, x = ~variable, y = ~value, split = ~PrimaryId, type="bar") %>%
        layout(barmode = 'group',
               xaxis = list(title = ""),
               yaxis = list(title = "Intensity"))
    }
  })
  
  # render menu item (sidebar) with count of markertables available in memory
  
  observeEvent(dataTable0(), {
    output$markertables <- renderMenu({
      menuItem("Available marker tables", tabName = "markertables", icon = icon("list"), badgeLabel = length(names(mt_list)), badgeColor = "success")
    })
  })
  
  # Retrieve MS spectra data if Unifi connection is active and one Unifi folder is selected, and one row (only) is selected in mt_datatable
  marker_spectra <- reactive({
    shiny::validate(
      shiny::need(input$folders_sel_datatable != "", "Please connect to Unifi and select a folder") %then%
        shiny::need(input$folders_datatable_rows_selected != "", "Please select the Analysis from Unifi corresponding to the marker table") %then%
        if (checkAnalysisResult$result == T) {
          shiny::need(length(input$mt_datatable_rows_selected) != 0, "Please select a row (marker) in the marker table above") %then%
            shiny::need(length(input$mt_datatable_rows_selected) < 2, "Please select only one row (marker) in the marker table above")
        }
      else {
        shiny::need(T == F, "The selected Analysis from Unifi does not match the marker table")}
    )
    return(input$mt_datatable_rows_selected)
  })
  
  # sampleid chosen for dev only: !remove after dev! (first sample = V0.4-d2)
  js$loadComponents("d73b9128-9284-4c93-83ee-ba645bcafe8b")
  componentsList <- reactiveValues()

  # possible status values: TargetIdentified ; TargetMissing ; CandidateIdentified ; CandidateUnidentified
  observeEvent(input$components_datatable, {
    components <- jsonlite::fromJSON(input$components_datatable)
    componentsList$list <- as.data.table(components)
    setnames(componentsList$list, new = c('Name', 'ID', 'Label', 'Comment', 'Status', 'Conc./Response', 'Detector counts', 'JSON'));
    list <- componentsList$list
    # JSON column contains more details about markers (m/z, RT, DT, CCS...), needed for further calculations
    res <- jsonlite::fromJSON(paste0("[", paste(unlist(list$JSON), collapse = ","), "]"), flatten = TRUE)
    setDT(res)
    componentsList$details <- res
  })
  
  componentsDetails <- reactive({
    req(componentsList$details)
    componentsDetails1 <- componentsList$details
    componentsDetailsCols <- c("id",
                               "name",
                               "comment",
                               "label",
                               "monoisotopicMolarMass",
                               "charge",
                               "formula",
                               "componentStatus",
                               "quantitativ.response",
                               "chromatographic.retentionTime",
                               "ms.massToChargeRatio",
                               "ms.detectorCounts",
                               "ms.massPeakResolution",
                               "ms.msResponse",
                               "ims.driftTime",
                               "ims.collisionCrossSection")
    componentsDetails2 <- componentsDetails1[,..componentsDetailsCols]
    return(componentsDetails2)
  })
  
  output$components_list <- renderDT(
    componentsDetails(),
    options = list(scrollX = TRUE),
    filter = "top",
    selection = "single"
  )
  
  # the selected component from Unifi
  selComponent <- reactive({
    req(input$components_list_rows_selected)
    s = input$components_list_rows_selected
    componentsList <- componentsDetails()
    if(length(s)) {
      sel <- componentsList[s,]
    }
    return(sel)
  })
  
  # pass the selected sample and component to js function to get MS spectra
  observeEvent(selComponent(), {
    sel <- selComponent()
    component <- jsonlite::toJSON(unlist(sel))
    componentId <- jsonlite::toJSON(unlist(sel[,c("id")]))
    js$loadSpectra("d73b9128-9284-4c93-83ee-ba645bcafe8b", component)
    })


    spectraValues <- reactiveValues()

    # possible status values: TargetIdentified ; TargetMissing ; CandidateIdentified ; CandidateUnidentified
    observeEvent(input$reslowfilteredspectrum, {
      reslowspectrum <- jsonlite::fromJSON(input$reslowfilteredspectrum)
      reshighspectrum <- jsonlite::fromJSON(input$reshighfilteredspectrum)
      spectraValues$low <- as.data.table(reslowspectrum)
      spectraValues$high <- as.data.table(reshighspectrum)
      setnames(componentsList$list, new = c('Name', 'ID', 'Label', 'Comment', 'Status', 'Conc./Response', 'Detector counts', 'JSON'));
      list <- componentsList$list
      # JSON column contains more details about markers (m/z, RT, DT, CCS...), needed for further calculations
      res <- jsonlite::fromJSON(paste0("[", paste(unlist(list$JSON), collapse = ","), "]"), flatten = TRUE)
      setDT(res)
      componentsList$details <- res
    })

  # Plot MS spectra if Unifi connection active and only one row selected in mt_datatable
  output$mt_selectedMarkerMSPlot = renderText({
    selected_marker <- input$mt_datatable_rows_selected
    marker_spectra() #returns selected row number

    # instead of row id, retrieve m/z, rt and dt to filter components
    # to get markers in markertable, unifi aligns and take the average of each value among all samples (mz, rt, dt)
  })
  
  output$mt_selectedMarkerMSPlotlyLow = renderPlotly({
    req(spectraValues$low)
    
    plot_ly(data=spectraValues$low, x=~masses, y=~intensities, type="bar") %>%
      layout(barmode = 'group',
             bargap = 0.8,
             xaxis = list(title = "m/z"),
             yaxis = list(title = "Intensity"))
  })
  
  
  # ============================================================================
  # Preprocess panel
  # ============================================================================
  
  # Filtration on replicates
  output$markernumberbefore <- renderText({
    req(mt_dataTable())
    mt_dataTable()[[1]][,.N]
  })
  
  
  dataTable1 <- eventReactive(input$Missingvaluetype,
                              {
                                datamatrix <- mt_dataTable()[[1]]
                                samplemetadata <- mt_dataTable()[[3]]
                                variablemetadata <- mt_dataTable()[[2]]
                                datamatrix <- cbind(variablemetadata[,1],datamatrix)
                                filtereddt <- repfilter(datamatrix, variablemetadata, samplemetadata)
                                newvariablemetadata = filtereddt[[1]]
                                newdatamatrix = filtereddt[[2]]
                                # reorder datatable to match samplemetadata order
                                data.table::setcolorder(newdatamatrix, samplemetadata$SampleName)
                                datatable1 = list(newdatamatrix, newvariablemetadata, samplemetadata)
                                if (input$Missingvaluetype == 1) {
                                  return(datatable1)
                                }
                                if (input$Missingvaluetype == 2) {
                                  dt = datatable1[[1]]
                                  min<-apply(dt, 1, FUN = function(x) {min(x[x > 0])})
                                  for(j in 1:length(dt)) {
                                    i1 <- dt[[j]]==0
                                    set(dt, i=which(i1), j=j, value = min[i1])
                                  }
                                  datatable1[[1]] = dt
                                  return(datatable1)
                                }
                                if (input$Missingvaluetype == 3) {
                                  dt = datatable1[[1]]
                                  value<-input$missing_val_threshold
                                  dt[dt == 0] <- value
                                  datatable1[[1]] = dt
                                  return(datatable1)
                                }
                              }
  )
  
  output$markernumberafter <- renderText({
    req(dataTable0())
    dataTable1()[[1]][,.N]
  })
  
  # download filtered table as csv file
  downloadMt("filteredreplicates", dataTable1, mt_dataTable)
  
  # save markertable in memory
  saveMt("Filtered markertable", reactive("Replicates filtration"), dataTable1, mt_dataTable, reactive(mt_list))

  # desactivated in UI:
  observeEvent(input$missingvaluesbutton,
                           {

                             datamatrix <- dataTable1$df[[1]]
                             variablemetadata <- datamatrix[,1:5]
                             datamatrix <- datamatrix[,-(1:5)]
                             samplemetadata <- dataTable1()[[2]]
                             # define GroupIDs as factors
                             group <- as.factor(samplemetadata$GroupID)

                             # goal: from replicates, if zero values present in at least one replicate, make all values = 0
                             # for loop: for each group of samples (grouped by GroupID),
                             # get names of samples to define a subset,
                             # check (rowSums) the number of non-zero values (stored in test vector),
                             # replace non-zero values when at least one is zero, at each line
                             # group all subsets in result dataframe
                             # other potential approach: if zero values in at least 50% of replicates, make all zero, else take average of non-zero values
                             tdt0 <- data.table(NULL)
                             for(i in 1:nlevels(group)) {
                               samplenames <- samplemetadata[samplemetadata[,GroupID %in% levels(group)[i]], SampleName]
                               tdti <- datamatrix[, names(datamatrix)[names(datamatrix) %in% samplenames], with=F]
                               test <- rowSums(tdti>0)
                               tdti[test<ncol(tdti)] <- 0
                               colSums(tdti > 0)
                               tdt0 <- cbind(tdt0, tdti)
                             }

                             # add variablemetadata columns back
                             tdt0 <- cbind(variablemetadata, tdt0)

                             # goal: replace all zero values by min value (~ LD of a marker)
                             # delete lines with only 0 values
                             tdt0<-tdt0[,-(2:5)]%>%filter_if(is.numeric, any_vars(.>0))
                             # get min value of each line (but > 0)
                             min<-apply(tdt0[,2:length(tdt0)], 1, FUN = function(x) {min(x[x > 0])/2})

                             # for each column, replace 0 values by min value of the line
                             for(j in 2:length(tdt0)) {
                               i1 <- tdt0[[j]]==0
                               set(tdt0, i=which(i1), j=j, value = min[i1])
                             }

                             dataTable1$df[[1]] <- merge(variablemetadata, tdt0, by="PrimaryId")
                           }
  )
  
  output$sampleselection <- renderUI({
    req(mt_samplelist())
    pickerInput(
      inputId = "sampleselection",
      label = "Select sample(s) to keep",
      choices = mt_samplelist(),
      selected = mt_samplelist(),
      options = list(
        `actions-box` = TRUE,
        size = 10,
        `selected-text-format`= "count",
        `count-selected-text` = "{0} samples selected  (on a total of {1})"
      ),
      multiple = TRUE
    )
  })
  
  preprocess_modifiedmt <- reactive({
    req(mt_dataTable())
    req(input$sampleselection)
    # Ne garder que les échantillons présents dans le datamatrix actuel
    available_samples <- intersect(noquote(input$sampleselection), names(mt_dataTable()[[1]]))
    if (length(available_samples) == 0) return(NULL)
    selectedsampledata <- mt_dataTable()[[1]][, available_samples, with=F]
    selectedsampledata <- cbind(mt_dataTable()[[2]][,1], selectedsampledata)
    dtstack <- melt(selectedsampledata, id=c("PrimaryId"))
    # if applied after blank filtration, removes the blank sample (because all 0 values)
    dtstack <- dtstack[dtstack[, .SD[, value] > input$filtration_threshold]]
    dt <- dcast(dtstack, PrimaryId ~ variable, fill=0)
    # filter replicates again to avoid markers with no values in some groupIDs (sometimes a marker has some values > threshold (kept) and some values < threshold that get replaced by NULL, so a marker is not always present in all replicates of a groupID)

    samplemetadata <- mt_dataTable()[[3]][SampleName %in% colnames(dt)]
    variablemetadata <- mt_dataTable()[[2]]
    datamatrix <- dt
    filtereddt <- repfilter(datamatrix, variablemetadata, samplemetadata)
    newvariablemetadata = filtereddt[[1]]
    newdatamatrix = filtereddt[[2]]
    # reorder datatable to match samplemetadata order
    data.table::setcolorder(newdatamatrix, samplemetadata$SampleName)
    modifieddt = list(newdatamatrix, newvariablemetadata, samplemetadata)
  }) %>%
    debounce(500)
  
  output$markernumberbeforefiltration <- renderText({
    req(mt_dataTable())
    mt_dataTable()[[1]][,.N]
  })
  output$markernumberafterfiltration <- renderText({
    req(mt_dataTable())
    req(input$sampleselection)
    preprocess_modifiedmt()[[2]][,.N]
  })
  
  downloadMt("modified", preprocess_modifiedmt, mt_dataTable)
  
  saveMt("Modified markertable", reactive(paste0("Threshold filtration at ", input$filtration_threshold)), preprocess_modifiedmt, mt_dataTable, reactive(mt_list))
  
  ## blank substraction
  output$blankSamplesSelection <- renderUI({
    selectizeInput(
      'blankSamplesSelection', 'Select blank sample(s)', choices = mt_samplelist(), multiple = TRUE
    )
  })
  
  preprocess_selectedblanksample <- reactive({
    req(dataTable1())
    if (!is.null(input$blankSamplesSelection)) {
      noquote(input$blankSamplesSelection)
    }
  })
  
  preprocess_substractedmt <- reactive({
    req(mt_dataTable())
    req(preprocess_selectedblanksample())
    mt <- mt_dataTable()
    blanks <- preprocess_selectedblanksample()
    # Vérifier que les colonnes blank existent dans le datamatrix
    available_blanks <- blanks[blanks %in% names(mt[[1]])]
    if (length(available_blanks) == 0) return(NULL)
    tryCatch(
      substractblank(mt, available_blanks),
      error = function(e) {
        cat("Erreur dans substractblank:", conditionMessage(e), "\n")
        NULL
      }
    )
  }) %>%
    debounce(500)
  
  output$markernumberbeforesub <- renderText({
    req(mt_dataTable())
    mt_dataTable()[[1]][,.N]
  })
  
  output$markernumberaftersub <- renderText({
    req(dataTable0())
    shiny::validate(
      need(!is.null(input$blankSamplesSelection), 'Please first filter replicates, and select a blank sample.')
    )
    result <- preprocess_substractedmt()
    req(!is.null(result))
    result[[1]][, .N]
  })
  
  downloadMt("substracted", preprocess_substractedmt, mt_dataTable)
  
  saveMt("Blank-substracted markertable", reactive(paste0("Blank substraction (", input$blankSamplesSelection, ")", collapse = ", ")), preprocess_substractedmt, mt_dataTable, reactive(mt_list))
  
  ## normalization
  
  preprocess_normalizedmt <- reactive({
    if (input$normalizationmethod == 1) {
      ISmarker = input$normalizationisid
      dt = ISNormalization(cbind(mt_dataTable()[[2]][,1], mt_dataTable()[[1]]), ISmarker)
      # delete IS marker from list of markers in variable metadata
      variablemetadata = mt_dataTable()[[2]]
      variablemetadata = variablemetadata[!(variablemetadata$PrimaryId %in% ISmarker),]
    }
    if (input$normalizationmethod == 2) {
      dt = TINormalization(mt_dataTable()[[1]])
      variablemetadata = mt_dataTable()[[2]]
    }
    normalizeddt = list(dt, variablemetadata, mt_dataTable()[[3]])
    return(normalizeddt)
  })
  
  downloadMt("normalized", preprocess_normalizedmt, mt_dataTable)
  
  saveMt("Normalized markertable", reactive("Normalization"), preprocess_normalizedmt, mt_dataTable, reactive(mt_list))
  
  
  # ============================================================================
  # Plots panel
  # ============================================================================
  
  # raw plot
  # --------
  
  # update all sample lists on each panel at once
  observe({
    x <- mt_samplelist()
    if (is.null(x))
      x <- character(0)
    updateCheckboxGroupInput(session, "Samples", "Select sample(s)", choices = x, selected=x[1])
    updateCheckboxGroupInput(session, "kendrickSamples", "Select sample(s)", choices = x, selected=x[1])
    updateCheckboxGroupInput(session, "vanKrevelenSamples", "Select sample(s)", choices = x, selected=x[1])
    updateCheckboxGroupInput(session, "basicStatsSamples", "Select sample(s)", choices = x, selected=x[1])
    updateCheckboxGroupInput(session, "pcaSamples", "Select sample(s)", choices = x, selected=x)
    updateCheckboxGroupInput(session, "pca3dSamples", "Select sample(s)", choices = x, selected=x)
    updateSelectInput(session, "ka_sample1", choices = x, selected = NULL)
    updateSelectInput(session, "ka_sample2", choices = x, selected = NULL)
  })
  
  selecteddata <- reactive({
    req(mt_samplelist())
    req(input$Samples)
    if(input$Samples[1] != "Samples") {
      selectedsampledata <- mt_dataTable()[[1]][, noquote(input$Samples), with=F]
      selectedvariables <- mt_dataTable()[[2]]
      selectedsampledata <- cbind(selectedvariables, selectedsampledata)
      if (!"DriftTime" %in% colnames(selectedsampledata)) {
        datastack <- melt(selectedsampledata, id=c("PrimaryId","RetentionTime","mz"))
      } else {
        datastack <- melt(selectedsampledata, id=c("PrimaryId","RetentionTime","mz","DriftTime"))
      }
      datastack <- datastack[datastack[, .SD[, value] > input$intensitythreshold]]
    }
  })
  
  output$rawPlotly3D <- renderPlotly({
    req(input$Samples)
    if(input$Samples[1] != "Samples") {
      req(selecteddata())
      if (!"DriftTime" %in% colnames(selecteddata())) {
        
        shiny::validate(
          need(T == F, "Warning: no drift time in the data. 3D plot cannot be generated.")
        )
        
      } else {
        plotly3Dscatter(selecteddata(), input$intensitythreshold, input$bubblesize, session)
      }
    }
  })
  
  # update dependent inputs (slider and numeric for intensity threshold)
  observeEvent(input$intensity_threshold_num, {
    updateSliderInput(session, "intensitythreshold", value = input$intensity_threshold_num)
  }, ignoreInit = TRUE)
  observeEvent(input$intensitythreshold, {
    updateNumericInput(session, "intensity_threshold_num", value = input$intensitythreshold)
  }, ignoreInit = TRUE)
  
  ## reactive values for observer of events - see https://stackoverflow.com/questions/56273889/errors-with-plotly-click-in-r-plotly-version-4-9-0-is-there-a-bug-in-the-new-ve
  rawevents <- reactiveValues(
    suspended = TRUE,
    clicked = NULL,
    selected = NULL
  )
  
  rawPlotlyObj <- reactive({
    req(selecteddata())
    if (!"DriftTime" %in% colnames(selecteddata())) {
      shiny::validate(need(try(input$xaxis != "DriftTime"), "Warning: no drift time in the data"))
      shiny::validate(need(try(input$yaxis != "DriftTime"), "Warning: no drift time in the data"))
    }
    plotly2Dscattergl(selecteddata(), input$xaxis, input$yaxis, input$intensitythreshold, input$bubblesize, "scatter", session)
  })
  
  output$rawPlotly <- renderPlotly({
    req(input$Samples)
    if(input$Samples[1] != "Samples") {
      req(selecteddata())
      if(rawevents$suspended) {
        rawclickobserver$resume()
        rawselectobserver$resume()
        rawevents$suspended <- FALSE
      }
      rawPlotlyObj()
      if (!"DriftTime" %in% colnames(selecteddata())) {
        shiny::validate(need(try(input$xaxis != "DriftTime"), "Warning: no drift time in the data"))
        shiny::validate(need(try(input$yaxis != "DriftTime"), "Warning: no drift time in the data"))
      }
      
      plotly2Dscattergl(selecteddata(), input$xaxis, input$yaxis, input$intensitythreshold, input$bubblesize, "scattergl", session)
    }
  })
  
  downloadSvgPlot("raw2Dplot", rawPlotlyObj)
  
  
  # render table of selected markers
  output$rawSelectedMarkerTable <- renderDT(
    cbind(rawSelectedMarkerData$data[[2]], rawSelectedMarkerData$data[[1]]),
    filter = "top",
    options = list(scrollX = TRUE)
  )
  
  # needed to reset selection of rows
  proxyRaw = dataTableProxy('rawSelectedMarkerTable')
  
  observeEvent(input$raw_resetSelection, {
    proxyRaw %>% selectRows("")
  })
  
  # selection events on markers plot
  raw.event.data.clicked <- reactive({
    req(input$Samples)
    req(rawPlotlyObj())
    event_data("plotly_click", source = "rawplotselect")
  })
  raw.event.data.selected <- reactive({
    req(input$Samples)
    req(rawPlotlyObj())
    event_data("plotly_selected", source = "rawplotselect")
  })
  # store selected markers data in reactive values object
  rawSelectedMarkerData <- reactiveValues()
  
  rawclickobserver <- observeEvent(raw.event.data.clicked(), suspended = TRUE, {
    event <- raw.event.data.clicked()
    s <- as.numeric(event$pointNumber) + 1
    selectedMarkerId <- event$key
    dt = cbind(mt_dataTable()[[2]][,1],mt_dataTable()[[1]])
    
    selecteddata = dt[PrimaryId %in% selectedMarkerId,]
    selectedvariablemetadata = mt_dataTable()[[2]][PrimaryId %in% selecteddata[, PrimaryId],]

    # save in reactiveValues object as datamatrix for table display
    rawSelectedMarkerData$data <- list(selecteddata[,-1], selectedvariablemetadata, mt_dataTable()[[3]])
    # then preparing data for plotting
    pm <- melt(selecteddata, id = c("PrimaryId"))
    # directly save in reactiveValues object as pm for direct plotting without selecting line in Table
    rawSelectedMarkerData$pm <- pm
  })
  
  rawselectobserver <-  observeEvent(raw.event.data.selected(), suspended = TRUE, {
    event <- raw.event.data.selected()
    s <- as.numeric(event$pointNumber) + 1
    selectedMarkerId <- event$key
    dt = cbind(mt_dataTable()[[2]][,1],mt_dataTable()[[1]])
    
    selecteddata = dt[PrimaryId %in% selectedMarkerId,]
    selectedvariablemetadata = mt_dataTable()[[2]][PrimaryId %in% selecteddata[, PrimaryId],]

    # save in reactiveValues object as datamatrix for table display
    rawSelectedMarkerData$data <- list(selecteddata[,-1], selectedvariablemetadata, mt_dataTable()[[3]])
    # do not plot directly, wait for selection of a line in the table
  })
  
  downloadCsvTable("rawSelMarkers", reactive(cbind(rawSelectedMarkerData$data[[2]], rawSelectedMarkerData$data[[1]])))
  
  saveMt("Selected markers from raw plot", reactive("Markers selection from raw plot"), reactive(rawSelectedMarkerData$data), mt_dataTable, reactive(mt_list))
  
  observe({
    req(input$rawSelectedMarkerTable_rows_selected)
    s = input$rawSelectedMarkerTable_rows_selected
    data <- rawSelectedMarkerData$data
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    if(length(s)) {
      p <- datamatrix[s, , drop = F]
      pm <- melt(p, id = c("PrimaryId"))
    } else {
      pm <- NULL
    }
    rawSelectedMarkerData$pm <- pm
  })
  
  rawSelectedMarkerPlotObj <- reactive({
    req(rawSelectedMarkerData$pm)
    pm <- rawSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type="bar") %>%
      layout(title = paste("Selected marker (", pm$PrimaryId[1] ,") - summary plot", sep=""),
             xaxis = list(title = ""),
             yaxis = list(title = "Intensity"))
  })
  
  output$rawSelectedMarkerPlot <- renderPlotly({
    rawSelectedMarkerPlotObj()
  })
  
  
  # Kendrick Plot
  # ---
  
  # calculate KM, NKM, KMD and add columns to a kendrickResults table
  
  kendrickMasses <- reactive({
    req(input$ratiogroup)
    masses <- kendrickMassCalc(input$ratiogroup)
  })
  
  output$kendrickmass <- renderText({
    masses <- kendrickMasses()
    masses["exactmass"][1,]
  })
  
  kendrickResults <- reactive({
    req(mt_samplelist())
    req(input$kendrickSamples)
    if(input$Samples[1] != "Samples") {
      datamatrix = mt_dataTable()[[1]]
      selectedvariables = mt_dataTable()[[2]]
      dt <- datamatrix[, noquote(input$kendrickSamples), with=F]
      selectedsampledata <- cbind(selectedvariables, dt)
      datastack <- calcKendrick(selectedsampledata, kendrickMasses())
      datastack <- datastack[datastack[, .SD[, value] > input$kendrick_threshold]]
    }
  })
  
  # update dependent inputs (slider and numeric for intensity threshold)
  observeEvent(input$kendrick_threshold_num, {
    updateSliderInput(session, "kendrick_threshold", value = input$kendrick_threshold_num)
  }, ignoreInit = TRUE)
  observeEvent(input$kendrick_threshold, {
    updateNumericInput(session, "kendrick_threshold_num", value = input$kendrick_threshold)
  }, ignoreInit = TRUE)
  
  ## reactive values for observer of events
  kendrickevents <- reactiveValues(
    suspended = TRUE,
    clicked = NULL,
    selected = NULL
  )
  
  # render Kendrick plot
  kendrickPlotlyObj <- reactive({
    req(kendrickResults())
    kendrickPlot(kendrickResults(), input$kendrick_threshold, input$kendrick_bubblesize, session)
  })
  output$kendrickPlot <- renderPlotly({
    req(input$Samples)
    if(input$Samples[1] != "Samples") {
      req(kendrickResults())
      if(kendrickevents$suspended) {
        kendrickclickobserver$resume()
        kendrickselectobserver$resume()
        kendrickevents$suspended <- FALSE
      }
      kendrickPlotlyObj()
    }
  })
  
  downloadSvgPlot("kendrickplot", kendrickPlotlyObj)
  
  # render table of selected markers
  output$kendrickSelectedMarkerTable <- renderDT(
    cbind(kendrickSelectedMarkerData$data[[2]], kendrickSelectedMarkerData$data[[1]]),
    filter = "top",
    options = list(scrollX = TRUE)
  )
  
  # needed to reset selection of rows
  proxyKendrick = dataTableProxy('kendrickSelectedMarkerTable')
  
  observeEvent(input$kendrick_resetSelection, {
    proxyKendrick %>% selectRows("")
  })
  
  # selection events on markers plot
  kendrick.event.data.clicked <- reactive({
    req(input$kendrickSamples)
    req(kendrickPlotlyObj())
    event_data("plotly_click", source = "kendrickselect")
  })
  kendrick.event.data.selected <- reactive({
    req(input$kendrickSamples)
    req(kendrickPlotlyObj())
    event_data("plotly_selected", source = "kendrickselect")
  })
  
  kendrickSelectedMarkerData <- reactiveValues()
  
  kendrickclickobserver <- observeEvent(kendrick.event.data.clicked(), suspended = TRUE, {
    req(input$kendrickSamples)
    event <- kendrick.event.data.clicked()
    s <- as.numeric(event$pointNumber) + 1
    selectedMarkerId <- event$key
    dt = cbind(mt_dataTable()[[2]][,1],mt_dataTable()[[1]])
    
    selecteddata = dt[PrimaryId %in% selectedMarkerId,]
    selectedvariablemetadata = mt_dataTable()[[2]][PrimaryId %in% selecteddata[, PrimaryId],]
    
    kendrickSelectedMarkerData$data <- list(selecteddata[,-1], selectedvariablemetadata, mt_dataTable()[[3]])
    pm <- melt(selecteddata, id = c("PrimaryId"))
    rawSelectedMarkerData$pm <- pm
  })
  
  kendrickselectobserver <- observeEvent(kendrick.event.data.selected(), suspended = TRUE, {
    event <- kendrick.event.data.selected()
    s <- as.numeric(event$pointNumber) + 1
    selectedMarkerId <- event$key
    dt = cbind(mt_dataTable()[[2]][,1],mt_dataTable()[[1]])
    
    selecteddata = dt[PrimaryId %in% selectedMarkerId,]
    selectedvariablemetadata = mt_dataTable()[[2]][PrimaryId %in% selecteddata[, PrimaryId],]
    
    kendrickSelectedMarkerData$data <- list(selecteddata[,-1], selectedvariablemetadata, mt_dataTable()[[3]])
  })
  
  downloadCsvTable("kendrickSelMarkers", reactive(cbind(kendrickSelectedMarkerData$data[[2]], kendrickSelectedMarkerData$data[[1]])))
  
  saveMt("Selected markers from Kendrick plot", reactive("Markers selection from Kendrick plot"), reactive(kendrickSelectedMarkerData$data), mt_dataTable, reactive(mt_list))
  
  observe({
    req(input$kendrickSelectedMarkerTable_rows_selected)
    s = input$kendrickSelectedMarkerTable_rows_selected
    data <- kendrickSelectedMarkerData$data
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    if(length(s)) {
      p <- datamatrix[s, , drop = F]
      pm <- melt(p, id = c("PrimaryId"))
    } else {
      pm <- NULL
    }
    kendrickSelectedMarkerData$pm <- pm
  })
  
  kendrickSelectedMarkerPlotObj <- reactive({
    req(kendrickSelectedMarkerData$pm)
    pm <- kendrickSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type="bar") %>%
      layout(title = paste("Selected marker (", pm$PrimaryId[1] ,") - summary plot", sep=""),
             xaxis = list(title = ""),
             yaxis = list(title = "Intensity"))
  })
  
  output$kendrickSelectedMarkerPlot <- renderPlotly({
    kendrickSelectedMarkerPlotObj()
  })
  
  
  # ============================================================================
  # Stats panel
  # ============================================================================
  
  # Summary statistics
  # ---
  
  basicFilteredData <- reactive({
    selectedsampledata <- cbind(mt_dataTable()[[2]][,1], mt_dataTable()[[1]])
    datastack <- melt(selectedsampledata, id="PrimaryId")
    tmax <- max(datastack[,value])
    updateSliderInput(session, "basic_intensitythreshold", step = 1, min = 0, max = tmax)
    
    threshold = input$basic_intensitythreshold
    datastack <- datastack[datastack[, .SD[, value] > threshold[1]]]
    datastack <- datastack[datastack[, .SD[, value] < threshold[2]]]
    
    dt <- dcast(datastack, PrimaryId ~ variable, fill=0)
    variablemetadata = mt_dataTable()[[2]][PrimaryId %in% dt[,PrimaryId], ]
    list(dt[,-1], variablemetadata)
  })
  
  output$markernumbersinsamples <- renderDT({
    dt <- basicFilteredData()[[1]]
    dt[, lapply(.SD, function(x) sum(x > 0) )]
  }, options = list(dom = 't', scrollX = TRUE), selection = "none")
  
  markersNbplotObj <- reactive({
    NbMarker(basicFilteredData(), mt_dataTable()[[3]])
  })
  output$MarkersbySample <- renderPlotly({
    markersNbplotObj()
  })
  
  downloadSvgPlot("markersNbPlot", markersNbplotObj)
  
  output$totalintensityinsamples <- renderDT({
    dt <- basicFilteredData()[[1]]
    dt[, lapply(.SD, sum)]
  }, options = list(dom = 't', scrollX = TRUE), selection = "none")
  
  markersIntensityPlotObj <- reactive({
    totalIntensity(basicFilteredData(), mt_dataTable()[[3]])
  })
  
  output$totalIntensityBySample <- renderPlotly({
    markersIntensityPlotObj()
  })
  downloadSvgPlot("markersIntensityPlot", markersIntensityPlotObj)
  
  
  output$average<- renderTable({
    req(input$basicStatsSamples)
    data = cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
    Propaverage(data, input$basicStatsSamples)
  })
  output$median<- renderTable({
    req(input$basicStatsSamples)
    data = cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
    Propmedian(data, input$basicStatsSamples)
  })
  output$distribution<- renderPlotly({
    req(input$basicStatsSamples)
    data = cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
    if (!"DriftTime" %in% colnames(data)) {
      shiny::validate(need(try(input$distributionaxis != 3), "Warning: no drift time in the data"))
    }
    distribution(data, input$basicStatsSamples, input$distributionaxis)
  })
  
  
  # Summary boxplots
  
  summaryBoxplotsObj <- reactive({
    if (!is.null(filteredData()))
      summaryBoxplots(filteredData(), session)
  })
  
  output$summaryBoxplots <- renderPlotly({
    summaryBoxplotsObj()
  })
  
  downloadSvgPlot("summaryBoxplot", summaryBoxplotsObj)
  
  
  # Group comparison
  # ---
  
  output$`2compGroupList1`<- renderUI({
    selectizeInput(
      '2compGroupList1', 'Select sample(s) in group 1', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$`2compGroupList2` <- renderUI({
    selectizeInput(
      '2compGroupList2', 'Select sample(s) in group 2', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$`3compGroupList1` <- renderUI({
    selectizeInput(
      '3compGroupList1', 'Select sample(s) in group 1', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$`3compGroupList2` <- renderUI({
    selectizeInput(
      '3compGroupList2', 'Select sample(s) in group 2', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$`3compGroupList3` <- renderUI({
    selectizeInput(
      '3compGroupList3', 'Select sample(s) in group 3', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$`4compGroupList1` <- renderUI({
    selectizeInput(
      '4compGroupList1', 'Select sample(s) in group 1', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$`4compGroupList2` <- renderUI({
    selectizeInput(
      '4compGroupList2', 'Select sample(s) in group 2', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$`4compGroupList3` <- renderUI({
    selectizeInput(
      '4compGroupList3', 'Select sample(s) in group 3', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$`4compGroupList4` <- renderUI({
    selectizeInput(
      '4compGroupList4', 'Select sample(s) in group 4', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$compGroupList1 <- renderUI({
    selectizeInput(
      'compGroupList1', 'Select sample(s) in group 1', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$compGroupList2 <- renderUI({
    selectizeInput(
      'compGroupList2', 'Select sample(s) in group 2', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$compGroupList3 <- renderUI({
    selectizeInput(
      'compGroupList3', 'Select sample(s) in group 3', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$compGroupList4 <- renderUI({
    selectizeInput(
      'compGroupList4', 'Select sample(s) in group 4', choices = mt_samplelist(), multiple = TRUE
    )
  })
  output$compGroupList5 <- renderUI({
    selectizeInput(
      'compGroupList5', 'Select sample(s) in group 5', choices = mt_samplelist(), multiple = TRUE
    )
  })
  
  compgroupsamples <- reactive({
    samplemetadata<-mt_dataTable()[[3]]
    
    if(input$Nbgroups == 2) {
      req(input$`2compGroupList1`)
      req(input$`2compGroupList2`)
      t1<-samplemetadata[samplemetadata$SampleName %in% input$`2compGroupList1` ,]
      t1$Compgroup<-"Group1"
      t2<-samplemetadata[samplemetadata$SampleName %in% input$`2compGroupList2` ,]
      t2$Compgroup<-"Group2"
      dt<-rbind(t1,t2)
    }
    
    if(input$Nbgroups == 3) {
      req(input$`3compGroupList1`)
      req(input$`3compGroupList2`)
      req(input$`3compGroupList3`)
      t1<-samplemetadata[samplemetadata$SampleName %in% input$`3compGroupList1` ,]
      t1$Compgroup<-"Group1"
      t2<-samplemetadata[samplemetadata$SampleName %in% input$`3compGroupList2` ,]
      t2$Compgroup<-"Group2"
      t3<-samplemetadata[samplemetadata$SampleName %in% input$`3compGroupList3` ,]
      t3$Compgroup<-"Group3"
      dt<-rbind(t1,t2,t3)
    }
    
    if(input$Nbgroups == 4) {
      req(input$`4compGroupList1`)
      req(input$`4compGroupList2`)
      req(input$`4compGroupList3`)
      req(input$`4compGroupList4`)
      t1<-samplemetadata[samplemetadata$SampleName %in% input$`4compGroupList1` ,]
      t1$Compgroup<-"Group1"
      t2<-samplemetadata[samplemetadata$SampleName %in% input$`4compGroupList2` ,]
      t2$Compgroup<-"Group2"
      t3<-samplemetadata[samplemetadata$SampleName %in% input$`4compGroupList3` ,]
      t3$Compgroup<-"Group3"
      t4<-samplemetadata[samplemetadata$SampleName %in% input$`4compGroupList4` ,]
      t4$Compgroup<-"Group4"
      dt<-rbind(t1,t2,t3, t4)
    }
    
    if(input$Nbgroups == 5) {
      req(input$compGroupList1)
      req(input$compGroupList2)
      req(input$compGroupList3)
      req(input$compGroupList4)
      req(input$compGroupList5)
      t1<-samplemetadata[samplemetadata$SampleName %in% input$`compGroupList1` ,]
      t1$Compgroup<-"Group1"
      t2<-samplemetadata[samplemetadata$SampleName %in% input$`compGroupList2` ,]
      t2$Compgroup<-"Group2"
      t3<-samplemetadata[samplemetadata$SampleName %in% input$`compGroupList3` ,]
      t3$Compgroup<-"Group3"
      t4<-samplemetadata[samplemetadata$SampleName %in% input$`compGroupList4` ,]
      t4$Compgroup<-"Group4"
      t5<-samplemetadata[samplemetadata$SampleName %in% input$`compGroupList5` ,]
      t5$Compgroup<-"Group5"
      dt<-rbind(t1,t2,t3, t4,t5)
    }
    return(dt)
  })
  
  GrpComp <- reactive({
    req(input$compCalculateBtn) # Require button click
    
    # Show progress
    showNotification("Calculating group comparison...", type = "message")
    
    data = cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
    result <- Grpcomp(data, compgroupsamples(), input$Graphtype, input$comp_intensitythreshold)
    
    # Show completion
    showNotification("Group comparison calculation completed!", type = "message")
    
    return(result)
  }) |> bindEvent(input$compCalculateBtn)
  
  # Extract components from GrpComp result
  GrpComp_plot <- reactive({
    req(GrpComp())
    GrpComp()$plot
  })
  
  GrpComp_marker_groups <- reactive({
    req(GrpComp())
    GrpComp()$marker_groups
  })
  
  GrpComp_marker_groups_data <- reactive({
    req(GrpComp())
    GrpComp()$marker_groups_data
  })
  
  GrpComp_group_names <- reactive({
    req(GrpComp())
    GrpComp()$group_names
  })
  
  GrpComp_all_markers_data <- reactive({
    req(GrpComp())
    GrpComp()$all_markers_data
  })
  
  # Summary statistics for all marker groups
  GrpComp_summary_stats <- reactive({
    req(GrpComp_marker_groups_data())
    create_marker_groups_summary_unified(GrpComp_marker_groups_data())
  })
  
  # Selected marker group for detailed view (default to first group)
  selected_marker_group <- reactive({
    req(GrpComp_marker_groups_data())
    group_names <- names(GrpComp_marker_groups_data())
    if (length(group_names) > 0) {
      if (is.null(input$selected_marker_group) || !(input$selected_marker_group %in% group_names)) {
        group_names[1]
      } else {
        input$selected_marker_group
      }
    } else {
      NULL
    }
  })
  
  # Data for the selected marker group
  selected_marker_group_data <- reactive({
    req(selected_marker_group())
    req(GrpComp_marker_groups_data())
    GrpComp_marker_groups_data()[[selected_marker_group()]]
  })
  
  # Summary stats for selected marker group
  selected_marker_group_stats <- reactive({
    req(selected_marker_group_data())
    calculate_marker_group_stats(selected_marker_group_data())
  })
  
  output$comparisonplot <- renderPlot({
    req(input$compCalculateBtn) # Require button click
    req(GrpComp_plot())
    GrpComp_plot()
  })
  
  output$grpcomp_plot <- downloadHandler(
    
    filename = "grpcomp_plot.svg",
    content = function(file) {
      # Generate the svg
      svg(file)
      p <- GrpComp_plot()
      # print is necessary to get output for Euler and Upset diagrams:
      print(p)
      dev.off()
    })
  
    # ── Helper: stats including intensity columns ────────────────────────────
  calculate_marker_group_stats_with_intensity <- function(data, intensity_cols) {
    calculate_marker_stats(data, group_column = NULL, intensity_columns = intensity_cols)
  }

  # ── Dynamic tab panels: one tab per marker group combination ──────────────
  output$marker_group_tabpanels <- renderUI({
    req(input$compCalculateBtn)
    req(GrpComp_marker_groups_data())
    group_names <- names(GrpComp_marker_groups_data())
    if (length(group_names) == 0) return(p("No marker groups available."))

    tab_list <- lapply(seq_along(group_names), function(i) {
      gname  <- group_names[i]
      safe   <- gsub("[^A-Za-z0-9]", "_", gname)
      tbl_id  <- paste0("mgdt_",   safe)
      stat_id <- paste0("mgstat_", safe)
      dl_id   <- paste0("mgdl_",   safe)

      tabPanel(
        title = gname,
        br(),
        fluidRow(
          column(width = 5,
            h5("Summary Statistics"),
            dataTableOutput(stat_id)
          ),
          column(width = 7,
            h5("Markers in group"),
            dataTableOutput(tbl_id),
            br(),
            downloadButton(dl_id, "Download markers as CSV")
          )
        )
      )
    })
    do.call(tabsetPanel, c(tab_list, list(id = "mgr_inner_tabs")))
  })

  # ── Render tables for every group dynamically ────────────────────────────
  observe({
    req(GrpComp_marker_groups_data())
    group_names <- names(GrpComp_marker_groups_data())

    lapply(group_names, function(gname) {
      local({
        gn     <- gname
        safe   <- gsub("[^A-Za-z0-9]", "_", gn)
        tbl_id  <- paste0("mgdt_",   safe)
        stat_id <- paste0("mgstat_", safe)
        dl_id   <- paste0("mgdl_",   safe)

        output[[tbl_id]] <- renderDT({
          data <- GrpComp_marker_groups_data()[[gn]]
          meta_cols <- c("PrimaryId", "mz", "RetentionTime", "DriftTime")
          display_cols <- c(
            meta_cols[meta_cols %in% colnames(data)],
            setdiff(colnames(data), meta_cols)
          )
          data[, ..display_cols]
        }, options = list(
          dom = 'lrtip', scrollX = TRUE,
          pageLength = 25, lengthMenu = c(10, 25, 50, 100, -1)
        ), selection = "none")

        output[[stat_id]] <- renderDT({
          data <- GrpComp_marker_groups_data()[[gn]]
          intensity_cols <- setdiff(colnames(data),
                                    c("PrimaryId", "mz", "RetentionTime", "DriftTime", "fcclass"))
          res <- calculate_marker_group_stats_with_intensity(data, intensity_cols)
          res[, Sample := NULL]
          res
        }, options = list(dom = 't', scrollX = TRUE), selection = "none")

        output[[dl_id]] <- downloadHandler(
          filename = function() paste0("markers_", gsub(" ", "_", gn), ".csv"),
          content  = function(file) write.csv(GrpComp_marker_groups_data()[[gn]], file, row.names = FALSE)
        )
      })
    })
  })

  # ── Download all groups summary ──────────────────────────────────────────
  output$download_all_summary <- downloadHandler(
    filename = "marker_groups_summary.csv",
    content  = function(file) {
      req(GrpComp_summary_stats())
      write.csv(GrpComp_summary_stats(), file, row.names = FALSE)
    }
  )

  # ── Summary stats table: all groups ─────────────────────────────────────
  output$grpcomp_summary_stats_table <- renderDT({
    req(GrpComp_summary_stats())
    GrpComp_summary_stats()
  }, options = list(dom = 't', scrollX = TRUE, pageLength = -1), selection = "none")

  # ── Download all groups summary ──────────────────────────────────────────
  output$download_all_summary <- downloadHandler(
    filename = "marker_groups_summary.csv",
    content  = function(file) {
      req(GrpComp_summary_stats())
      write.csv(GrpComp_summary_stats(), file, row.names = FALSE)
    }
  )
  

# Group comparison
# ---

    output$fcGroupList1 <- renderUI({
      selectizeInput(
        'fcGroupList1', 'Select sample(s) in group 1', choices = mt_samplelist(), multiple = TRUE
      )
    })
    output$fcGroupList2 <- renderUI({
      selectizeInput(
        'fcGroupList2', 'Select sample(s) in group 2', choices = mt_samplelist(), multiple = TRUE
      )
    })
    fcValues <- reactive({
      req(input$fcGroupList1)
      req(input$fcGroupList2)
      fcValuesCalc(mt_dataTable(), input$fcGroupList1, input$fcGroupList2)
    }) |> bindEvent(input$fcCalculateBtn)

    fcValuesNb <- reactive({
      nrow(fcValues())
    })
    output$fcValuesNb <- renderText({
      fcValuesNb()
    })
    fcPlotlyObj <- reactive({
      fcPlotGen(fcValues())
    })
    output$fcplot <- renderPlotly({
      fcPlotlyObj()
    })
    downloadSvgPlot("fcPlot", fcPlotlyObj)

    output$fcresults <- renderDT(
      fcValues(),
      filter = "top",
      options = list(scrollX = TRUE),
      selection = "single"
    )
    downloadCsvTable("fc_results_table", fcValues)

    # Summary statistics for fold change categories
    fcCategoryStats <- reactive({
      req(fcValues())
      calculate_fc_category_stats(fcValues(), mt_dataTable())
    })

    output$fcresults2 <- renderDT({
      req(fcCategoryStats())
      fcCategoryStats()
    }, options = list(
      dom = 'lrtip',
      scrollX = TRUE,
      pageLength = 10,
      lengthMenu = c(10, 25, 50, -1),
      lengthChange = TRUE,
      orderClasses = TRUE,
      columnDefs = list(
        list(width = '120px', targets = 0),
        list(width = '100px', targets = 1)
      )
    ), selection = "none")

    downloadCsvTable("fc_category_stats", fcCategoryStats)

    # Properties of fc markers
    fcmzPlotlyObj <- reactive({
       fcpropPlot(fcValues(), mt_dataTable(), "mz", input$fcpropplottype)
    })
    output$fcmzPlotly <- renderPlotly({
        fcmzPlotlyObj()
    })
    downloadSvgPlot("fcmzPlot", fcmzPlotlyObj)

    fcrtPlotlyObj <- reactive({
      fcpropPlot(fcValues(), mt_dataTable(), "RetentionTime", input$fcpropplottype)
    })
    output$fcrtPlotly <- renderPlotly({
        fcrtPlotlyObj()
    })
    downloadSvgPlot("fcrtPlot", fcrtPlotlyObj)

  # ============================================================================
  # Correlations
  # ============================================================================

# Render the markertable for marker selection
output$cor_datatable <- renderDT(
cbind(mt_dataTable()[[2]], mt_dataTable()[[1]]),
filter = "top",
options = list(scrollX = TRUE),
selection = "single"
)

# needed to reset selection of rows
proxyCor = dataTableProxy('cor_datatable')

observeEvent(input$cor_resetSelection, {
  proxyCor %>% selectRows("")
})

# warning message if calculate button clicked but no marker selected

output$cor_warning <- renderText({
    shiny::validate(
      need(input$cor_datatable_rows_selected != '', 'Please first select a marker in the table.'
      )
    )
  })
  
  
  corSelectedMarkerData <- reactiveValues()
  
  observe({
    req(input$cor_datatable_rows_selected)
    s = input$cor_datatable_rows_selected
    corSelectedMarkerData$selectedMarker <- mt_dataTable()[[1]][s, ]
    corSelectedMarkerData$selectedMarkerId <- mt_dataTable()[[2]][s, ]
  })
  
  # generate the table of cor.test results between all markers and the selected one
  correlatedMarkers <- eventReactive(input$corcalcbutton,
                                     {
                                       req(input$cor_datatable_rows_selected)
                                       sel <- corSelectedMarkerData$selectedMarker
                                       y <- t(sel)
                                       b = apply(t(mt_dataTable()[[1]]), 2, function(x) {
                                         cor.test(y, x, method = "pearson")
                                       })
                                       p.values <- sapply(b, "[[", "p.value")
                                       data = list(cbind(mt_dataTable()[[1]], p.values), mt_dataTable()[[2]], mt_dataTable()[[3]])
                                     })
  
  # table with p-values filtered with threshold defined by user
  
  filteredMarkers <- reactive({
    req(correlatedMarkers())
    correlatedMarkers = cbind(correlatedMarkers()[[2]][,1], correlatedMarkers()[[1]])
    filteredMarkers <- correlatedMarkers[p.values < as.numeric(input$pvalue),]
    variablemetadata = correlatedMarkers()[[2]][PrimaryId %in% filteredMarkers[, PrimaryId], ]
    datamatrix = filteredMarkers[, -1]
    list(datamatrix, variablemetadata, mt_dataTable()[[3]])
  })
  
  # prepare table with only markerId and p-value to display
  
  filteredMarkersDisplay <- reactive({
    req(filteredMarkers())
    filteredMarkers <- filteredMarkers()
    datamatrix <- cbind(filteredMarkers[[2]][, 1], filteredMarkers[[1]][, ncol(filteredMarkers[[1]]), with=F])
  })
  
  # render the table
  output$cor_correlatedMarkerTable = renderDT(
    filteredMarkersDisplay(),
    filter = "top",
    options = list(scrollX = TRUE)
  )
  
  # needed to reset selection of rows
  proxyCor2 = dataTableProxy('cor_correlatedMarkerTable')
  
  observeEvent(input$cor2_resetSelection, {
    proxyCor2 %>% selectRows("")
  })
  
  # prepare table without p-value for saving
  
  filteredMarkersSave <- reactive({
    req(filteredMarkers())
    
    # reset first table selection to avoid error when display is updated after saving
    proxyCor %>% selectRows("")
    
    filteredMarkers <- filteredMarkers()[[1]]
    datamatrix <- filteredMarkers[,1:ncol(filteredMarkers)-1, with=F]
    list(datamatrix, filteredMarkers()[[2]], filteredMarkers()[[3]])
  })
  
  saveMt("Correlated markers", reactive(paste0("Markers correlated with ", corSelectedMarkerData$selectedMarkerId[, 1])), filteredMarkersSave, mt_dataTable, reactive(mt_list))
  
  observe({
    req(input$cor_correlatedMarkerTable_rows_selected)
    s = input$cor_correlatedMarkerTable_rows_selected
    correlatedMarkers = cbind(correlatedMarkers()[[2]][,1], correlatedMarkers()[[1]])
    filteredMarkers <- correlatedMarkers[p.values < as.numeric(input$pvalue),]
    selectedMarkers <- filteredMarkers[s,]
    datatable = cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
    corSelectedMarkerData$datamatrix <- datatable[PrimaryId %in% selectedMarkers[,PrimaryId], ]
    datamatrix <- corSelectedMarkerData$datamatrix
    if(length(s)) {
      p <- datamatrix
      pm <- melt(p, id = c("PrimaryId"))
    } else {
      pm <- NULL
    }
    corSelectedMarkerData$pm <- pm
  })
  
  # summary plot of selected markers
  output$corSelectedMarkerPlot <- renderPlotly({
    req(corSelectedMarkerData$pm)
    pm <- corSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type="bar") %>%
      layout(title = paste("Selected marker(s) summary plot", sep=""),
             xaxis = list(title = ""),
             yaxis = list(title = "Intensity"))
  })
  
  # correlation plot
  output$corPlot <- renderPlotly({
    req(corSelectedMarkerData$pm)
    pm <- corSelectedMarkerData$pm
    marker2 <- corSelectedMarkerData$datamatrix
    marker1 <- cbind(corSelectedMarkerData$selectedMarkerId[,1], corSelectedMarkerData$selectedMarker)
    marker1Id <- marker1[1, PrimaryId]
    sel <- melt(marker2, id = c("PrimaryId"))
    data1t <- as.numeric(rep(marker1, each=nrow(marker2)))
    data <- cbind(sel, data1t)
    plot_ly(data = data, x = ~data1t, y = ~value, split = ~PrimaryId, type="scatter", mode = "markers", text=paste0(data$variable)) %>%
      layout(
        xaxis = list(title = paste0("Marker 1: ", marker1Id," intensities")),
        yaxis = list(title = paste0("Marker(s) 2 intensities")))
  })
  
  # ============================================================================
  # PCA
  # ============================================================================
  
  # select/deselect all button
  
  observe({
    if (input$selectall > 0) {
      if (input$selectall %% 2 == 0){
        updateCheckboxGroupInput(session=session,
                                 inputId="pcaSamples",
                                 selected=mt_samplelist())
        
      } else {
        updateCheckboxGroupInput(session=session,
                                 inputId="pcaSamples",
                                 selected = "")
        
      }}
  })
  
  #return data table with intensities for samples selected by user in statSamples input
  pcaSelectedSamples <- eventReactive(input$pcacalcbutton, {
    req(input$pcacalcbutton)
    dt <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
    dt <- dt[rowSums(abs(dt[, -1]))>0, ]
    remainingmarkers <- dt[,PrimaryId]
    variables <- variableMetadata()[PrimaryId %in% remainingmarkers,]
    statdt <- dt[,input$pcaSamples, with=F]
    statdt <- list(statdt, variables)
    return(statdt)
  })
  
  # get highest intensity of each marker in all samples selected for pca calculation
  markerMaxIntensity <- eventReactive(input$pcamarkerplottype,
    {
    req(input$pcacalcbutton)
    if (input$pcamarkerplottype == 2) {
    primary_id <- pcaSelectedSamples()[[2]][,1]
    selectedsamples <- pcaSelectedSamples()[[1]]
    # get index of column (sample) with highest intensity of marker (for each marker/line)
    indx <- max.col(selectedsamples, ties.method='first')
    selectedsamples <- as.data.frame(selectedsamples)
    # get table of max values from their indexes
    max <- as.data.table(selectedsamples[cbind(1:nrow(selectedsamples), indx)])
    setnames(max, "max")
    dt <- cbind(primary_id, max)
    return(dt)
  }
  })
  res.pca <- eventReactive(input$pcacalcbutton,
                           {
                             req(input$pcaSamples)
                             res.pca <- pcaCalc(pcaSelectedSamples(), input$scale)
                             return(res.pca)
                           }
  )
  
  # download option of pca results once available
  
  observeEvent(res.pca(), {
    output$pcasaverds <- renderUI({
      tagList(
        br(),
        p("Save PCA result (large prcomp object) as RDS file for further reimportation in R:"),
        downloadRdsButton("pcaResults", "Download as RDS")
      )
    })
    
  })
  
  downloadRdsObject("pcaResults", res.pca)
  
  # get_pca_var is slow, so better use it once for all
  res.pca.var.coord <- eventReactive(res.pca(), {
    res.pca.var <- get_pca_var(res.pca())
    res.pca.var.coord <- data.table(res.pca.var$coord)
    dim1 = res.pca.var.coord[[1]]
    dim2 = res.pca.var.coord[[2]]
    dim3 = res.pca.var.coord[[3]]
    dim4 = res.pca.var.coord[[4]]
    dim5 = res.pca.var.coord[[5]]
    dim6 = res.pca.var.coord[[6]]
    return(list(dim1, dim2, dim3, dim4, dim5, dim6, res.pca.var.coord))
  })
    #PCA plot
    pcaIndPlotlyObj <- reactive({
      pcaIndPlot(res.pca(), input$xdim, input$ydim, mt_samplemetadata$samplemetadata)
    })
    screePlotlyObj <- reactive({
        screePlot(res.pca())
    })
    pcaVarPlotlyObj <- reactive({
       pcaVarPlot(res.pca.var.coord(), pcaSelectedSamples(), input$xdim, input$ydim, input$pcamarkerplottype, markerMaxIntensity())
    })
    output$pcaIndPlotly <- renderPlotly({
        pcaIndPlotlyObj()
    })
    output$screePlotly <- renderPlotly({
        screePlotlyObj()
    })
    output$pcaVarPlotly <- renderPlotly({
        pcaVarPlotlyObj()
    })

# download handlers for all PCA plots
    downloadSvgPlot("pcaIndPlot", pcaIndPlotlyObj)
    downloadSvgPlot("pcaScreePlot", screePlotlyObj)
    downloadSvgPlot("pcaVarPlot", pcaVarPlotlyObj)
    downloadSvgPlot("pcaSelectedMarkerPlot", pcaSelectedMarkerPlotObj)


# render table of selected markers
      output$pcaSelectedMarkerTable <- renderDT(
      cbind(pcaSelectedMarkerData$data[[2]], pcaSelectedMarkerData$data[[1]]),
      # style = "bootstrap",
      filter = "top",
      options = list(scrollX = TRUE)
      )

      # needed to reset selection of rows
      proxyPca = dataTableProxy('pcaSelectedMarkerTable')

      observeEvent(input$pca_resetSelection, {
        proxyPca %>% selectRows("")
      })

      # selection events on markers plot
      pca.event.data.clicked <- reactive({
        req(res.pca())
        event_data("plotly_click", source = "pcaselect")
      })
      pca.event.data.selected <- reactive({
        req(res.pca())
        event_data("plotly_selected", source = "pcaselect")
      })
      # store selected markers data in reactive values object
      pcaSelectedMarkerData <- reactiveValues()
      observeEvent(pca.event.data.clicked(), {
        req(res.pca())
        event <- pca.event.data.clicked()
        s <- as.numeric(event$pointNumber) + 1
        # save in reactiveValues object as datamatrix for table display
        selecteddata <- mt_dataTable()[[1]][s,]
        selectedvariablemetadata <- mt_dataTable()[[2]][s,]
        pcaSelectedMarkerData$data <- list(selecteddata, selectedvariablemetadata, mt_dataTable()[[3]])
        # then preparing data for plotting
        data <- pcaSelectedMarkerData$data
        datamatrix <- cbind(data[[2]][, 1], data[[1]])
        pm <- melt(datamatrix, id = c("PrimaryId"))
        # directly save in reactiveValues object as pm for direct plotting without selecting line in Table
        pcaSelectedMarkerData$pm <- pm
      })
      observeEvent(pca.event.data.selected(), {
        event <- pca.event.data.selected()
        s <- as.numeric(event$pointNumber) + 1
        # save in reactiveValues object as datamatrix for table display
        selecteddata <- mt_dataTable()[[1]][s,]
        selectedvariablemetadata <- mt_dataTable()[[2]][s,]
        pcaSelectedMarkerData$data <- list(selecteddata, selectedvariablemetadata, mt_dataTable()[[3]])
        # do not plot directly, wait for selection of a line in the table
      })

      # download handler for PCA selected marker table
          downloadCsvTable("pcaSelMarkers", reactive(cbind(pcaSelectedMarkerData$data[[2]], pcaSelectedMarkerData$data[[1]])))

          # save markertable in memory
          saveMt("Selected markers from PCA", reactive("Selected markers from PCA"), reactive(pcaSelectedMarkerData$data), mt_dataTable, reactive(mt_list))

      observe({
        req(input$pcaSelectedMarkerTable_rows_selected)
        s = input$pcaSelectedMarkerTable_rows_selected
        data <- pcaSelectedMarkerData$data
        datamatrix <- cbind(data[[2]][, 1], data[[1]])
          if(length(s)) {
            #s <- c(1,2,3)
              p <- datamatrix[s, , drop = F]
              #p$id = row.names(p)
              pm <- melt(p, id = c("PrimaryId"))
            } else {
              pm <- NULL
            }
        pcaSelectedMarkerData$pm <- pm
      })

      pcaSelectedMarkerPlotObj <- reactive({
        req(pcaSelectedMarkerData$pm)
        pm <- pcaSelectedMarkerData$pm
          plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type="bar") %>%
            layout(title = paste("Selected marker (", pm$PrimaryId[1] ,") - summary plot", sep=""),
                   xaxis = list(title = ""),
                   yaxis = list(title = "Intensity"))
        })

        output$pcaSelectedMarkerPlot <- renderPlotly({
          pcaSelectedMarkerPlotObj()
        })

  # ============================================================================
  # 3D PCA
  # ============================================================================

         # select/deselect all button

         observe({
          if (input$selectall3d > 0) {
            if (input$selectall3d %% 2 == 0){
              updateCheckboxGroupInput(session=session,
                                       inputId="pca3dSamples",
                                       selected=mt_samplelist())

            } else {
              updateCheckboxGroupInput(session=session,
                                       inputId="pca3dSamples",
                                       selected = "")

            }}
        })

          #return data table with intensities for samples selected by user in statSamples input
          pca3dSelectedSamples <- eventReactive(input$pca3dcalcbutton, {
            req(input$pca3dcalcbutton)
              dt <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
              # remove variables with only 0s in all samples.
              dt <- dt[rowSums(abs(dt[, -1]))>0, ]
              remainingmarkers <- dt[,PrimaryId]
              variables <- variableMetadata()[PrimaryId %in% remainingmarkers,]
            statdt <- dt[,input$pca3dSamples, with=F]
            statdt <- list(statdt, variables)
            return(statdt)
          })

          res.pca3d <- eventReactive(input$pca3dcalcbutton,
            {
              req(input$pca3dSamples)
              res.pca3d <- pcaCalc(pca3dSelectedSamples(), input$scale3d)
              return(res.pca3d)
            }
          )

          # download option of pca results once available

          observeEvent(res.pca3d(), {
            output$pca3dsaverds <- renderUI({
                tagList(
                  br(),
                  p("Save PCA result (large prcomp object) as RDS file for further reimportation in R:"),
                  downloadRdsButton("pca3dResults", "Download as RDS")
                )
            })

          })

          downloadRdsObject("pca3dResults", res.pca3d)

          # get_pca_var is slow, so better use it once for all and not in the plotting function (called each time a dimension input is changed)
          res.pca3d.var.coord <- eventReactive(res.pca3d(), {
            res.pca3d.var <- get_pca_var(res.pca3d())
            res.pca3d.var.coord <- data.table(res.pca3d.var$coord)
            dim1 = res.pca3d.var.coord[[1]]
            dim2 = res.pca3d.var.coord[[2]]
            dim3 = res.pca3d.var.coord[[3]]
            dim4 = res.pca3d.var.coord[[4]]
            dim5 = res.pca3d.var.coord[[5]]
            dim6 = res.pca3d.var.coord[[6]]
            return(list(dim1, dim2, dim3, dim4, dim5, dim6, res.pca3d.var.coord))
          })
            #PCA plot
            pca3dIndPlotlyObj <- reactive({
              pca3dIndPlot(res.pca3d(), input$xdim3d, input$ydim3d, input$zdim3d, input$pca3dmarkersize, mt_samplemetadata$samplemetadata)
            })
            output$pca3dIndPlotly <- renderPlotly({
                pca3dIndPlotlyObj()
            })

        # download handler for 3D PCA plot
            downloadSvgPlot("pca3dIndPlot", pca3dIndPlotlyObj)


  # ============================================================================
  # OPLS-DA
  # ============================================================================

    # get list of all factors available in GroupID column of samplemetadata

    # OPLS-DA choose group 1 among list of GroupID
    output$oplsGroup1 <- renderUI({

      selectizeInput("oplsgroup1", "Select group 1:",
                     choices = unique(mt_samplemetadata$samplemetadata[,GroupID]),
                     options = list(
                       placeholder = 'Please select an option below',
                       onInitialize = I('function() { this.setValue(""); }')
                       )
      )
    })
    # OPLS-DA choose group 2 among list of GroupID
    output$oplsGroup2 <- renderUI({
      selectizeInput("oplsgroup2", "Select group 2:",
                     choices = unique(mt_samplemetadata$samplemetadata[,GroupID]),
                     options = list(
                       placeholder = 'Please select an option below',
                       onInitialize = I('function() { this.setValue(""); }')
                     )
      )
    })

    #OPLS-DA sample choice
    output$oplsGroupList1 <- renderUI({
      #checkboxGroupInput("oplsSamples", "Select sample(s):", samplelist(), selected=samplelist())
      bucket_list(
                           header = NULL,
                           group_name = "opls_groups",
                           orientation = "horizontal",
                           add_rank_list(
                               text = "Drag from here",
                               labels = mt_samplelist(),
                               input_id = "opls_rank_list_1"
                             )
                             ,
                             add_rank_list(
                                 text = "to group 1",
                                 labels = NULL,
                                 input_id = "oplsgrouplist1"
                             ),
                             add_rank_list(
                               text = "to group 2",
                               labels = NULL,
                               input_id = "oplsgrouplist2"
                           )
                         )
      # selectizeInput(
      #   'oplsgrouplist1', 'Select samples in group 1', choices = mt_samplelist(), multiple = TRUE
      # )
      })
    # output$oplsGroupList2 <- renderUI({
    #   selectizeInput(
    #     'oplsgrouplist2', 'Select samples in group 2', choices = mt_samplelist(), multiple = TRUE
    #   )
    # })
    # todo: grouplist2 = samplelist() - selected samples in grouplist1

    #return data table with intensities for samples from the two selected groups
   oplsSelectedSamples <- reactive({
     if(input$oplsRadioGroups == 1) {
       req(input$oplsgroup1)
       req(input$oplsgroup2)
       selectedgroups <- c(input$oplsgroup1, input$oplsgroup2)
       smt = mt_samplemetadata$samplemetadata
        samplenames <- smt[smt[,GroupID] %in% selectedgroups, SampleName]
        oplsdt <- mt_dataTable()[[1]][, samplenames, with=F]
        return(oplsdt)
     }
     if(input$oplsRadioGroups == 2) {
       req(input$oplsgrouplist1)
       req(input$oplsgrouplist2)
       oplsdt <- mt_dataTable()[[1]][,c(input$oplsgrouplist1, input$oplsgrouplist2), with=F]
       return(oplsdt)
     }

    })

    selectedSampleNames <- reactive({
      names(oplsSelectedSamples())
    })

    variableMetadata <- reactive({
      mt_dataTable()[[2]]
    })
    # get highest intensity of each marker in all samples selected for opls calculation (not all samples from initial dataset), to get S-plot with bubbles proportional to the highest intensity
    oplsMarkerMaxIntensity <- reactive({
      req(input$oplscalcbutton)
      selectedsamples <- oplsSelectedSamples()
      primary_id <- variableMetadata()[,1]
      # get index of column (sample) with highest intensity of marker (for each marker/line)
      indx <- max.col(selectedsamples, ties.method='first')
      selectedsamples <- as.data.frame(selectedsamples)
      # get table of max values from their indexes
      max <- as.data.table(selectedsamples[cbind(1:nrow(selectedsamples), indx)])
      setnames(max, "max")
      dt <- cbind(primary_id, max)
      return(dt)
    })


    # observe changes in samples selection to update groups available in select input menus
    groupIDs <- reactive({
      if(input$oplsRadioGroups == 1) {
        # get factor column from selected samples
        smt = mt_samplemetadata$samplemetadata
        # keeps the initial order of groupIDs, even if selected in different order by the user:
        groupIDs <- smt[smt[,SampleName] %in% names(oplsSelectedSamples()), GroupID]
        # TODO :convert groupIDs names to numeric factor
        groupIDs <- as.factor(groupIDs)
        return(groupIDs)
      }
      if(input$oplsRadioGroups == 2) {
        # create factor list from number of selected samples assigned to the two groups
        groupIDs <- c(rep(1, length(input$oplsgrouplist1)), rep(2,length(input$oplsgrouplist2)))
        groupIDs <- as.factor(groupIDs)
        return(groupIDs)
      }
    })
    # output$selectedGroups <- renderText({
    #   #names(oplsSelectedSamples())
    #   groupIDs()
    # })

    # pass data table with intensities for samples selected by user in statSamples as input to opls function

    res.opls <- eventReactive(input$oplscalcbutton,
                              {
                                res.opls <- oplsCalc(oplsSelectedSamples(), groupIDs(), variableMetadata())
                                return(res.opls)
                              }
    )

    # download option of opls results once available

    observeEvent(res.opls(), {
      res <<- res.opls()
      output$oplssaverds <- renderUI({
          tagList(
            br(),
            p("Save OPLS result (large list object) as RDS file for further reimportation in R:"),
            downloadRdsButton("oplsResults", "Download as RDS"),
            p("Save OPLS S-plot data as RDS file for further reimportation in R:"),
            downloadRdsButton("oplsSplot", "Download as RDS")
          )
      })

    })

    downloadRdsObject("oplsResults", res.opls)


    splotdt <- reactive(
      {
        splotdt <- oplsSPlotCalc(variableMetadata(), res.opls())
        # keep only markers kept by sample selecction and opls calculation
        maxintensity <- oplsMarkerMaxIntensity()[PrimaryId %in% splotdt$PrimaryId, ]
        # gets reordered by increasing PrimaryId:
        splotdt <- merge(splotdt, maxintensity, by = "PrimaryId")
          return(splotdt)
      }
    )

    downloadRdsObject("oplsSplot", splotdt)

    # OPLS plots
    oplsScorePlotlyObj <- reactive({
      req(input$oplscalcbutton)
      oplsScorePlot(res.opls(), selectedSampleNames(), groupIDs())
    })
    oplsSPlotlyObj <- reactive({
      req(input$oplscalcbutton)
      oplsSPlot(splotdt(), type = "scatter", input$oplsmarkerplottype)
    })

    # store table of selected markers in reactivevalues object
    oplsSelectedMarkerData <- reactiveValues()

    output$oplsSelectedMarkerTable <- renderDT(
    oplsSelectedMarkerData$data[[1]],
    filter = "top",
    options = list(scrollX = TRUE)
    )

    # needed to reset selection of rows
    proxyOpls = dataTableProxy('oplsSelectedMarkerTable')

    observeEvent(input$opls_resetSelection, {
      proxyOpls %>% selectRows("")
    })

    # marker selection events
    opls.event.data.clicked <- reactive({
      req(res.opls())
      event_data("plotly_click", source = "oplsselect")
    })
    opls.event.data.selected <- reactive({
      req(res.opls())
      event_data("plotly_selected", source = "oplsselect")
    })

    observeEvent(opls.event.data.clicked(), {
      req(res.opls())
      event <- opls.event.data.clicked()
      s <- as.numeric(event$pointNumber) + 1
      # save in reactiveValues object as datamatrix for table display

      # data <- pcaSelectedMarkerData$data
      # datamatrix <- cbind(data[[2]][, 1], data[[1]])

      selectedMarkerId <- splotdt()[s,PrimaryId]
      data = cbind(mt_dataTable()[[2]][,1], mt_dataTable()[[1]])
      selecteddata = data[PrimaryId %in% selectedMarkerId,]
      selectedvariablemetadata <- mt_dataTable()[[2]][PrimaryId %in% selectedMarkerId,]
      # add maxintensities, p1 and pcorr1 values to the displayed table
      selectedoplsdata <- splotdt()[PrimaryId %in% selectedMarkerId, ]
      # merging by PrimaryId gets right order, but since it is ordered by pcorr1, order is different than in selecteddata
      selectedvariablemetadata <- merge(selectedvariablemetadata, selectedoplsdata, by="PrimaryId")
      # merging again by PrimaryId to get right order
      seldata <- merge(selectedvariablemetadata, selecteddata, by = "PrimaryId")
      # save in reactiveValues object as datamatrix for table display
      oplsSelectedMarkerData$data <- list(seldata, mt_dataTable()[[3]])
      # then preparing data for plotting
      data <- oplsSelectedMarkerData$data
      datamatrix <- data[[1]]
      pm <- melt(datamatrix, id = c("PrimaryId"))
      # directly save in reactiveValues object as pm for direct plotting without selecting line in Table
      oplsSelectedMarkerData$pm <- pm
    })
    observeEvent(opls.event.data.selected(), {
      event <- opls.event.data.selected()
      s <- as.numeric(event$pointNumber) + 1
      selectedMarkerId <- splotdt()[s,PrimaryId]
      # full matrix + PrimaryId
      data = cbind(mt_dataTable()[[2]][,1], mt_dataTable()[[1]])
      # selected markers, in all samples
      selecteddata = data[PrimaryId %in% selectedMarkerId,]
      # variablemetadata for selected markers
      selectedvariablemetadata <- mt_dataTable()[[2]][PrimaryId %in% selectedMarkerId,]
      # add maxintensities, p1 and pcorr1 values to the displayed table
      selectedoplsdata <- splotdt()[PrimaryId %in% selectedMarkerId, ]
      # merging by PrimaryId gets right order, but since it is ordered by pcorr1, order is different than in selecteddata
      selectedvariablemetadata <- merge(selectedvariablemetadata, selectedoplsdata, by="PrimaryId")
      # merging again by PrimaryId to get right order
      seldata <- merge(selectedvariablemetadata, selecteddata, by = "PrimaryId")
      # save in reactiveValues object as datamatrix for table display
      oplsSelectedMarkerData$data <- list(seldata, mt_dataTable()[[3]])
      # do not plot directly, wait for selection of a line in the table
    })
    observe({
      req(input$oplsSelectedMarkerTable_rows_selected)
      s = input$oplsSelectedMarkerTable_rows_selected
      data <- oplsSelectedMarkerData$data
      datamatrix <- data[[1]][,-(2:8)]
        if(length(s)) {
          #s <- c(1,2,3)
            p <- datamatrix[s, , drop = F]
            #p$id = row.names(p)
            pm <- melt(p, id = c("PrimaryId"))
          } else {
            pm <- NULL
          }
      oplsSelectedMarkerData$pm <- pm
    })

    # download handler for opls selected marker table
        downloadCsvTable("oplsSelMarkers", reactive(oplsSelectedMarkerData$data[[1]]))

    # save markertable in memory
    saveMt("Selected markers from OPLS-DA", reactive("Selected markers from OPLS-DA"), reactive(list(oplsSelectedMarkerData$data[[1]][,-(1:8)], oplsSelectedMarkerData$data[[1]][,1:8], oplsSelectedMarkerData$data[[2]])), mt_dataTable, reactive(mt_list))


    oplsSelectedMarkerPlotObj <- reactive({
      # event.data <- event_data("plotly_click", source = "oplsselect")
      #
      # if(is.null(event.data) == T) return(NULL)

      #print(event.data$pointNumber[1])
      # s <- as.numeric(event.data$pointNumber) + 1
      #print(s)
      # à modifier pour n'avoir que la table des échantillons considérés pour le calcul (et donc affichés)
      #datamatrix <- cbind(dataTable0()[[1]][s, 1], dataTable0()[[1]][s, 6:ncol(dataTable0()[[1]])])

      # datamatrix <- merge(splotdt()[s, 1], mt_dataTable()[[1]][, -(2:5)], by = "PrimaryId")

      req(oplsSelectedMarkerData$pm)
      pm <- oplsSelectedMarkerData$pm
      plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type="bar") %>%
        layout(title = paste("Selected marker (", pm$PrimaryId[1] ,") - summary plot", sep=""),
               xaxis = list(title = ""),
               yaxis = list(title = "Intensity"))

    })

    # rendering OPLS plots
    output$oplsScorePlotly <- renderPlotly({
      oplsScorePlotlyObj()
    })
    output$oplsSPlotly <- renderPlotly({
      oplsSPlotlyObj()
      oplsSPlot(splotdt(), type = "scattergl", input$oplsmarkerplottype)
    })
    output$oplsSelectedMarkerPlot <- renderPlotly({
        oplsSelectedMarkerPlotObj()
    })
    # download handlers for all OPLS plots
        downloadSvgPlot("oplsScorePlot", oplsScorePlotlyObj)
        downloadSvgPlot("oplsSPlot", oplsSPlotlyObj)
        downloadSvgPlot("oplsSelectedMarkerPlot", oplsSelectedMarkerPlotObj)



  # ============================================================================
  # Kendrick analysis
  # ============================================================================

     output$ka_sample1 <- renderUI({
      selectizeInput(
        'ka_sample1', 'Select first sample:', choices = mt_samplelist(), multiple = FALSE
      )
     })
     output$ka_sample2 <- renderUI({
      selectizeInput(
        'ka_sample2', 'Select second sample:', choices = mt_samplelist(), multiple = FALSE
      )
     })
     kaKendrickMasses <- reactive({
       req(input$ka_ratiogroup)
       masses <- kendrickMassCalc(input$ka_ratiogroup)
     })

     output$ka_kendrickmass <- renderText({
       masses <- kaKendrickMasses()
       if (input$ka_mode == 2) {
         -masses["exactmass"][1,]
       } else {
       masses["exactmass"][1,]
     }
     })

     kaKendrickResults <- eventReactive(input$ka_calcbutton, {
       req(input$ka_sample1)
       req(input$ka_sample2)
       data = cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
       kendrickComp(data, input$ka_sample1, input$ka_sample2, kaKendrickMasses(), input$ka_mode, input$ka_diffthreshold)
     })

     output$ka_datatable <- renderDT(
     kaKendrickResults(),
     # style = "bootstrap",
     filter = "top",
     options = list(scrollX = TRUE)
     )
     # download handler for marker table from Kendrick analysis
         downloadCsvTable("ka_markers", kaKendrickResults)

     # render Kendrick plot
   ka_kendrickPlotlyObj <- reactive({
     req(input$kendrickSamples)
     ka_kendrickPlot(kaKendrickResults(), input$kendrick_threshold, input$kendrick_bubblesize, input$ka_sample1, input$ka_sample2, session)
   })
   output$ka_kendrickPlot <- renderPlotly({
      ka_kendrickPlotlyObj()
   })
   # download Handler for Kendrick Plot
 downloadSvgPlot("ka_kendrickplot", ka_kendrickPlotlyObj)

  # ============================================================================
  # PFAS screening
  # ============================================================================

  output$pfas_repeating_units_path <- renderText({
    path <- pfas_default_repeating_units()
    if (is.null(path)) "Repeating units: default [CF2]n only" else paste("Repeating units:", normalizePath(path, mustWork = FALSE))
  })

  output$pfas_ccs_library_path <- renderText({
    path <- pfas_default_ccs_library()
    if (is.null(path)) "CCS library: not found" else paste("CCS library:", normalizePath(path, mustWork = FALSE))
  })

  # Dynamic repeating-units checkboxes: read all units from the CSV,
  # pre-select those enabled in the file (typically just [CF2]n)
  output$pfas_repeating_units_selector <- renderUI({
    all_units <- pfas_all_repeating_units()
    # Build labelled choices: "Name  (Formula)"
    choices   <- setNames(all_units$Name,
                          paste0(all_units$Name, "  (", all_units$Formula, ")"))
    defaults  <- all_units$Name[all_units$Enabled]
    checkboxGroupInput(
      "pfas_units",
      label    = NULL,
      choices  = choices,
      selected = defaults
    )
  })

  # Dynamic sample selector: populated from the current marker table's sample metadata.
  # Defaults to non-blank samples (SampleType != "Blank"). Falls back to all samples.
  output$pfas_sample_selector <- renderUI({
    req(mt_dataTable())
    sm <- mt_dataTable()[[3]]
    all_samples <- as.character(sm$SampleName)
    default_sel <- if ("SampleType" %in% names(sm)) {
      as.character(sm$SampleName[!grepl("blank", sm$SampleType, ignore.case = TRUE)])
    } else {
      all_samples
    }
    # Group choices by GroupID if available
    if ("GroupID" %in% names(sm)) {
      choices <- split(as.character(sm$SampleName), sm$GroupID)
    } else {
      choices <- all_samples
    }
    pickerInput(
      "pfas_samples",
      label    = NULL,
      choices  = choices,
      selected = default_sel,
      multiple = TRUE,
      options  = pickerOptions(
        actionsBox         = TRUE,
        selectedTextFormat = "count > 3",
        countSelectedText  = "{0} samples selected",
        liveSearch         = TRUE,
        size               = 8
      )
    )
  })

  pfasResults <- eventReactive(input$pfas_run, {
    req(mt_dataTable())
    showModal(modalDialog("Running PFAS screening, please wait...", footer = NULL, easyClose = TRUE))
    on.exit(removeModal())
    pfas_analyze_markertable(
      mt_dataTable(),
      mz_tolerance_ppm       = input$pfas_mz_tolerance,
      ccs_percent            = input$pfas_ccs_percent,
      predicted_ccs_extra    = input$pfas_pred_ccs_extra,
      experimental_ccs_extra = input$pfas_exp_ccs_extra,
      kmd_tolerance          = input$pfas_kmd_tolerance,
      md_lower               = input$pfas_md_range[1],
      md_upper               = input$pfas_md_range[2],
      polarity               = input$pfas_polarity,
      selected_samples       = input$pfas_samples,
      selected_units         = if (length(input$pfas_units) > 0) input$pfas_units else NULL
    )
  })

  output$pfas_total_candidates <- renderValueBox({
    req(pfasResults())
    n <- pfasResults()[as.character(Score) != "E", .N]
    valueBox(n, "PFAS candidates", icon = icon("filter"), color = "lightblue")
  })

  output$pfas_confident_ids <- renderValueBox({
    req(pfasResults())
    n <- pfasResults()[as.character(Score) %in% c("A", "A-"), .N]
    valueBox(n, "Confident IDs", icon = icon("check"), color = "success")
  })

  output$pfas_series_count <- renderValueBox({
    req(pfasResults())
    n <- pfasResults()[max_homologous_series_count >= 2, uniqueN(max_homologous_series_id)]
    valueBox(n, "Homologous series", icon = icon("project-diagram"), color = "info")
  })

  pfasScorePlotlyObj <- reactive({
    req(pfasResults())
    pfas_score_plot(pfasResults())
  })

  output$pfas_score_plot <- renderPlotly({
    pfasScorePlotlyObj()
  })

  downloadSvgPlot("pfas_score_plot", pfasScorePlotlyObj)

  output$pfas_kmd_plot <- renderPlotly({
    req(pfasResults())
    pfas_kmd_plot(pfasResults())
  })

  output$pfas_ccs_plot <- renderPlotly({
    req(pfasResults())
    pfas_ccs_plot(pfasResults())
  })

  output$pfas_series_plot <- renderPlotly({
    req(pfasResults())
    pfas_series_plot(pfasResults())
  })

  output$pfas_3d_plot <- renderPlotly({
    req(pfasResults())
    pfas_3d_plot(pfasResults())
  })

  output$pfas_kaufmann_plot <- renderPlotly({
    req(pfasResults())
    ref_path <- file.path("..", "FlouroMatch_IM_V2", "Visualizer",
                          "Template_Files", "2020_EPA_MasterList_Kauffman_Plots.csv")
    pfas_kaufmann_plot(pfasResults(),
                       reference_path = if (file.exists(ref_path)) ref_path else NULL)
  })

  output$pfas_results <- renderDT(
    pfasResults(),
    filter = "top",
    options = list(scrollX = TRUE, pageLength = 25)
  )

  downloadCsvTable("pfas_results", pfasResults)

  # ============================================================================
  # mt comparison
  # ============================================================================

# source table selection

output$cmt_source_table_choice <- renderUI({
  selectInput("cmt_ch_source_table",
    choices = names(mt_list),
    label = NULL
  )
})

# destination table selection

output$cmt_destination_table_choice <- renderUI({
  selectInput("cmt_ch_destination_table",
    choices = names(mt_list),
    label = NULL
  )
})

# source table object
cmt_source_table <- reactive(
 {
   req(input$cmt_ch_source_table)
   if (input$cmt_source_type == 1) {
     selected_datatable <- input$cmt_ch_source_table
     dt <- mt_list[[selected_datatable]]
   }
   else {
     inFile <- input$cmt_fi_source_table
     if (is.null(inFile)) return(NULL)
     datafile <- fread(inFile$datapath)
     dt <- markertablePrep(datafile, inFile$name)
   }
   return(dt)
 }
)

# destination table object
cmt_destination_table <- reactive(
 {
   req(input$cmt_ch_destination_table)
   if (input$cmt_destination_type == 1) {
     selected_datatable <- input$cmt_ch_destination_table
     dt <- mt_list[[selected_datatable]]
   }
   else {
     inFile <- input$cmt_fi_destination_table
     if (is.null(inFile)) return(NULL)
     datafile <- fread(inFile$datapath)
     dt <- markertablePrep(datafile, inFile$name)
   }
   return(dt)
 }
)
cmtMarkerData <- reactiveValues()

# render names of tables
output$cmt_source_name = renderText({
  req(cmt_source_table())
  if (!is.null(cmt_source_table()))
    cmt_source_table()[[4]]$rawmtname
})
output$cmt_destination_name = renderText({
  req(cmt_destination_table())
  if (!is.null(cmt_destination_table()))
    cmt_destination_table()[[4]]$rawmtname
})
# render number of markers
output$cmt_source_markernumber <- renderText({
  req(cmt_source_table())
  if (!is.null(cmt_source_table()))
    cmt_source_table()[[1]][,.N]
})
output$cmt_destination_markernumber <- renderText({
  req(cmt_destination_table())
  if (!is.null(cmt_destination_table()))
    cmt_destination_table()[[1]][,.N]
})

cmt_source_variablemetadata <- reactive(
  {
    req(cmt_source_table())
    if (!is.null(cmt_source_table())) return(cmt_source_table()[[2]])
  }
)

cmt_destination_variablemetadata <- reactive(
  {
    req(cmt_destination_table())
    if (!is.null(cmt_destination_table())) return(cmt_destination_table()[[2]])
  }
)

# render if ccs values available
output$cmt_source_ccspresence <- renderText({
  req(cmt_source_variablemetadata())
  if ("ccs" %in% names(cmt_source_variablemetadata())) {
    "yes"
  } else {"no"}
})
output$cmt_destination_ccspresence <- renderText({
  req(cmt_destination_variablemetadata())
  if ("ccs" %in% names(cmt_destination_variablemetadata())) {
    "yes"
  } else {"no"}
})
# check if ccs available in tables and return a warning message if not

output$cmt_dt_or_ccs <- renderUI({
if ("ccs" %in% names(cmt_source_variablemetadata()) && "ccs" %in% names(cmt_destination_variablemetadata())
) {
  tags$span(HTML('CCS values available in both tables, they will be used for the comparison of markers.'), style = "color: green")
  } else {
  tags$span(HTML('<i class="fa fa-exclamation" style = "color:red;"></i> CCS values not available in all tables of markers. Only Drift Time will be used for the comparison, but keep in mind that drift times can be quite different between different analytical sequences due to recalibration. For more precision, use tables containing CCS values.'), style = "color: red")
  }
})

output$cmt_dt_or_ccs_slider <- renderUI({
  if ("ccs" %in% names(cmt_source_variablemetadata()) && "ccs" %in% names(cmt_destination_variablemetadata())
  ) {
    sliderInput("cmt_ccs_tolerance", "CCS tolerance", min = 0, max = 5, value = 2, step = 0.1, round = 0)
   } else {
    sliderInput("cmt_dt_tolerance", "DT tolerance", min = 0, max = 5, value = 1, step = 0.1, round = 0)
   }
 })

# launch comparison and return common markers (markers from source table found in destination table)
observeEvent(input$cmt_searchbutton, {
  shiny::validate(
    shiny::need(cmt_source_table(), "Please load a source table") %then%
    shiny::need(cmt_destination_table(), "Please load a destination table")
  )
  if (!is.null(input$cmt_ccs_tolerance)) {
  cmtMarkerData$found_markers = compare_mt(cmt_source_table(), cmt_destination_table(), input$cmt_rt_tolerance, input$cmt_dt_tolerance, input$cmt_mz_tolerance, input$cmt_ccs_tolerance)
} else {
  cmtMarkerData$found_markers = compare_mt(cmt_source_table(), cmt_destination_table(), input$cmt_rt_tolerance, input$cmt_dt_tolerance, input$cmt_mz_tolerance)
}
})

# Render the data table of markers found
output$cmt_found_markers <- renderDT(
  cmtMarkerData$found_markers %>% datatable(class="nowrap",
  # style = "bootstrap",
  filter = "top",
  options = list(scrollX = TRUE)
)
)

# download handler for table of common markers
downloadCsvTable("cmt_common_markers", reactive(cmtMarkerData$found_markers))



  # ============================================================================
  # Degradation Products Module - APPEL DU MODULE
  # ============================================================================
degradationProductsServer(input, output, session, 
                          reactive(mt_list))

} #end of server function
