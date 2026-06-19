#
# MarkerTable Shiny Application - Package version
# This app is identical to the standalone markertable-app, but uses msmarkr package functions.
#
# To run: msmarkr::run_markertable_app()
#

library(shiny)
library(bs4Dash)
library(shinyjs)
library(shinythemes)
library(shinyjqui)
library(shinycssloaders)
library(shinyWidgets)
library(jsTreeR)
library(jsonlite)
library(plotly)
library(DT)
library(data.table)
library(sortable)
library(dplyr)
library(dtplyr)
library(limma)
library(eulerr)
library(factoextra)
library(UpSetR)
library(RColorBrewer)
library(Rdisop)
library(Morpho)
library(ggplot2)
library(forcats)
library(ggpubr)

# Load all package functions
library(msmarkr)

# Source degradation module (not yet exported in installed package version)
pkg_root <- system.file(package = "msmarkr")
# When running from inst/shiny-app via devtools::load_all or source, the R/ files
# may not be in the installed package. Try the development source tree first.
app_dir <- getwd()
dev_R_dir <- normalizePath(file.path(app_dir, "..", "..", "R"), mustWork = FALSE)
if (file.exists(file.path(dev_R_dir, "degradation_helpers.R"))) {
  source(file.path(dev_R_dir, "degradation_helpers.R"), local = FALSE)
  source(file.path(dev_R_dir, "degradationProducts.R"), local = FALSE)
} else if (exists("degradationProductsServer", where = asNamespace("msmarkr"), inherits = FALSE)) {
  # Already available from installed package — nothing to do
} else {
  warning("degradationProductsServer not found — degradation tab will not work")
}

options(shiny.port = 3838)

# ============================================================================
# MODULES (not exported from package, defined here)
# ============================================================================

downloadCsvButton <- function(id, label) {
  ns <- NS(id)
  downloadButton(ns("csvexport"), label = label)
}

downloadCsvTable <- function(id, table) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$csvexport <- downloadHandler(
      filename = function() { paste(ns("csvexport"), ".csv", sep = "") },
      content = function(file) {
        showModal(modalDialog("Preparing the download as CSV table, please wait...", footer = NULL, easyClose = TRUE))
        write.csv(table(), file, row.names = FALSE)
        removeModal()
      }
    )
  })
}

saveMtButton <- function(id, label) {
  ns <- NS(id)
  actionButton(ns("savemt"), label = label, icon = icon("database"))
}

saveMt <- function(id, process, table, mt_dataTable, mt_list) {
  moduleServer(id, function(input, output, session) {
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
      mtname <- substr(ns("savemt"), 1, nchar(ns("savemt")) - 7)
      mt_list[[mtname]] <- list("dt" = selectedMarkers, "variablemetadata" = variablemetadata, "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
      output$savemt <- renderUI({
        tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> Table saved'), style = "color: green")
      })
    })
  })
}

downloadMtButton <- function(id, label) {
  ns <- NS(id)
  downloadButton(ns("downloadmt"), label = label)
}

downloadMt <- function(id, table, mt_dataTable) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$downloadmt <- downloadHandler(
      filename = function() { paste(ns("mt"), ".csv", sep = "") },
      content = function(file) {
        showModal(modalDialog("Preparing the download as CSV table, please wait...", footer = NULL, easyClose = TRUE))
        on.exit(removeModal())
        tdt <- table()[[1]]
        variablemetadata <- table()[[2]]
        samplemetadata <- mt_dataTable()[[3]]
        samplemetadata <- samplemetadata[SampleName %in% colnames(tdt), ]
        tdt <- cbind(variablemetadata, tdt)
        dt <- transpose(tdt)
        cols <- as.data.frame(names(tdt))
        cols <- as.data.frame(cols[-1, ])
        names(cols) <- "PrimaryId"
        nulls <- rep(NA, length(variablemetadata) - 1)
        nulls <- as.data.frame(cbind(nulls, nulls, nulls))
        names(nulls) <- names(samplemetadata)
        samplemetadata <- rbind(nulls, samplemetadata)
        samplemetadata['Item description'] <- NA
        samplemetadata['Gender'] <- NA
        samplemetadata['Species'] <- NA
        samplemetadata['Dose'] <- NA
        samplemetadata['Study ID'] <- NA
        samplemetadata['Subject ID'] <- NA
        samplemetadata <- samplemetadata[, -1]
        colnames(samplemetadata)[1] <- "Group ID"
        colnames(samplemetadata)[2] <- "Sample type"
        top <- cbind(cols, samplemetadata)
        top2 <- rbind(names(top), top)
        names(top2) <- NULL
        finaldt <- cbind(top2, dt)
        write.table(finaldt, file, row.names = FALSE, col.names = FALSE)
      }
    )
  })
}

downloadSvgButton <- function(id, label) {
  ns <- NS(id)
  downloadButton(ns("svgexport"), label = label)
}

downloadSvgPlot <- function(id, plot) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (!file.exists("exported_fig")) { dir.create("exported_fig") }
    output$svgexport <- downloadHandler(
      filename = function() { paste(ns("svgexport"), ".svg", sep = "") },
      content = function(file) {
        showModal(modalDialog("Downloading SVG plot, please wait...", footer = NULL, easyClose = TRUE))
        on.exit(removeModal())
        filepath <- paste("exported_fig/", ns("svgexport"), ".svg", sep = "")
        save_image(plot(), filepath)
        file.copy(filepath, file)
      }
    )
  })
}

downloadRdsButton <- function(id, label) {
  ns <- NS(id)
  downloadButton(ns("rdsexport"), label = label)
}

downloadRdsObject <- function(id, object) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$rdsexport <- downloadHandler(
      filename = function() { paste(ns("rdsexport"), ".RDS", sep = "") },
      content = function(file) {
        showModal(modalDialog("Preparing the object as RDS file, please wait...", footer = NULL, easyClose = TRUE))
        on.exit(removeModal())
        saveRDS(object(), file)
      }
    )
  })
}

# ============================================================================
# FUNCTIONS NOT IN PACKAGE
# ============================================================================

Grpcomp <- function(datamatrix, samplemetadata, Graphtype, intensitythreshold) {
  group <- as.factor(samplemetadata$Compgroup)
  dt <- as.data.table(datamatrix[, PrimaryId])
  colnames(dt) <- "PrimaryId"
  for (i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[, Compgroup %in% levels(group)[i]], SampleName]
    tdt <- datamatrix[, names(datamatrix)[names(datamatrix) %in% samplenames], with = FALSE]
    tdt[, mean := rowMeans(.SD)]
    dt <- cbind(dt, tdt$mean)
    names(dt)[names(dt) == "V2"] <- levels(group)[i]
  }
  dt <- melt(dt, id = c("PrimaryId"))
  dt <- dt[dt[, .SD[, value] > intensitythreshold]]
  dt <- dcast(dt, PrimaryId ~ variable, value.var = "value")
  dt[is.na(dt)] <- 0
  if (Graphtype == 1) {
    dt2 <- dt[, -1]
    dt2 <- dt2 > 0
    a <- vennCounts(dt2)
    color <- brewer.pal(5, "Set2")
    p <- vennDiagram(a, circle.col = color)
  }
  if (Graphtype == 2) {
    dt2 <- dt[, -1]
    dt2 <- dt2 > 0
    p <- plot(euler(dt2, shape = "ellipse"), edges = list(col = "black"), labels = FALSE, legend = list(labels = colnames(dt2)),
              fontsize = 20, quantities = list(col = "black", fontsize = 15), fill = list(fill = brewer.pal(5, "Set2"), alpha = 0.6))
  }
  if (Graphtype == 3) {
    dt2 <- dt[, -1]
    dt2[dt2 != 0] <- 1
    p <- upset(dt2, sets = colnames(dt2), mb.ratio = c(0.55, 0.45), order.by = "freq", nintersects = NA,
               main.bar.color = "dodgerblue3", sets.bar.color = "dodgerblue3", matrix.color = "dodgerblue3",
               text.scale = c(3, 2, 3, 2, 3, 3))
  }
  return(p)
}

compare_mt <- function(source, destination, rt_tolerance, dt_tolerance, mz_tolerance, ccs_tolerance) {
  source_data <- source$variablemetadata
  sample <- destination$dt
  sample <- cbind(sample, list_sample = apply(sample > 0, 1, \(x) if (any(x)) names(x)[x]))
  destination_data <- destination$variablemetadata
  destination_data$list_sample <- sample$list_sample
  destination_data$list_sample <- vapply(destination_data$list_sample, paste, collapse = ", ", character(1L))
  destination_data$lowRetentionTime <- destination_data$RetentionTime - rt_tolerance
  destination_data$highRetentionTime <- destination_data$RetentionTime + rt_tolerance
  destination_data$lowMZ <- destination_data$mz - mz_tolerance
  destination_data$highMZ <- destination_data$mz + mz_tolerance
  if (missing(ccs_tolerance)) {
    destination_data$highDT <- destination_data$DriftTime + dt_tolerance
    destination_data$lowDT <- destination_data$DriftTime - dt_tolerance
    dt_final_data <- setDT(destination_data)[source_data,
      .(PrimaryId, mz, RetentionTime, DriftTime, i.PrimaryId, i.RetentionTime, i.mz, i.DriftTime, list_sample),
      on = .(lowRetentionTime < RetentionTime, highRetentionTime >= RetentionTime, lowDT < DriftTime, highDT >= DriftTime, lowMZ < mz, highMZ >= mz)][!is.na(PrimaryId)]
    setnames(dt_final_data, old = names(dt_final_data), new = c("destination.id", "destination.mz", "destination.rt", "destination.dt", "source.id", "source.rt", "source.mz", "source.dt", "present.in.samples.from.destination"))
  } else {
    destination_data$highCCS <- destination_data$ccs + ccs_tolerance
    destination_data$lowCCS <- destination_data$ccs - ccs_tolerance
    dt_final_data <- setDT(destination_data)[source_data,
      .(PrimaryId, mz, RetentionTime, ccs, i.PrimaryId, i.RetentionTime, i.mz, i.ccs, list_sample),
      on = .(lowRetentionTime < RetentionTime, highRetentionTime >= RetentionTime, lowCCS < ccs, highCCS >= ccs, lowMZ < mz, highMZ >= mz)][!is.na(PrimaryId)]
    setnames(dt_final_data, old = names(dt_final_data), new = c("destination.id", "destination.mz", "destination.rt", "destination.ccs", "source.id", "source.rt", "source.mz", "source.ccs", "present.in.samples.from.destination"))
  }
  return(dt_final_data)
}

custom.make.unique <- function(v1, sep = ".") {
  vec <- as.numeric(ave(v1, v1, FUN = seq_along))
  inds <- vec > 1
  v1[inds] <- paste(v1[inds], vec[inds], sep = sep)
  v1
}

checkAnalysis <- function(samples_datatable, samplemetadata) {
  cols <- names(samples_datatable)
  if ("sampleName" %in% cols) {
    setnames(samples_datatable, "sampleName", "SampleName")
  } else if (all(c("Name", "Replicate Number") %in% cols)) {
    samples_datatable[, new := do.call(paste, c(.SD, sep = "_replicate_")), .SDcols = c("Name", "Replicate Number")]
    samples_datatable[, SampleName := unlist(custom.make.unique(as.character(samples_datatable$new), sep = "_"))]
  } else {
    samplename_col <- cols[tolower(gsub("[^a-z]", "", tolower(cols))) == "samplename"][1]
    if (!is.na(samplename_col)) {
      setnames(samples_datatable, samplename_col, "SampleName")
    } else {
      return("Could not identify sample name column")
    }
  }
  check <- dplyr::all_equal(samples_datatable[, c("SampleName")], samplemetadata[, c("SampleName")], ignore_row_order = TRUE)
  return(check)
}

# ============================================================================
# UI
# ============================================================================
ui <- dashboardPage(skin = "blue",
  header = dashboardHeader(
    title = dashboardBrand(
      title = "Markers app",
      color = "white",
      image = "logo.svg"
    )
  ),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Welcome", tabName = "welcome", icon = icon("home")),
      menuItem("Input Raw data", tabName = "inputrawdata", icon = icon("file-import")),
      menuItemOutput("markertables"),
      menuItem("Export files for W4M", tabName = "exportW4M", icon = icon("file-export")),
      menuItem("Connect to UNIFI API", tabName = "unificonnect", icon = icon("plug")),
      menuItem("Preprocess", tabName = "preprocess", icon = icon("cogs")),
      menuItem("Plots", tabName = "plots", icon = icon("chart-bar"),
        menuSubItem("Raw Plot", tabName = "rawplot", icon = icon("chart-bar")),
        menuSubItem("Kendrick Plot", tabName = "kendrickplot", icon = icon("chart-bar"))
      ),
      menuItem("Statistics", tabName = "stat", icon = icon("stats", lib = "glyphicon"),
        menuSubItem("Summary statistics", tabName = "basicstats", icon = icon("stats", lib = "glyphicon")),
        menuSubItem("Group comparison", tabName = "comparison", icon = icon("stats", lib = "glyphicon")),
        menuSubItem("Fold change", tabName = "foldchange", icon = icon("stats", lib = "glyphicon")),
        menuSubItem("Correlations", tabName = "correlations", icon = icon("chart-line")),
        menuSubItem("PCA", tabName = "pca", icon = icon("stats", lib = "glyphicon")),
        menuSubItem("3D PCA", tabName = "3dpca", icon = icon("stats", lib = "glyphicon")),
        menuSubItem("OPLS-DA", tabName = "opls", icon = icon("stats", lib = "glyphicon")),
        menuSubItem("Kendrick analysis", tabName = "kendrickanalysis", icon = icon("project-diagram"))
      ),
      menuItem("Compare marker tables", tabName = "comparemt", icon = icon("clone")),
      menuItem("Degradation Products", tabName = "degradation", icon = icon("vial"))
    ),
    tags$div(
      tags$p("v0.9.2", style = "position:relative;padding-left:10%;color:#b8c7ce"),
      style = "position:fixed;bottom:0;width:230px"
    )
  ),
  ## Body content
  dashboardBody(
    tags$head(tags$script(src = "jstree.js")),
    tags$link(rel = "stylesheet", type = "text/css", href = "style.min.css"),
    useShinyjs(),
    extendShinyjs(script = "auth.js", functions = c("getToken", "useToken")),
    extendShinyjs(script = "explorer.js", functions = c("loadFolders", "loadSamples", "loadComponents", "loadSpectra", "loadChrom", "loadChromData")),
    extendShinyjs(script = "dtccsconversion.js", functions = c("convertDt")),
    tags$script(HTML("
      var openTab = function(tabName){
        $('a', $('.sidebar')).each(function() {
          if(this.getAttribute('data-value') == tabName) {
            this.click()
          };
        });
      }
    ")),
    tabItems(
      # ---- WELCOME ----
      tabItem(tabName = "welcome",
        fluidRow(
          box(title = "Welcome to the marker app", width = 12, status = "primary",
            p("This application takes a list of markers exported from Unifi or patRoon and allows their visualization and statistical analyses. It uses the", em("data.table"), "package for fast computing."),
            p(strong("Tables of markers"), "can be modified (e.g., filtered, normalized or substracted) and", strong("saved in the memory"), "for further processing in the app, or ", strong("exported as .csv files.")),
            p("If available, the app can be connected to the Unifi API to retrieve CCS values by conversion of the Drift Time values."),
            p(strong("Figures"), "can be saved as ", strong(".png files"), "directly with the plotly option in the legend, or exported as ", strong(".svg files"), "for further editing in a vector drawing software."),
            p("Results of ", strong("statistical analyses"), "(PCA, OPLS-DA) can be exported as ", strong(".RDS files"), "to import them later in R for further visualization or processing."),
            br(),
            a(valueBox("Start", "Load some data!", icon = icon("download"), color = "lightblue"),
              onclick = "openTab('inputrawdata')", href = "#")
          )
        )
      ),
      # ---- INPUT RAW DATA ----
      tabItem(tabName = "inputrawdata",
        fluidRow(
          box(title = "Upload marker table", width = 12, status = "primary", collapsible = TRUE,
            "Input marker table must be either:", br(),
            tags$ul(
              tags$li("a CSV file exported from UNIFI. It should contain:"),
              tags$ul(
                tags$li("as columns: names of samples, group ID of samples, and names (ID) of all markers"),
                tags$li("as lines: m/z, RetentionTime, DriftTime, Comment, and intensity values of each marker for each sample. CCS values can also be present if exported previously from the app.")
              ), br(),
              tags$p("Ideally, the groupID column should contain names of samples to group ", tags$i("replicates"), " of a given sample."), br(),
              tags$li("an RDS file exported from a featureGroups object (S4) created in R with the patRoon package. It should contain:"),
              tags$ul(
                tags$li("a ", tags$i("groups"), " slot containing intensity values of each marker for each sample"),
                tags$li("an ", tags$i("analysisInfo"), " slot containing sample names (\"analysis\") and group IDs (\"group\")"),
                tags$li("a ", tags$i("groupInfo"), " slot containing m/z (\"mzs\") and Retention time (\"rts\") values of all markers")
              ), br(),
              tags$li("a feature list exported from MZmine as a CSV file.")
            ),
            "Choose the type of marker table file you want to upload:", br(),
            selectInput("dataType", label = "Data type",
              choices = list("UNIFI CSV file" = 1, "MZmine CSV features list" = 2, "patRoon RDS file" = 3, "demo dataset" = 4), selected = 1),
            conditionalPanel("input.dataType == 1",
              fileInput("file0", "Choose CSV File", accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))),
            conditionalPanel("input.dataType == 2",
              fileInput("file1", "Choose CSV File", accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))),
            conditionalPanel("input.dataType == 3",
              fileInput("file2", "Choose featureGroups RDS File", accept = c("text/rds", "text/rds", ".rds")),
              fileInput("file3", "Choose formulas RDS File", accept = c("text/rds", "text/rds", ".rds")))
          ),
          box(title = "Information about imported marker table", width = 12, collapsible = TRUE,
            "Name:", textOutput("mtname", inline = TRUE), br(),
            "Number of markers:", textOutput("markernumber"),
            "Number of samples:", textOutput("samplenumber"),
            br(), infoBoxOutput("importationInfobox")
          )
        )
      ),
      # ---- EXPORT W4M ----
      tabItem(tabName = "exportW4M",
        fluidRow(
          box(width = 12, title = "Export marker table to tsv files", status = "primary",
            p("Export marker table to 3 .tsv files, ready to import in Workflow4metabolomics. The .zip archive will contain the following .tsv files:"),
            tags$ul(
              tags$li("datamatrix.tsv : intensities of all markers in each sample"),
              tags$li("samplemetadata.tsv : sample names, their group ID and sample type"),
              tags$li("variablemetadata.tsv  : markers metadata, i.e. m/z, Retention time, Drift time")
            ),
            downloadButton("downloadW4MDatamatrix", "Download as zip archive")
          )
        )
      ),
      # ---- UNIFI API CONNECT ----
      tabItem(tabName = "unificonnect",
        fluidRow(
          box(width = 12, title = "Connect to UNIFI API to retrieve MS spectra of markers", status = "primary",
            radioButtons("unifi_platform", label = strong("Platform"),
              choices = list("UNIFI (OAuth browser login)" = "unifi", "waters_connect (direct login)" = "waters_connect"),
              selected = "waters_connect", inline = TRUE),
            hr(),
            conditionalPanel("input.unifi_platform == 'unifi'",
              p("The UNIFI API must be installed. Create a client ID with:"),
              tags$ul(tags$li("Client ID : simplefolder"), tags$li("Response type : token"), tags$li("Scope : unifi"), tags$li("State : 1234"))
            ),
            p(strong("SSH tunnels (Linux only)")),
            actionButton("opensshtunnels", "Open SSH tunnels"),
            actionButton("closesshtunnels", "Close SSH tunnels"),
            htmlOutput("sshconnectionstatus", inline = TRUE),
            br(), br(),
            uiOutput("dynamic_serverurl"),
            uiOutput("dynamic_authorizationurl"),
            conditionalPanel("input.unifi_platform == 'waters_connect'",
              textInput("unifiuser", label = "Username", value = "administrator", placeholder = "administrator"),
              textInput("unifipwd", label = "Password", value = "administrator", placeholder = "administrator")
            ),
            conditionalPanel("input.unifi_platform == 'unifi'",
              verbatimTextOutput("tokencallback")
            ),
            actionButton("connectunified", "Connect", class = "btn-primary"),
            htmlOutput("authed", inline = TRUE),
            p(strong("Click on the following button to load folders available in Unifi")),
            p("Once the list of folders is displayed, select the folder containing the Analysis related to the marker table that was loaded in the Input raw data panel"),
            actionButton("loadfolders", "Load Folders"),
            jstreeOutput("jstreefolders"),
            htmlOutput("folders"),
            p(strong("Select the Analysis related to the loaded marker table in the following table")),
            p("Once selected, the app will verify that the Analysis and the marker table match (number of samples and sample names)"),
            dataTableOutput("analysis_datatable"),
            actionButton("analysis_resetSelection", "Reset selection"),
            br(), br(),
            htmlOutput("selAnalysisBef", inline = TRUE),
            verbatimTextOutput("selAnalysis"),
            htmlOutput("analysisCheck"),
            dataTableOutput("samples_list"),
            htmlOutput("selSampleBef"),
            htmlOutput("ccsAdded", inline = TRUE)
          )
        )
      ),
      # ---- PREPROCESS ----
      tabItem(tabName = "preprocess",
        fluidRow(
          box(width = 12, title = "Replicate filtration", status = "primary", collapsible = TRUE,
            p("For each GroupID (e.g. group of replicate injections of a sample), markers with missing intensity values (i.e. with at least one 0 value) are identified and all intensity values are replaced by a value chosen by the user (menu below). Markers with NULL values in all samples are removed."),
            p("Missing values can be replaced by 0 (NULL), by an equivalent to the limit of detection (Min value (LD)) or by a defined intensity threshold (Intensity threshold)"),
            selectInput("Missingvaluetype", label = "Missing value type",
              choices = list("NULL" = 1, "Min value (LD)" = 2, "Area threshold" = 3), selected = 1),
            conditionalPanel("input.Missingvaluetype==3",
              numericInput("missing_val_threshold", "Enter threshold value", 50)),
            p("Number of markers before filtration:", textOutput("markernumberbefore")),
            p("Number of markers after filtration:", textOutput("markernumberafter")), br(),
            p(strong("Download the filtered marker table as a CSV file compatible with reimportation in the app, or save it to the memory for further processing")),
            p("Once saved into the memory, the filtered marker table can be selected in the ", em("Available marker tables"), " panel"),
            downloadMtButton("filteredreplicates", "Download as csv file"),
            saveMtButton("Filtered markertable", "Save markertable in memory"),
            htmlOutput("Filtered markertable-savemt", inline = TRUE)
          ),
          box(width = 12, title = "Blank substraction", status = "primary", collapsible = TRUE,
            p("Blank substraction by removing all markers present in blank samples."),
            uiOutput("blankSamplesSelection"),
            p("Number of markers before substraction:", textOutput("markernumberbeforesub")),
            p("Number of markers after substraction:", textOutput("markernumberaftersub")), br(),
            downloadMtButton("substracted", "Download as csv file"),
            saveMtButton("Blank-substracted markertable", "Save markertable in memory"),
            htmlOutput("Blank-substracted markertable-savemt", inline = TRUE)
          ),
          box(width = 12, title = "Markertable modifications", status = "primary", collapsible = TRUE,
            h4("Sample selection"),
            uiOutput("sampleselection"),
            h4("Filtration by intensity"),
            p("Remove all markers with intensities lower than a specific intensity value"),
            numericInput("filtration_threshold", "Enter threshold value", 10000),
            p("Number of markers before filtration:", textOutput("markernumberbeforefiltration")),
            p("Number of markers after filtration:", textOutput("markernumberafterfiltration")), br(),
            downloadMtButton("modified", "Download as csv file"),
            saveMtButton("Modified markertable", "Save markertable in memory"),
            htmlOutput("Modified markertable-savemt", inline = TRUE)
          ),
          box(width = 12, status = "primary", title = "Normalization", collapsible = TRUE,
            p("Normalize intensities of markers between samples."),
            p("Two methods can be used:"),
            tags$ul(
              tags$li("normalization by dividing all intensities by the intensity of an internal standard in each sample"),
              tags$li("normalization by dividing all intensities by the total intensity (sum of intensities of all markers) of each sample")
            ),
            selectInput("normalizationmethod", label = "Normalization method",
              choices = list("Internal standard" = 1, "Total intensity" = 2), selected = 1),
            conditionalPanel("input.normalizationmethod==1",
              textInput("normalizationisid", label = "ID of internal standard", value = "e.g. 415.14532_8.640_6.38")),
            downloadMtButton("normalized", "Download as csv file"),
            saveMtButton("Normalized markertable", "Save markertable in memory"),
            htmlOutput("Normalized markertable-savemt", inline = TRUE)
          )
        )
      ),
      # ---- MARKER TABLES ----
      tabItem(tabName = "markertables",
        fluidRow(
          box(width = 3, title = "Marker tables available in memory", status = "primary",
            "Please select a marker table to be used in all following steps :",
            selectInput("availablemarkertables", label = "Available Marker Tables", choices = NULL),
            downloadRdsButton("availableMT", "Download selected table as RDS")
          ),
          box(width = 9, title = "Information about the selected marker table", status = "primary", collapsible = TRUE,
            "Name of imported raw marker table:", textOutput("mt_mtname", inline = TRUE), br(),
            "Process steps performed:", textOutput("mt_mtprocess", inline = TRUE), br(),
            "Number of markers:", textOutput("mt_markernumber"),
            "Number of samples:", textOutput("mt_samplenumber"),
            "Sample metadata (values can be edited in the table):",
            htmlOutput("groupIDCheckMessage", inline = TRUE), htmlOutput("groupIDCheckButton", inline = TRUE), DTOutput("mt_samplemetadata")
          ),
          box(width = 12, title = "Reorder samples", status = "primary", collapsible = TRUE, collapsed = TRUE,
            p("Drag and drop sample names to change their order, then click Apply."),
            uiOutput("sample_ranklist_ui"),
            actionButton("apply_sample_order", "Apply sample order", class = "btn-primary btn-sm"),
            actionButton("reset_sample_order", "Reset order", class = "btn-default btn-sm")
          ),
          box(width = 12, title = "Marker table",
            dataTableOutput("mt_datatable"),
            actionButton("mt_resetSelection", "Reset selection"),
            downloadMtButton("available", "Download as csv file compatible with reimportation")
          ),
          box(width = 12, title = "Selected marker(s) - Summary plot",
            p("Select rows in the table above"),
            jqui_resizable(plotlyOutput("mt_selectedMarkerPlot"))
          ),
          box(width = 12, title = "Selected marker - MS spectra",
            textOutput("mt_selectedMarkerMSPlot"),
            dataTableOutput("components_list"),
            plotlyOutput("mt_selectedMarkerMSPlotlyLow")
          )
        )
      ),
      # ---- RAW PLOT ----
      tabItem(tabName = "rawplot",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Raw Plot", status = "primary", collapsible = TRUE,
              selectInput("rawplottype", label = "Plot type", choices = list("2D" = 1, "3D" = 2), selected = 1),
              sliderInput("intensitythreshold", "Marker intensity threshold", min = 0, max = 10000, value = 0, step = 0.1, round = 0),
              numericInput("intensity_threshold_num", "Marker intensity threshold (manual value)", value = 0),
              sliderInput("bubblesize", "Sizes of markers", min = 0, max = 100, value = c(1, 50), step = 1, round = 0),
              conditionalPanel("input.rawplottype == 1",
                selectInput("xaxis", label = "X axis", choices = list("m/z", "RetentionTime", "DriftTime"), selected = "RetentionTime"),
                selectInput("yaxis", label = "Y axis", choices = list("m/z", "RetentionTime", "DriftTime"), selected = "m/z")
              ),
              checkboxGroupInput("Samples", "Select sample(s)", c("Samples"), selected = c("Samples")),
              hr()
            )
          ),
          column(width = 9,
            box(title = "Markers plot", width = 12, height = "100%", status = "primary",
              conditionalPanel("input.rawplottype == 1",
                jqui_resizable(plotlyOutput("rawPlotly", height = "100%")),
                downloadSvgButton("raw2Dplot", "Download plot as svg (vector format)")
              ),
              conditionalPanel("input.rawplottype == 2",
                jqui_resizable(plotlyOutput("rawPlotly3D", height = "100%"))
              )
            ),
            box(title = "Selected marker(s) table", width = 12, status = "primary",
              dataTableOutput("rawSelectedMarkerTable"),
              actionButton("raw_resetSelection", "Reset selection"),
              downloadCsvButton("rawSelMarkers", "Download table as csv file"),
              saveMtButton("Selected markers from raw plot", "Save markertable in memory"),
              htmlOutput("Selected markers from raw plot-savemt", inline = TRUE)
            ),
            box(title = "Selected marker(s)", width = 12,
              p("Select (click) a marker in the plot above"),
              jqui_resizable(plotlyOutput("rawSelectedMarkerPlot"))
            )
          )
        )
      ),
      # ---- KENDRICK PLOT ----
      tabItem(tabName = "kendrickplot",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Kendrick Plot", status = "primary", collapsible = TRUE,
              textInput("ratiogroup", label = "Formula used as Kendrick reference", value = "CH2"),
              p("Kendrick mass:", textOutput("kendrickmass", inline = TRUE)),
              sliderInput("kendrick_threshold", label = "Marker intensity threshold", min = 0, max = 10000, value = 0, step = 0.1, round = 0),
              numericInput("kendrick_threshold_num", "Marker intensity threshold (manual value)", value = 0),
              sliderInput("kendrick_bubblesize", "Sizes of markers", min = 0, max = 100, value = c(1, 50), step = 1, round = 0),
              checkboxGroupInput("kendrickSamples", "Select sample(s)", c("Samples"), selected = c("Samples")),
              hr()
            )
          ),
          column(width = 9,
            box(title = "Kendrick plot", width = 12, status = "primary",
              jqui_resizable(plotlyOutput("kendrickPlot", height = "100%")),
              downloadSvgButton("kendrickplot", "Download plot as svg (vector format)")
            ),
            box(title = "Selected marker(s) table", width = 12, status = "primary",
              dataTableOutput("kendrickSelectedMarkerTable"),
              actionButton("kendrick_resetSelection", "Reset selection"),
              downloadCsvButton("kendrickSelMarkers", "Download table as csv file"),
              saveMtButton("Selected markers from Kendrick plot", "Save markertable in memory"),
              htmlOutput("Selected markers from Kendrick plot-savemt", inline = TRUE)
            ),
            box(title = "Selected marker(s)", width = 12,
              p("Select (click) a marker in the plot above"),
              jqui_resizable(plotlyOutput("kendrickSelectedMarkerPlot"))
            )
          )
        )
      ),
      # ---- SUMMARY STATISTICS ----
      tabItem(tabName = "basicstats",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Summary statistics", status = "primary",
              checkboxGroupInput("basicStatsSamples", "Select sample(s)", c("Samples"), selected = c("Samples"))
            )
          ),
          column(width = 9,
            box(width = 12, title = "Number and total intensity of markers per sample", status = "primary", collapsible = TRUE,
              selectInput("summary_graphchoice", label = "Pick one choice",
                choices = list("Number of markers" = 1, "Total intensity of markers" = 2)),
              sliderInput("basic_intensitythreshold", "Marker intensity range", min = 0, max = 10000, value = c(0, 10000), step = 0.1, round = 0),
              conditionalPanel("input.summary_graphchoice == 1",
                dataTableOutput("markernumbersinsamples"), hr(),
                p("The number of markers displayed in the bar plot is the average number for the sample's replicates (defined by GroupID):"),
                jqui_resizable(plotlyOutput("MarkersbySample", height = 500)),
                downloadSvgButton("markersNbPlot", "Download plot as svg (vector format)")
              ),
              conditionalPanel("input.summary_graphchoice == 2",
                dataTableOutput("totalintensityinsamples"), hr(),
                p("The total intensity of markers displayed in the bar plot is the average number for the sample's replicates (defined by GroupID):"),
                jqui_resizable(plotlyOutput("totalIntensityBySample", height = 500)),
                downloadSvgButton("markersIntensityPlot", "Download plot as svg (vector format)")
              )
            ),
            box(width = 12, title = "Properties of markers", status = "primary", collapsible = TRUE,
              h4("Mean values"), tableOutput("average"),
              h4("Median values"), tableOutput("median")
            ),
            box(width = 12, title = "Properties of markers - Distribution", status = "primary", collapsible = TRUE,
              selectInput("distributionaxis", label = "Distribution type",
                choices = list("m/z" = 1, "Retention Time" = 2, "Drift Time" = 3, "Markers' Area" = 4), selected = 1),
              jqui_resizable(plotlyOutput("distribution", height = 500))
            )
          )
        )
      ),
      # ---- GROUP COMPARISON ----
      tabItem(tabName = "comparison",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Group Comparison",
              selectInput("Graphtype", label = "Comparison plot type",
                choices = list("Venn diagram" = 1, "Euler diagram" = 2, "Upset diagram" = 3), selected = 1),
              numericInput("comp_intensitythreshold", "Marker intensity threshold", min = 0, max = 50000, value = 0, step = 1),
              numericInput("Nbgroups", label = "Choose the number of groups to compare", 2, min = 2, max = 5, step = 1),
              conditionalPanel("input.Nbgroups==2", uiOutput("2compGroupList1"), uiOutput("2compGroupList2")),
              conditionalPanel("input.Nbgroups==3", uiOutput("3compGroupList1"), uiOutput("3compGroupList2"), uiOutput("3compGroupList3")),
              conditionalPanel("input.Nbgroups==4", uiOutput("4compGroupList1"), uiOutput("4compGroupList2"), uiOutput("4compGroupList3"), uiOutput("4compGroupList4")),
              conditionalPanel("input.Nbgroups==5", uiOutput("compGroupList1"), uiOutput("compGroupList2"), uiOutput("compGroupList3"), uiOutput("compGroupList4"), uiOutput("compGroupList5"))
            )
          ),
          column(width = 9,
            box(width = 12, title = "Comparison plot",
              jqui_resizable(plotOutput("comparisonplot", height = 500)),
              downloadButton("grpcomp_plot", "Download plot as svg (vector format)")
            )
          )
        )
      ),
      # ---- FOLD CHANGE ----
      tabItem(tabName = "foldchange",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Fold change analysis",
              p("Select two samples or groups of samples to compare the changes in markers intensities (e.g., before/after treatment)."),
              uiOutput("fcGroupList1"), uiOutput("fcGroupList2"),
              actionButton("fcCalculateBtn", "Calculate Fold Change", class = "btn-primary"),
              br(), br(),
              selectInput("fcpropplottype", label = "Type of plot for properties (density or histogram)",
                choices = list("density" = 1, "histogram" = 2), selected = 1)
            )
          ),
          column(width = 9,
            box(width = 12, title = "Fold change results",
              p("Number of markers present in at least one group:", textOutput("fcValuesNb", inline = TRUE)),
              p("Fold change value is the ratio of intensities between Group2 and Group1."),
              p("Markers are categorized as follows:"),
              tags$ul(
                tags$li("Consistent: fold change value < 2 and > 0.5"),
                tags$li("Eliminated: fold change value < 0.2"),
                tags$li("Decreased: fold change value < 0.5 and > 0.2"),
                tags$li("Increased: fold change value < 5 and > 2"),
                tags$li("Formed: fold change value >= 5")
              ),
              fluidRow(
                column(width = 6,
                  jqui_resizable(plotlyOutput("fcplot", height = 500)),
                  downloadSvgButton("fcPlot", "Download plot as svg (vector format)")
                ),
                column(width = 6,
                  dataTableOutput("fcresults"),
                  downloadCsvButton("fc_results_table", "Download table as csv file")
                )
              ),
              hr(),
              p("Properties of each category:"),
              dataTableOutput("fcresults2"),
              fluidRow(
                column(width = 6,
                  jqui_resizable(plotlyOutput("fcmzPlotly", height = 500)),
                  downloadSvgButton("fcmzPlot", "Download plot as svg (vector format)")
                ),
                column(width = 6,
                  jqui_resizable(plotlyOutput("fcrtPlotly", height = 500)),
                  downloadSvgButton("fcrtPlot", "Download plot as svg (vector format)")
                )
              )
            )
          )
        )
      ),
      # ---- CORRELATIONS ----
      tabItem(tabName = "correlations",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Statistics: correlations between markers", status = "primary",
              p("Find correlations between markers."),
              selectInput("pvalue", label = "Select p-value threshold:", choices = list(0.05, 0.01, 0.001, 0.0001), selected = 1),
              actionButton("corcalcbutton", "Calculate"),
              conditionalPanel("input.corcalcbutton >= 1", textOutput('cor_warning'))
            )
          ),
          column(width = 9,
            box(width = 12, status = "primary", title = "Marker 1 selection",
              p("Please select a marker (marker 1) in the table and click on the ", tags$i("Calculate"), " button in the left column."),
              dataTableOutput("cor_datatable"),
              actionButton("cor_resetSelection", "Reset selection")
            ),
            box(width = 12, status = "primary", title = "Markers correlated with marker 1",
              p("Please select a marker (marker 2) in the table."),
              withSpinner(dataTableOutput("cor_correlatedMarkerTable")),
              actionButton("cor2_resetSelection", "Reset selection"),
              saveMtButton("Correlated markers", "Save markertable in memory"),
              htmlOutput("Correlated markers-savemt", inline = TRUE)
            ),
            box(title = "Marker(s) 2 summary plot", width = 12, status = "primary",
              jqui_resizable(plotlyOutput("corSelectedMarkerPlot", height = "100%"))
            ),
            box(title = "Correlation plot between marker 1 and marker(s) 2", width = 12, status = "primary",
              jqui_resizable(plotlyOutput("corPlot", height = "100%"))
            )
          )
        )
      ),
      # ---- PCA ----
      tabItem(tabName = "pca",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Statistics: PCA", status = "primary", collapsible = TRUE,
              selectInput("xdim", label = "Dimension on X axis", choices = list(1, 2, 3, 4, 5, 6), selected = 1),
              selectInput("ydim", label = "Dimension on Y axis", choices = list(1, 2, 3, 4, 5, 6), selected = 2),
              selectInput("scale", label = "Scaling data", choices = list("Yes" = TRUE, "No" = FALSE), selected = 1),
              actionButton("selectall", label = "Select/Deselect all"),
              checkboxGroupInput("pcaSamples", "Select sample(s)", c("Samples"), selected = c("Samples")),
              actionButton("pcacalcbutton", "Calculate and plot"),
              htmlOutput("pcasaverds")
            )
          ),
          column(width = 9,
            box(title = "Principal Component Analysis - Samples plot", width = 12, status = "primary",
              withSpinner(jqui_resizable(plotlyOutput("pcaIndPlotly", height = "100%"))),
              downloadSvgButton("pcaIndPlot", "Download plot as svg (vector format)")
            ),
            box(title = "Scree plot", width = 12, status = "primary",
              withSpinner(jqui_resizable(plotlyOutput("screePlotly", height = "100%"))),
              downloadSvgButton("pcaScreePlot", "Download plot as svg (vector format)")
            ),
            box(title = "PCA - Markers plot", width = 12, status = "primary",
              selectInput("pcamarkerplottype", label = "Type of marker",
                choices = list("point" = 1, "proportional to max intensity" = 2), selected = 1),
              textOutput("pcatype"),
              withSpinner(jqui_resizable(plotlyOutput("pcaVarPlotly", height = "100%"))),
              downloadSvgButton("pcaVarPlot", "Download plot as svg (vector format)")
            ),
            box(title = "Selected marker(s) table", width = 12, status = "primary",
              dataTableOutput("pcaSelectedMarkerTable"),
              actionButton("pca_resetSelection", "Reset selection"),
              downloadCsvButton("pcaSelMarkers", "Download table as csv file"),
              saveMtButton("Selected markers from PCA", "Save markertable in memory"),
              htmlOutput("Selected markers from PCA-savemt", inline = TRUE)
            ),
            box(title = "Selected marker summary plot", width = 12, status = "primary",
              jqui_resizable(plotlyOutput("pcaSelectedMarkerPlot")),
              downloadSvgButton("pcaSelectedMarkerPlot", "Download plot as svg (vector format)")
            )
          )
        )
      ),
      # ---- 3D PCA ----
      tabItem(tabName = "3dpca",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Statistics: 3D PCA", status = "primary", collapsible = TRUE,
              selectInput("xdim3d", label = "Dimension on X axis", choices = list(1, 2, 3, 4, 5, 6), selected = 1),
              selectInput("ydim3d", label = "Dimension on Y axis", choices = list(1, 2, 3, 4, 5, 6), selected = 2),
              selectInput("zdim3d", label = "Dimension on Z axis", choices = list(1, 2, 3, 4, 5, 6), selected = 3),
              selectInput("scale3d", label = "Scaling data", choices = list("Yes" = TRUE, "No" = FALSE), selected = 1),
              sliderInput("pca3dmarkersize", "Points size", min = 0, max = 12, value = 5, step = 1),
              actionButton("selectall3d", label = "Select/Deselect all"),
              checkboxGroupInput("pca3dSamples", "Select sample(s)", c("Samples"), selected = c("Samples")),
              actionButton("pca3dcalcbutton", "Calculate and plot"),
              htmlOutput("pca3dsaverds")
            )
          ),
          column(width = 9,
            box(title = "3D Principal Component Analysis - Samples plot", width = 12, status = "primary",
              withSpinner(jqui_resizable(plotlyOutput("pca3dIndPlotly", height = "100%"))),
              downloadSvgButton("pca3dIndPlot", "Download plot as svg (vector format)")
            )
          )
        )
      ),
      # ---- OPLS-DA ----
      tabItem(tabName = "opls",
        fluidRow(
          box(width = 12, title = "Statistics: OPLS-DA", status = "primary", collapsible = TRUE,
            radioButtons("oplsRadioGroups", label = h4("Choose between option 1 and 2"),
              choices = list("1. Select two groups among available group IDs" = 1, "2. Make two groups from the list of samples" = 2), selected = 1),
            hr(),
            conditionalPanel("input.oplsRadioGroups == 1",
              tags$b("Select two groups:"), br(), br(),
              uiOutput("oplsGroup1"), uiOutput("oplsGroup2")
            ),
            conditionalPanel("input.oplsRadioGroups == 2",
              tags$b("Make two groups from the list of samples (be careful not to include some samples in both groups):"), br(), br(),
              uiOutput("oplsGroupList1")
            ),
            actionButton("oplscalcbutton", "Calculate and plot"),
            htmlOutput("oplssaverds")
          ),
          box(title = "Orthogonal Partial Least Square - Discriminant Analysis - Score plot", width = 12, status = "primary",
            withSpinner(jqui_resizable(plotlyOutput("oplsScorePlotly", height = "100%"))),
            downloadSvgButton("oplsScorePlot", "Download plot as svg (vector format)")
          ),
          box(title = "Orthogonal Partial Least Square - Discriminant Analysis - S-plot", width = 12, status = "primary",
            selectInput("oplsmarkerplottype", label = "Type of marker",
              choices = list("point" = 1, "proportional to max intensity" = 2), selected = 1),
            withSpinner(jqui_resizable(plotlyOutput("oplsSPlotly", height = "100%"))),
            downloadSvgButton("oplsSPlot", "Download plot as svg (vector format)")
          ),
          box(title = "Selected marker(s) table", width = 12, status = "primary",
            dataTableOutput("oplsSelectedMarkerTable"),
            actionButton("opls_resetSelection", "Reset selection"),
            downloadCsvButton("oplsSelMarkers", "Download table as csv file"),
            saveMtButton("Selected markers from OPLS-DA", "Save markertable in memory"),
            htmlOutput("Selected markers from OPLS-DA-savemt", inline = TRUE)
          ),
          box(title = "Selected marker summary plot", width = 12, status = "primary",
            jqui_resizable(plotlyOutput("oplsSelectedMarkerPlot")),
            downloadSvgButton("oplsSelectedMarkerPlot", "Download plot as svg (vector format)")
          )
        )
      ),
      # ---- KENDRICK ANALYSIS ----
      tabItem(tabName = "kendrickanalysis",
        fluidRow(
          column(width = 3,
            box(width = 12, collapsible = TRUE, title = "Kendrick analysis between two samples", status = "primary",
              p("This option finds markers with similar Kendrick Mass Defect (KMD) values and separated by a chosen mass (selected atom or group) in two different samples. This can be useful to find couples of precursors/products for a reaction (e.g., hydroxylation, chlorination...)"),
              textInput("ka_ratiogroup", label = "Formula used as Kendrick reference", value = "CH2"),
              selectInput("ka_mode", label = "Mode", choices = list("addition" = 1, "removal" = 2), selected = 1),
              p("Kendrick mass:", textOutput("ka_kendrickmass", inline = TRUE)),
              uiOutput("ka_sample1"), uiOutput("ka_sample2"),
              sliderInput("ka_diffthreshold", "Difference threshold (%)", min = 0, max = 100, value = 20, step = 5, round = 0),
              actionButton("ka_calcbutton", "Calculate")
            )
          ),
          column(width = 9,
            box(width = 12, collapsible = TRUE, status = "primary", title = "Kendrick analysis results: markers",
              dataTableOutput("ka_datatable"),
              actionButton("ka_resetSelection", "Reset selection"),
              downloadCsvButton("ka_markers", "Download table as csv file")
            ),
            box(width = 12, collapsible = TRUE, status = "primary", title = "Kendrick analysis plot",
              withSpinner(jqui_resizable(plotlyOutput("ka_kendrickPlot", height = "100%"))),
              downloadSvgButton("ka_kendrickplot", "Download plot as svg (vector format)")
            )
          )
        )
      ),
      # ---- COMPARE MARKER TABLES ----
      tabItem(tabName = "comparemt",
        fluidRow(
          column(width = 12,
            box(width = 12, collapsible = TRUE, status = "primary", title = "Find common markers between two marker tables",
              p("This option is to search for markers from a", em("source"), "table in a ", em("destination"), "table."),
              p("All markers from the ", em("source"), "table will be searched in the", em("destination"), "table, using defined tolerances for rt, m/z and dt parameters."),
              p("Each of the source and destination tables can be either selected from tables available in the app memory or from a CSV file exported from Unifi."),
              hr(),
              h4("Source table"),
              radioButtons("cmt_source_type", label = "Choose between a table available in the app memory or from a CSV file",
                choices = list("Table in app memory" = 1, "Import table from CSV file" = 2), selected = 1),
              strong("Please select source table:"), br(), br(),
              conditionalPanel("input.cmt_source_type == 1", uiOutput("cmt_source_table_choice")),
              conditionalPanel("input.cmt_source_type == 2",
                fileInput("cmt_fi_source_table", "Choose CSV File", accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))),
              "Name of marker table:", textOutput("cmt_source_name", inline = TRUE),
              " ; Number of markers:", textOutput("cmt_source_markernumber", inline = TRUE),
              " ; CCS values present in table:", textOutput("cmt_source_ccspresence", inline = TRUE),
              hr(),
              h4("Destination table"),
              radioButtons("cmt_destination_type", label = "Choose between a table available in the app memory or from a CSV file",
                choices = list("Table in app memory" = 1, "Import table from CSV file" = 2), selected = 1),
              strong("Please select destination table:"), br(), br(),
              conditionalPanel("input.cmt_destination_type == 1", uiOutput("cmt_destination_table_choice")),
              conditionalPanel("input.cmt_destination_type == 2",
                fileInput("cmt_fi_destination_table", "Choose CSV File", accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))),
              "Name of marker table:", textOutput("cmt_destination_name", inline = TRUE),
              " ; Number of markers:", textOutput("cmt_destination_markernumber", inline = TRUE),
              " ; CCS values present in table:", textOutput("cmt_destination_ccspresence", inline = TRUE),
              hr(),
              uiOutput("cmt_dt_or_ccs")
            )
          )
        ),
        fluidRow(
          column(width = 4, box(width = 12,
            sliderInput("cmt_rt_tolerance", "RT tolerance", min = 0, max = 10, value = 0.5, step = 0.1, round = 0))),
          column(width = 4, box(width = 12,
            sliderInput("cmt_mz_tolerance", "m/z tolerance", min = 0, max = 0.1, value = 0.02, step = 0.005, round = 0))),
          column(width = 4, box(width = 12,
            uiOutput("cmt_dt_or_ccs_slider"),
            tags$style(type = "text/css", "#cmt_dt_tolerance-label {color : red;}")))
        ),
        fluidRow(
          column(width = 12,
            box(width = 12, actionButton("cmt_searchbutton", "Search markers from source in destination table")),
            box(title = "Markers from source table found in destination table", width = 12,
              withSpinner(dataTableOutput("cmt_found_markers")),
              downloadCsvButton("cmt_common_markers", "Download table as csv file"))
          )
        )
      ),
      # ---- DEGRADATION PRODUCTS ----
      tabItem(tabName = "degradation",
        fluidRow(
          column(width = 3,
            box(width = 12, title = "Degradation Product Search", status = "primary", collapsible = TRUE,
              h4("\U0001F4CA Comparison Mode"),
              radioButtons("deg_comparison_mode", label = NULL,
                choices = list("Intra-table (Sample vs Sample)" = 1, "Inter-table (Specific Samples)" = 2, "Table vs Table (All samples average)" = 3), selected = 1),
              hr(),
              conditionalPanel("input.deg_comparison_mode == 1",
                h4("1. Select Table & Samples"),
                radioButtons("deg_mode1_table_type", label = "Table source:",
                  choices = list("From memory" = 1, "Import CSV" = 2), selected = 1, inline = TRUE),
                conditionalPanel("input.deg_mode1_table_type == 1", uiOutput("deg_mode1_table_choice")),
                conditionalPanel("input.deg_mode1_table_type == 2",
                  fileInput("deg_mode1_file", NULL, accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))),
                uiOutput("deg_mode1_sample1_choice"), uiOutput("deg_mode1_sample2_choice"),
                div(style = "margin-top: 10px;", uiOutput("deg_mode1_info"))
              ),
              conditionalPanel("input.deg_comparison_mode == 2",
                h4("1. Select Tables & Samples"),
                strong("Reference Table:"),
                radioButtons("deg_mode2_table1_type", label = NULL,
                  choices = list("From memory" = 1, "Import CSV" = 2), selected = 1, inline = TRUE),
                conditionalPanel("input.deg_mode2_table1_type == 1", uiOutput("deg_mode2_table1_choice")),
                conditionalPanel("input.deg_mode2_table1_type == 2",
                  fileInput("deg_mode2_file1", NULL, accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))),
                uiOutput("deg_mode2_sample1_choice"),
                hr(),
                strong("Comparison Table:"),
                radioButtons("deg_mode2_table2_type", label = NULL,
                  choices = list("From memory" = 1, "Import CSV" = 2), selected = 1, inline = TRUE),
                conditionalPanel("input.deg_mode2_table2_type == 1", uiOutput("deg_mode2_table2_choice")),
                conditionalPanel("input.deg_mode2_table2_type == 2",
                  fileInput("deg_mode2_file2", NULL, accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))),
                uiOutput("deg_mode2_sample2_choice"),
                div(style = "margin-top: 10px;", uiOutput("deg_mode2_info"))
              ),
              conditionalPanel("input.deg_comparison_mode == 3",
                h4("1. Select Tables"),
                strong("Reference Table (Parent Compounds):"),
                p("All samples will be averaged.", style = "font-size: 0.85em; color: gray; font-style: italic;"),
                radioButtons("deg_source_type", label = NULL,
                  choices = list("From memory" = 1, "Import CSV" = 2), selected = 1, inline = TRUE),
                conditionalPanel("input.deg_source_type == 1", uiOutput("deg_source_table_choice")),
                conditionalPanel("input.deg_source_type == 2",
                  fileInput("deg_fi_source_table", NULL, accept = c("text/csv", ".csv"))),
                textOutput("deg_source_info"),
                hr(),
                strong("Comparison Table (Search Space):"),
                p("All samples will be averaged.", style = "font-size: 0.85em; color: gray; font-style: italic;"),
                radioButtons("deg_destination_type", label = NULL,
                  choices = list("From memory" = 1, "Import CSV" = 2), selected = 1, inline = TRUE),
                conditionalPanel("input.deg_destination_type == 1", uiOutput("deg_destination_table_choice")),
                conditionalPanel("input.deg_destination_type == 2",
                  fileInput("deg_fi_destination_table", NULL, accept = c("text/csv", ".csv"))),
                textOutput("deg_destination_info")
              ),
              hr(),
              h4("2. Search Parameters"),
              numericInput("deg_mass_tolerance", "Mass tolerance (ppm):", value = 10, min = 1, max = 100, step = 1),
              checkboxInput("deg_use_rt_filter", "Enable RT filter (optional)", value = FALSE),
              conditionalPanel("input.deg_use_rt_filter == true",
                sliderInput("deg_rt_tolerance", "RT tolerance (\u00b1 minutes):", min = 0.1, max = 10, value = 2, step = 0.1),
                p("\u26A1 RT filter is optimized but may slow down search", style = "font-size: 0.85em; color: orange; font-style: italic;")
              ),
              hr(),
              h4("3. Filter by Reaction"),
              selectInput("deg_family_filter", "Reaction family:",
                choices = c("All families", "Dealkyl group", "Oxygen addition", "Reaction of carboxylic acid",
                  "Reaction of amine", "Reaction of nitro/nitroso group", "Reaction of halides",
                  "Reaction of sulfur", "Other reactions"), selected = "All families"),
              conditionalPanel("input.deg_family_filter != 'All families'", uiOutput("deg_transformation_filter")),
              hr(),
              h4("4. Suspect Screening (Optional)"),
              checkboxInput("deg_use_suspect_screening", "Enable suspect screening", value = FALSE),
              conditionalPanel("input.deg_use_suspect_screening == true",
                radioButtons("deg_suspect_mode", "Input method:",
                  choices = list("Manual entry (comma/space separated)" = 1, "Upload CSV file (one mass per line)" = 2), selected = 1),
                conditionalPanel("input.deg_suspect_mode == 1",
                  textAreaInput("deg_suspect_mass_manual", "Enter suspect masses:", placeholder = "e.g., 450.2345, 523.1234, 678.9876", rows = 3)),
                conditionalPanel("input.deg_suspect_mode == 2",
                  fileInput("deg_suspect_mass_file", "Upload CSV with suspect masses:", accept = c("text/csv", ".csv"))),
                p("\U0001F4A1 Only markers matching these masses will be searched", style = "font-size: 0.85em; color: #0073e6; font-style: italic;")
              ),
              hr(),
              actionButton("deg_search", "Search Degradation Products",
                icon = icon("search"), class = "btn-primary btn-lg", style = "width: 100%;")
            )
          ),
          column(width = 9,
            fluidRow(
              valueBoxOutput("deg_total_matches", width = 4),
              valueBoxOutput("deg_top_family", width = 4),
              valueBoxOutput("deg_avg_error", width = 4)
            ),
            box(width = 12, title = "Degradation Products Found", status = "primary", collapsible = TRUE,
              withSpinner(dataTableOutput("deg_results_table")),
              downloadCsvButton("deg_results", "Download results as CSV")
            ),
            conditionalPanel("input.deg_family_filter == 'All families'",
              box(width = 12, title = "Distribution by Reaction Family", status = "info", collapsible = TRUE,
                plotlyOutput("deg_radar_plot", height = "450px"))
            ),
            box(width = 12, title = "Top Transformations by Count", status = "info", collapsible = TRUE,
              plotlyOutput("deg_bar_transformations", height = "400px"), br(),
              downloadCsvButton("deg_bar_chart", "Download Top Transformations as CSV")
            ),
            box(width = 12, title = "m/z vs RT: Before \u2192 After Transformation", status = "info", collapsible = TRUE,
              plotlyOutput("deg_scatter_plot", height = "500px"))
          )
        )
      )
    ) # end tabItems
  ) # end dashboardBody
) # end dashboardPage


# ============================================================================
# SERVER
# ============================================================================
server <- function(input, output, session) {

  # --------------------------------------------------------------------------
  # DATA IMPORT
  # --------------------------------------------------------------------------
  mt_list <- reactiveValues()

  mt_dataTable <- reactive({
    req(input$availablemarkertables)
    selected_datatable <- input$availablemarkertables
    dt <- mt_list[[selected_datatable]]
    return(dt)
  })

  mt_samplelist <- reactive({
    req(mt_dataTable())
    names(mt_dataTable()[[1]])
  })

  mt_samplemetadata <- reactiveValues()

  observe({
    req(mt_dataTable())
    mt_samplemetadata$samplemetadata <- mt_dataTable()[[3]]
  })

  observe({
    if (input$dataType == 1) {
      inFile <- input$file0
      if (is.null(inFile)) return(NULL)
      datafile <- fread(inFile$datapath)
      mt_list[["Raw marker table"]] <- markertable_prep(datafile, inFile$name)
    }
    if (input$dataType == 2) {
      inFile <- input$file1
      if (is.null(inFile)) return(NULL)
      datafile <- fread(inFile$datapath)
      mt_list[["Raw marker table"]] <- markertable_prep_mzmine(datafile, inFile$name)
    }
    if (input$dataType == 3) {
      inFile <- input$file2
      if (is.null(inFile)) return(NULL)
      rdsfile <- readRDS(inFile$datapath)
      mt_list[["Raw marker table"]] <- markertable_prep_rds(rdsfile, inFile$name)
    }
    if (input$dataType == 4) {
      datafile <- fread(system.file("extdata", "markertablePFA.csv", package = "msmarkr"))
      mt_list[["Raw marker table"]] <- markertable_prep(datafile, "markertablePFA.csv (demo)")
    }
  })

  observe({
    updateSelectInput(session, "availablemarkertables", choices = names(reactiveValuesToList(mt_list)))
  })

  output$mtname <- renderText({ req(mt_dataTable()); mt_dataTable()[[4]]$rawmtname })
  output$markernumber <- renderText({ req(mt_dataTable()); mt_dataTable()[[1]][, .N] })
  output$samplenumber <- renderText({ req(mt_dataTable()); ncol(mt_dataTable()[[1]]) })
  output$importationInfobox <- renderInfoBox({
    req(mt_dataTable())
    infoBox("Data loaded", paste(mt_dataTable()[[1]][, .N], "markers,", ncol(mt_dataTable()[[1]]), "samples"), icon = icon("check"), color = "green")
  })

  # --------------------------------------------------------------------------
  # W4M EXPORT
  # --------------------------------------------------------------------------
  output$downloadW4MDatamatrix <- downloadHandler(
    filename = function() { paste("W4M_", mt_dataTable()[[4]]$rawmtname, ".zip", sep = "") },
    content = function(file) {
      showModal(modalDialog("Preparing the download, please wait...", footer = NULL, easyClose = TRUE))
      on.exit(removeModal())
      tmpdir <- tempdir()
      datamatrix <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
      variablemetadata <- mt_dataTable()[[2]]
      samplemetadata <- mt_dataTable()[[3]]
      write.table(datamatrix, file.path(tmpdir, "datamatrix.tsv"), sep = "\t", row.names = FALSE)
      write.table(variablemetadata, file.path(tmpdir, "variablemetadata.tsv"), sep = "\t", row.names = FALSE)
      write.table(samplemetadata, file.path(tmpdir, "samplemetadata.tsv"), sep = "\t", row.names = FALSE)
      zip(file, files = c(file.path(tmpdir, "datamatrix.tsv"), file.path(tmpdir, "variablemetadata.tsv"), file.path(tmpdir, "samplemetadata.tsv")))
    }
  )

  # --------------------------------------------------------------------------
  # UNIFI API
  # --------------------------------------------------------------------------
  rv <- reactiveValues()

  observeEvent(input$opensshtunnels, {
    SysName <- Sys.info()["sysname"]
    if (SysName == "Linux") {
      system("nohup sh unifi-ssh.sh", intern = FALSE, wait = TRUE, ignore.stdout = FALSE, ignore.stderr = FALSE)
      exitcode <- system("echo $?", intern = FALSE, wait = FALSE)
      if (exitcode == 0) {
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
    SysName <- Sys.info()["sysname"]
    if (SysName == "Linux") {
      system("nohup sh close-ssh-tunnels.sh", intern = FALSE, wait = TRUE, ignore.stdout = FALSE, ignore.stderr = FALSE)
      exitcode <- system("echo $?", intern = FALSE, wait = FALSE)
      if (exitcode == 0) {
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

  output$dynamic_serverurl <- renderUI({
    if (isTRUE(input$unifi_platform == "unifi")) {
      textInput("serverurl", label = "Server URL",
                value = "localhost:50034/unifi/v1",
                placeholder = "localhost:50034/unifi/v1")
    } else {
      textInput("serverurl", label = "Server URL",
                value = "localhost:50034/unifi/v1",
                placeholder = "localhost:50034/unifi/v1")
    }
  })

  output$dynamic_authorizationurl <- renderUI({
    if (isTRUE(input$unifi_platform == "unifi")) {
      textInput("authorizationurl", label = "Authorization URL",
                value = "http://localhost:50333/identity/connect/authorize",
                placeholder = "http://localhost:50333/identity/connect/authorize")
    } else {
      textInput("authorizationurl", label = "Identity URL",
                value = "http://localhost:50333",
                placeholder = "http://localhost:50333")
    }
  })

  observeEvent(input$connectunified, {
    if (isTRUE(input$unifi_platform == "unifi")) {
      js$getToken(input$authorizationurl)
    } else {
      spsComps::shinyCatch({
        rv$con <- arcMS::create_connection_params(
          apihosturl = input$serverurl,
          identityurl = input$authorizationurl,
          username = input$unifiuser,
          password = input$unifipwd
        )
      }, prefix = "", blocking_level = "error")
    }
  })

  observeEvent(input$tokenCallback, {
    output$tokencallback <- renderText(input$tokenCallback)
    output$authed <- renderUI({
      tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> Connected'), style = "color: green")
    })
  }, ignoreNULL = TRUE)

  observeEvent(rv$con, {
    if (!is.null(rv$con)) {
      output$connectionInfobox <- shinydashboard::renderInfoBox({
        shinydashboard::infoBox("Connected to the UNIFI API",
          tags$span(p("Navigate in the folders and data in the", style = "display: inline"),
            actionLink("switch_tab", "Navigate tab", style = "color: white; text-decoration: underline; display: inline")),
          icon = icon("thumbs-up", lib = "glyphicon"), color = "green", fill = TRUE
        )
      })
    }
  })

  observeEvent(input$loadfolders, {
    if (is.null(rv$con)) {
      js$loadFolders("foldersDiv")
    } else {
      rv$folders <- arcMS::folders_search(rv$con)
      nodes <- makeNodes(rv$folders$path)
      output$jstreefolders <- jsTreeR::renderJstree(suppressMessages(jsTreeR::jstree(nodes, theme = "proton")))
    }
  })

  observe({
    rv$sel <- input[["jstreefolders_selected"]]
  })

  output$folders <- renderUI({
    tags$span(HTML('<div id="foldersDiv"></div>'))
  })

  analysisList <- eventReactive({
    input$folders_sel_datatable
    input$jstreefolders_selected
    1
  }, {
    if (length(input$jstreefolders_selected) != 0) {
      df <- rv$folders
      selfolder <- input$jstreefolders_selected[[1]]$text
      folderid <- df[df$name %in% selfolder, ]
      folderid <- folderid[, c("id")]
      rv$analysislist <- arcMS::analysis_search(folderid, rv$con)
      analysisList <- data.table::as.data.table(rv$analysislist)
      return(analysisList)
    } else {
      analyses <- jsonlite::fromJSON(input$folders_sel_datatable)
      analysisList <- as.data.table(analyses)
      setnames(analysisList, new = c("Id", "UnifiId", "Item Type", "Item Name", "Description", "JSON"))
      return(analysisList)
    }
  })

  analysisDt <- reactive({
    req(analysisList())
    analysisDt1 <- analysisList()
    cols <- names(analysisDt1)
    id_col <- cols[tolower(cols) == "id"][1]
    name_col <- cols[tolower(gsub(" ", "", cols)) == "itemname" | tolower(cols) == "name"][1]
    desc_col <- cols[tolower(cols) == "description"][1]
    analysisDt <- analysisDt1[, c(id_col, name_col, desc_col), with = FALSE]
    setnames(analysisDt, c("id", "name", "description"))
    return(analysisDt)
  })

  output$analysis_datatable <- renderDT(analysisDt(), selection = "single")

  selAnalysis <- reactive({
    req(input$analysis_datatable_rows_selected)
    s <- input$analysis_datatable_rows_selected
    aList <- analysisList()
    if (length(s)) {
      sel <- aList[s, ]
    }
    return(sel)
  })

  checkAnalysisResult <- reactiveValues()
  samplesList <- reactiveValues()

  observeEvent(selAnalysis(), {
    output$selAnalysisBef <- renderUI({ p("Selected Analysis:") })
    sel <- selAnalysis()
    output$selAnalysis <- renderText({
      req(input$analysis_datatable_rows_selected)
      unlist(sel[, c("name")])
    })

    if (is.null(rv$con)) {
      analysisId <- jsonlite::toJSON(unlist(sel[, c("UnifiId")]))
      js$loadSamples(analysisId)
    } else {
      analysisId <- unlist(sel[, c("id")])
      rv$samples_list <- arcMS::get_samples_list(analysisId, rv$con)
    }

    observeEvent({
      input$samples_datatable
      rv$samples_list
      1
    }, {
      if (!is.null(mt_dataTable())) {
        if (!is.null(input$samples_datatable)) {
          samples <- jsonlite::fromJSON(input$samples_datatable)
          samplesList$list <- as.data.table(samples)
          setnames(samplesList$list, new = c("Item ID In Folder", "ID", "Type", "Sample Type", "Name", "Description", "Well Position", "Acquisition Run Time", "Injection Volume", "Replicate Number", "JSON"))
          checkAnalysisResult$result <- checkAnalysis(samplesList$list, mt_samplemetadata$samplemetadata)
        } else {
          samples <- rv$samples_list
          samplesList$list <- as.data.table(samples)
          cols <- names(samplesList$list)
          samplename_col <- cols[tolower(cols) == "samplename"][1]
          if (!is.na(samplename_col) && samplename_col != "sampleName") {
            setnames(samplesList$list, samplename_col, "sampleName")
          }
          checkAnalysisResult$result <- checkAnalysis(samplesList$list, mt_samplemetadata$samplemetadata)
        }
        slist <- samplesList$list
        res <- jsonlite::fromJSON(paste0("[", paste(unlist(slist$JSON), collapse = ","), "]"), flatten = TRUE)
        setDT(res)
        samplesList$details <- res
      }
    })
  }, ignoreNULL = TRUE)

  observe({
    output$analysisCheck <- renderUI({
      req(checkAnalysisResult$result)
      if (checkAnalysisResult$result == TRUE) {
        tagList(
          tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> The selected Analysis matches the loaded marker table'), style = "color: green"),
          p(strong("Drift time conversion to CCS values : Please select a sample in the following table and then click on the Convert button"))
        )
      } else {
        tags$span(HTML('<i class="fa fa-exclamation" style = "color:red;"></i> The selected Analysis does not match the loaded marker table. You should select the correct Analysis or try exporting the markertable again from the Analysis in Unifi.'), style = "color: red")
      }
    })
  })

  proxySelAn <- dataTableProxy("analysis_datatable")
  observeEvent(input$analysis_resetSelection, { proxySelAn %>% selectRows("") })

  observe({
    req(checkAnalysisResult$result)
    if (checkAnalysisResult$result == TRUE) {
      output$samples_list <- renderDT(samplesList$list, options = list(scrollX = TRUE), filter = "top", selection = "single")

      selSample <- reactive({
        req(input$samples_list_rows_selected)
        s <- input$samples_list_rows_selected
        slist <- samplesList$list
        if (length(s)) { sel <- slist[s, ] }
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
          unlist(sel[, c("ID")])
        })
        samplesList$sampleId <- jsonlite::toJSON(unlist(sel[, c("ID")]))
      })

      observeEvent(input$dtconvert, {
        req(mt_dataTable()[[2]])
        rtlist <- jsonlite::toJSON(unlist(mt_dataTable()[[2]][, RetentionTime]))
        dtlist <- jsonlite::toJSON(unlist(mt_dataTable()[[2]][, DriftTime]))
        mzlist <- jsonlite::toJSON(unlist(mt_dataTable()[[2]][, mz]))
        js$convertDt(samplesList$sampleId, rtlist, dtlist, mzlist)
      })

      observeEvent(input$ccsvalues_array, {
        ccsvalues <- jsonlite::fromJSON(input$ccsvalues_array)
        ccsvalues <- as.data.table(ccsvalues)
        ccsvalues <- round(ccsvalues, 2)
        mt_dataTable()[[2]][, ccs := ccsvalues]
        output$ccsAdded <- renderUI({
          if ("ccs" %in% names(mt_dataTable()[[2]])) {
            tags$span(HTML('<i class="fa fa-check" style = "color:green;"></i> CCS values added to the imported marker table'), style = "color: green")
          } else {
            tags$span(HTML('<i class="fa fa-exclamation" style = "color:red;"></i> CCS values were not added to the imported marker table.'), style = "color: red")
          }
        })
      })
    }
  })

  # --------------------------------------------------------------------------
  # MS SPECTRA (UNIFI)
  # --------------------------------------------------------------------------
  marker_spectra <- reactive({
    shiny::validate(
      shiny::need(input$folders_sel_datatable != "", "Please connect to Unifi and select a folder") %then%
        shiny::need(input$folders_datatable_rows_selected != "", "Please select the Analysis from Unifi corresponding to the marker table") %then%
        if (checkAnalysisResult$result == TRUE) {
          shiny::need(length(input$mt_datatable_rows_selected) != 0, "Please select a row (marker) in the marker table above") %then%
            shiny::need(length(input$mt_datatable_rows_selected) < 2, "Please select only one row (marker) in the marker table above")
        } else {
          shiny::need(TRUE == FALSE, "The selected Analysis from Unifi does not match the marker table")
        }
    )
    return(input$mt_datatable_rows_selected)
  })

  componentsList <- reactiveValues()

  observeEvent(input$components_datatable, {
    components <- jsonlite::fromJSON(input$components_datatable)
    componentsList$list <- as.data.table(components)
    setnames(componentsList$list, new = c("Name", "ID", "Label", "Comment", "Status", "Conc./Response", "Detector counts", "JSON"))
    slist <- componentsList$list
    res <- jsonlite::fromJSON(paste0("[", paste(unlist(slist$JSON), collapse = ","), "]"), flatten = TRUE)
    setDT(res)
    componentsList$details <- res
  })

  componentsDetails <- reactive({
    req(componentsList$details)
    componentsDetails1 <- componentsList$details
    componentsDetailsCols <- c("id", "name", "comment", "label", "monoisotopicMolarMass", "charge", "formula",
      "componentStatus", "quantitativ.response", "chromatographic.retentionTime",
      "ms.massToChargeRatio", "ms.detectorCounts", "ms.massPeakResolution", "ms.msResponse",
      "ims.driftTime", "ims.collisionCrossSection")
    componentsDetails2 <- componentsDetails1[, ..componentsDetailsCols]
    return(componentsDetails2)
  })

  output$components_list <- renderDT(componentsDetails(), options = list(scrollX = TRUE), filter = "top", selection = "single")

  selComponent <- reactive({
    req(input$components_list_rows_selected)
    s <- input$components_list_rows_selected
    cList <- componentsDetails()
    if (length(s)) { sel <- cList[s, ] }
    return(sel)
  })

  observeEvent(selComponent(), {
    sel <- selComponent()
    component <- jsonlite::toJSON(unlist(sel))
    componentId <- jsonlite::toJSON(unlist(sel[, c("id")]))
    js$loadSpectra("d73b9128-9284-4c93-83ee-ba645bcafe8b", component)
  })

  spectraValues <- reactiveValues()

  observeEvent(input$reslowfilteredspectrum, {
    reslowspectrum <- jsonlite::fromJSON(input$reslowfilteredspectrum)
    reshighspectrum <- jsonlite::fromJSON(input$reshighfilteredspectrum)
    spectraValues$low <- as.data.table(reslowspectrum)
    spectraValues$high <- as.data.table(reshighspectrum)
  })

  output$mt_selectedMarkerMSPlot <- renderText({
    selected_marker <- input$mt_datatable_rows_selected
    marker_spectra()
  })

  output$mt_selectedMarkerMSPlotlyLow <- renderPlotly({
    req(spectraValues$low)
    plot_ly(data = spectraValues$low, x = ~masses, y = ~intensities, type = "bar") %>%
      layout(barmode = "group", bargap = 0.8,
        xaxis = list(title = "m/z"), yaxis = list(title = "Intensity"))
  })

  # --------------------------------------------------------------------------
  # AVAILABLE MARKER TABLES
  # --------------------------------------------------------------------------
  output$markertables <- renderMenu({
    menuItem("Available marker tables", tabName = "markertables", icon = icon("list"), badgeLabel = length(names(reactiveValuesToList(mt_list))), badgeColor = "success")
  })

  output$mt_mtname <- renderText({ req(mt_dataTable()); mt_dataTable()[[4]]$rawmtname })
  output$mt_mtprocess <- renderText({ req(mt_dataTable()); paste(mt_dataTable()[[4]]$process, collapse = " > ") })
  output$mt_markernumber <- renderText({ req(mt_dataTable()); mt_dataTable()[[1]][, .N] })
  output$mt_samplenumber <- renderText({ req(mt_dataTable()); ncol(mt_dataTable()[[1]]) })

  output$mt_samplemetadata <- renderDT(mt_samplemetadata$samplemetadata, editable = TRUE, options = list(scrollX = TRUE))

  output$groupIDCheckMessage <- renderUI({
    req(mt_samplemetadata$samplemetadata)
    if ("GroupID" %in% names(mt_samplemetadata$samplemetadata) && all(is.na(mt_samplemetadata$samplemetadata$GroupID))) {
      tags$span(HTML('<i class="fa fa-exclamation-triangle" style = "color:orange;"></i> GroupID column is empty. Would you like to generate them from sample names?'), style = "color: orange")
    }
  })

  output$groupIDCheckButton <- renderUI({
    req(mt_samplemetadata$samplemetadata)
    if ("GroupID" %in% names(mt_samplemetadata$samplemetadata) && all(is.na(mt_samplemetadata$samplemetadata$GroupID))) {
      actionButton("generateGroupIDs", "Generate GroupIDs")
    }
  })

  observeEvent(input$generateGroupIDs, {
    req(mt_samplemetadata$samplemetadata)
    smt <- mt_samplemetadata$samplemetadata
    smt$GroupID <- sub("_.*", "", smt$SampleName)
    mt_samplemetadata$samplemetadata <- as.data.table(smt)
    datamatrix <- mt_dataTable()[[1]]
    samplemetadata <- mt_samplemetadata$samplemetadata
    variablemetadata <- mt_dataTable()[[2]]
    mtmetadata <- mt_dataTable()[[4]]
    mtmetadata$process <- c(mtmetadata$process, "Updated groupIDs")
    mtname <- "Markertable with updated groupIDs"
    mt_list[[mtname]] <- list("dt" = datamatrix, "variablemetadata" = variablemetadata, "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
  })

  observeEvent(input$mt_samplemetadata_cell_edit, {
    info <- input$mt_samplemetadata_cell_edit
    i <- info$row; j <- info$col + 1; v <- info$value
    mt_samplemetadata$samplemetadata[i, j] <- v
    req(input$availablemarkertables)
    mt_list[[input$availablemarkertables]][[3]] <- mt_samplemetadata$samplemetadata
  })

  # Sample reorder
  output$sample_ranklist_ui <- renderUI({
    req(mt_samplelist())
    rank_list(text = "Drag to reorder samples", labels = mt_samplelist(), input_id = "sample_rank_order")
  })
  observeEvent(input$apply_sample_order, {
    req(input$sample_rank_order)
    new_order <- input$sample_rank_order
    selected_datatable <- input$availablemarkertables
    dt <- mt_list[[selected_datatable]]
    dt[[1]] <- dt[[1]][, ..new_order]
    dt[[3]] <- dt[[3]][match(new_order, dt[[3]]$SampleName), ]
    mt_list[[selected_datatable]] <- dt
  })
  observeEvent(input$reset_sample_order, {
    output$sample_ranklist_ui <- renderUI({
      req(mt_samplelist())
      rank_list(text = "Drag to reorder samples", labels = mt_samplelist(), input_id = "sample_rank_order")
    })
  })

  downloadRdsObject("availableMT", reactive(mt_dataTable()))

  output$mt_datatable <- renderDT(
    cbind(mt_dataTable()[[2]], mt_dataTable()[[1]]),
    filter = "top", options = list(scrollX = TRUE)
  )
  proxyMt <- dataTableProxy('mt_datatable')
  observeEvent(input$mt_resetSelection, { proxyMt %>% selectRows("") })
  downloadMt("available", reactive(mt_dataTable()), mt_dataTable)

  # Selected marker summary plot
  mtSelectedMarkerData <- reactiveValues()
  observe({
    req(input$mt_datatable_rows_selected)
    s <- input$mt_datatable_rows_selected
    data <- mt_dataTable()
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    if (length(s)) {
      p <- datamatrix[s, , drop = FALSE]
      pm <- melt(p, id = c("PrimaryId"))
    } else { pm <- NULL }
    mtSelectedMarkerData$pm <- pm
  })
  output$mt_selectedMarkerPlot <- renderPlotly({
    req(mtSelectedMarkerData$pm)
    pm <- mtSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type = "bar") %>%
      layout(title = paste("Selected marker (", pm$PrimaryId[1], ") - summary plot", sep = ""),
        xaxis = list(title = ""), yaxis = list(title = "Intensity"))
  })

  # --------------------------------------------------------------------------
  # PREPROCESS
  # --------------------------------------------------------------------------

  # Replicate filtration
  filteredReplicates <- reactive({
    req(mt_dataTable())
    repfilter(mt_dataTable()[[1]], mt_dataTable()[[2]], mt_samplemetadata$samplemetadata)
  })
  output$markernumberbefore <- renderText({ req(mt_dataTable()); mt_dataTable()[[1]][, .N] })
  output$markernumberafter <- renderText({ req(filteredReplicates()); filteredReplicates()[[2]][, .N] })
  downloadMt("filteredreplicates", reactive(list(filteredReplicates()[[2]], filteredReplicates()[[1]], mt_samplemetadata$samplemetadata, mt_dataTable()[[4]])), mt_dataTable)
  saveMt("Filtered markertable", reactive("Replicate filtration"), reactive(list(filteredReplicates()[[2]], filteredReplicates()[[1]], mt_samplemetadata$samplemetadata)), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  # Blank substraction
  output$blankSamplesSelection <- renderUI({
    req(mt_samplelist())
    selectizeInput("blankSamplesSelection", "Select blank sample(s)", choices = mt_samplelist(), multiple = TRUE)
  })
  substractedMt <- reactive({
    req(input$blankSamplesSelection); req(mt_dataTable())
    available_blanks <- input$blankSamplesSelection[input$blankSamplesSelection %in% names(mt_dataTable()[[1]])]
    req(length(available_blanks) > 0)
    substractblank(mt_dataTable(), available_blanks)
  })
  output$markernumberbeforesub <- renderText({ req(mt_dataTable()); mt_dataTable()[[1]][, .N] })
  output$markernumberaftersub <- renderText({ req(substractedMt()); substractedMt()[[1]][, .N] })
  downloadMt("substracted", reactive(list(substractedMt()[[1]], substractedMt()[[2]], substractedMt()[[3]], mt_dataTable()[[4]])), mt_dataTable)
  saveMt("Blank-substracted markertable", reactive(paste0("Blank substraction (", paste(input$blankSamplesSelection, collapse = ", "), ")")), reactive(list(substractedMt()[[1]], substractedMt()[[2]], substractedMt()[[3]])), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  # Sample selection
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
        `selected-text-format` = "count",
        `count-selected-text` = "{0} samples selected (on a total of {1})"
      ),
      multiple = TRUE
    )
  })

  # Filtration by intensity
  modifiedMt <- reactive({
    req(input$sampleselection); req(mt_dataTable())
    available_samples <- intersect(noquote(input$sampleselection), names(mt_dataTable()[[1]]))
    if (length(available_samples) == 0) return(NULL)
    dt <- mt_dataTable()[[1]][, available_samples, with = FALSE]
    variablemetadata <- mt_dataTable()[[2]]
    dt <- cbind(variablemetadata[, 1], dt)
    dt <- dt[rowSums(dt[, -1] > input$filtration_threshold) > 0, ]
    remainingmarkers <- dt[, PrimaryId]
    variablemetadata <- variablemetadata[PrimaryId %in% remainingmarkers, ]
    dt <- dt[, -1]
    samplemetadata <- mt_samplemetadata$samplemetadata[SampleName %in% available_samples, ]
    list(dt, variablemetadata, samplemetadata)
  })
  output$markernumberbeforefiltration <- renderText({ req(mt_dataTable()); mt_dataTable()[[1]][, .N] })
  output$markernumberafterfiltration <- renderText({ req(modifiedMt()); modifiedMt()[[1]][, .N] })
  downloadMt("modified", reactive(list(modifiedMt()[[1]], modifiedMt()[[2]], modifiedMt()[[3]], mt_dataTable()[[4]])), mt_dataTable)
  saveMt("Modified markertable", reactive(paste0("Threshold filtration at ", input$filtration_threshold)), reactive(modifiedMt()), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  # Normalization
  normalizedMt <- reactive({
    req(mt_dataTable())
    if (input$normalizationmethod == 1) {
      req(input$normalizationisid)
      dt <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
      ISNormalization(dt, input$normalizationisid)
    } else {
      TINormalization(mt_dataTable()[[1]])
    }
  })
  downloadMt("normalized", reactive({
    variablemetadata <- if (input$normalizationmethod == 1) {
      mt_dataTable()[[2]][!(mt_dataTable()[[2]]$PrimaryId %in% input$normalizationisid), ]
    } else { mt_dataTable()[[2]] }
    list(normalizedMt(), variablemetadata, mt_samplemetadata$samplemetadata, mt_dataTable()[[4]])
  }), mt_dataTable)
  saveMt("Normalized markertable", reactive("Normalization"), reactive({
    variablemetadata <- if (input$normalizationmethod == 1) {
      mt_dataTable()[[2]][!(mt_dataTable()[[2]]$PrimaryId %in% input$normalizationisid), ]
    } else { mt_dataTable()[[2]] }
    list(normalizedMt(), variablemetadata, mt_samplemetadata$samplemetadata)
  }), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  # --------------------------------------------------------------------------
  # UPDATE SAMPLE LISTS IN ALL PANELS
  # --------------------------------------------------------------------------
  observe({
    req(mt_samplelist())
    updateCheckboxGroupInput(session, "Samples", choices = mt_samplelist(), selected = mt_samplelist())
    updateCheckboxGroupInput(session, "kendrickSamples", choices = mt_samplelist(), selected = mt_samplelist())
    updateCheckboxGroupInput(session, "basicStatsSamples", choices = mt_samplelist(), selected = mt_samplelist())
    updateCheckboxGroupInput(session, "pcaSamples", choices = mt_samplelist(), selected = mt_samplelist())
    updateCheckboxGroupInput(session, "pca3dSamples", choices = mt_samplelist(), selected = mt_samplelist())
    updateSelectInput(session, "ka_sample1", choices = mt_samplelist(), selected = NULL)
    updateSelectInput(session, "ka_sample2", choices = mt_samplelist(), selected = NULL)
  })

  # --------------------------------------------------------------------------
  # RAW PLOT
  # --------------------------------------------------------------------------
  rawSelectedData <- reactive({
    req(input$Samples); req(mt_dataTable())
    datamatrix <- cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
    if ("DriftTime" %in% colnames(datamatrix)) {
      selectedsampledata <- datamatrix[, c("RetentionTime", "mz", "DriftTime", "PrimaryId", noquote(input$Samples)), with = FALSE]
      datastack <- melt(selectedsampledata, id = c("PrimaryId", "RetentionTime", "mz", "DriftTime"))
    } else {
      selectedsampledata <- datamatrix[, c("RetentionTime", "mz", "PrimaryId", noquote(input$Samples)), with = FALSE]
      datastack <- melt(selectedsampledata, id = c("PrimaryId", "RetentionTime", "mz"))
    }
    datastack <- datastack[value > input$intensitythreshold, ]
    return(datastack)
  })

  rawPlotlyObj <- reactive({
    req(rawSelectedData())
    plotly2Dscattergl(rawSelectedData(), input$xaxis, input$yaxis, input$intensitythreshold, input$bubblesize, "scattergl", session)
  })
  output$rawPlotly <- renderPlotly({ rawPlotlyObj() })

  rawPlotly3DObj <- reactive({
    req(rawSelectedData())
    plotly3Dscatter(rawSelectedData(), input$intensitythreshold, input$bubblesize, session)
  })
  output$rawPlotly3D <- renderPlotly({ rawPlotly3DObj() })
  downloadSvgPlot("raw2Dplot", rawPlotlyObj)

  # Raw plot marker selection
  raw.event.data.clicked <- reactive({ event_data("plotly_click", source = "rawplotselect") })
  raw.event.data.selected <- reactive({ event_data("plotly_selected", source = "rawplotselect") })
  rawSelectedMarkerData <- reactiveValues()

  observeEvent(raw.event.data.clicked(), {
    event <- raw.event.data.clicked()
    s <- as.numeric(event$pointNumber) + 1
    selecteddata <- mt_dataTable()[[1]][s, ]
    selectedvariablemetadata <- mt_dataTable()[[2]][s, ]
    rawSelectedMarkerData$data <- list(selecteddata, selectedvariablemetadata, mt_dataTable()[[3]])
    data <- rawSelectedMarkerData$data
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    pm <- melt(datamatrix, id = c("PrimaryId"))
    rawSelectedMarkerData$pm <- pm
  })
  observeEvent(raw.event.data.selected(), {
    event <- raw.event.data.selected()
    s <- as.numeric(event$pointNumber) + 1
    selecteddata <- mt_dataTable()[[1]][s, ]
    selectedvariablemetadata <- mt_dataTable()[[2]][s, ]
    rawSelectedMarkerData$data <- list(selecteddata, selectedvariablemetadata, mt_dataTable()[[3]])
  })

  output$rawSelectedMarkerTable <- renderDT(
    cbind(rawSelectedMarkerData$data[[2]], rawSelectedMarkerData$data[[1]]),
    filter = "top", options = list(scrollX = TRUE)
  )
  proxyRaw <- dataTableProxy('rawSelectedMarkerTable')
  observeEvent(input$raw_resetSelection, { proxyRaw %>% selectRows("") })
  downloadCsvTable("rawSelMarkers", reactive(cbind(rawSelectedMarkerData$data[[2]], rawSelectedMarkerData$data[[1]])))
  saveMt("Selected markers from raw plot", reactive("Selected markers from raw plot"), reactive(rawSelectedMarkerData$data), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  observe({
    req(input$rawSelectedMarkerTable_rows_selected)
    s <- input$rawSelectedMarkerTable_rows_selected
    data <- rawSelectedMarkerData$data
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    if (length(s)) { p <- datamatrix[s, , drop = FALSE]; pm <- melt(p, id = c("PrimaryId")) } else { pm <- NULL }
    rawSelectedMarkerData$pm <- pm
  })

  output$rawSelectedMarkerPlot <- renderPlotly({
    req(rawSelectedMarkerData$pm)
    pm <- rawSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type = "bar") %>%
      layout(title = paste("Selected marker (", pm$PrimaryId[1], ") - summary plot", sep = ""),
        xaxis = list(title = ""), yaxis = list(title = "Intensity"))
  })

  # --------------------------------------------------------------------------
  # KENDRICK PLOT
  # --------------------------------------------------------------------------
  kendrickMasses <- reactive({ req(input$ratiogroup); kendrickMassCalc(input$ratiogroup) })
  output$kendrickmass <- renderText({ masses <- kendrickMasses(); masses["exactmass"][1, ] })

  kendrickResults <- reactive({
    req(input$kendrickSamples); req(mt_dataTable())
    datamatrix <- cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
    calcKendrick(datamatrix, kendrickMasses())
  })
  kendrickPlotObj <- reactive({
    req(kendrickResults())
    kendrickPlot(kendrickResults(), input$kendrick_threshold_num, input$kendrick_bubblesize, session)
  })
  output$kendrickPlot <- renderPlotly({ kendrickPlotObj() })
  downloadSvgPlot("kendrickplot", kendrickPlotObj)

  # Kendrick marker selection
  kendrick.event.data.clicked <- reactive({ event_data("plotly_click", source = "kendrickselect") })
  kendrick.event.data.selected <- reactive({ event_data("plotly_selected", source = "kendrickselect") })
  kendrickSelectedMarkerData <- reactiveValues()

  observeEvent(kendrick.event.data.clicked(), {
    event <- kendrick.event.data.clicked()
    s <- as.numeric(event$pointNumber) + 1
    selecteddata <- mt_dataTable()[[1]][s, ]
    selectedvariablemetadata <- mt_dataTable()[[2]][s, ]
    kendrickSelectedMarkerData$data <- list(selecteddata, selectedvariablemetadata, mt_dataTable()[[3]])
    data <- kendrickSelectedMarkerData$data
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    pm <- melt(datamatrix, id = c("PrimaryId"))
    kendrickSelectedMarkerData$pm <- pm
  })
  observeEvent(kendrick.event.data.selected(), {
    event <- kendrick.event.data.selected()
    s <- as.numeric(event$pointNumber) + 1
    selecteddata <- mt_dataTable()[[1]][s, ]
    selectedvariablemetadata <- mt_dataTable()[[2]][s, ]
    kendrickSelectedMarkerData$data <- list(selecteddata, selectedvariablemetadata, mt_dataTable()[[3]])
  })

  output$kendrickSelectedMarkerTable <- renderDT(
    cbind(kendrickSelectedMarkerData$data[[2]], kendrickSelectedMarkerData$data[[1]]),
    filter = "top", options = list(scrollX = TRUE)
  )
  proxyKendrick <- dataTableProxy('kendrickSelectedMarkerTable')
  observeEvent(input$kendrick_resetSelection, { proxyKendrick %>% selectRows("") })
  downloadCsvTable("kendrickSelMarkers", reactive(cbind(kendrickSelectedMarkerData$data[[2]], kendrickSelectedMarkerData$data[[1]])))
  saveMt("Selected markers from Kendrick plot", reactive("Selected markers from Kendrick plot"), reactive(kendrickSelectedMarkerData$data), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  observe({
    req(input$kendrickSelectedMarkerTable_rows_selected)
    s <- input$kendrickSelectedMarkerTable_rows_selected
    data <- kendrickSelectedMarkerData$data
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    if (length(s)) { p <- datamatrix[s, , drop = FALSE]; pm <- melt(p, id = c("PrimaryId")) } else { pm <- NULL }
    kendrickSelectedMarkerData$pm <- pm
  })
  output$kendrickSelectedMarkerPlot <- renderPlotly({
    req(kendrickSelectedMarkerData$pm)
    pm <- kendrickSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type = "bar") %>%
      layout(title = paste("Selected marker (", pm$PrimaryId[1], ") - summary plot", sep = ""),
        xaxis = list(title = ""), yaxis = list(title = "Intensity"))
  })

  # --------------------------------------------------------------------------
  # SUMMARY STATISTICS
  # --------------------------------------------------------------------------
  summaryDatamatrix <- reactive({
    req(input$basicStatsSamples); req(mt_dataTable())
    cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
  })
  nbMarkerPlotObj <- reactive({ req(mt_dataTable()); NbMarker(mt_dataTable(), mt_samplemetadata$samplemetadata) })
  output$MarkersbySample <- renderPlotly({ nbMarkerPlotObj() })
  downloadSvgPlot("markersNbPlot", nbMarkerPlotObj)

  totalIntensityPlotObj <- reactive({ req(mt_dataTable()); totalIntensity(mt_dataTable(), mt_samplemetadata$samplemetadata) })
  output$totalIntensityBySample <- renderPlotly({ totalIntensityPlotObj() })
  downloadSvgPlot("markersIntensityPlot", totalIntensityPlotObj)

  output$average <- renderTable({ req(summaryDatamatrix()); Propaverage(summaryDatamatrix(), input$basicStatsSamples) })
  output$median <- renderTable({ req(summaryDatamatrix()); Propmedian(summaryDatamatrix(), input$basicStatsSamples) })
  output$distribution <- renderPlotly({ req(summaryDatamatrix()); distribution(summaryDatamatrix(), input$basicStatsSamples, input$distributionaxis) })

  # --------------------------------------------------------------------------
  # GROUP COMPARISON
  # --------------------------------------------------------------------------
  output$`2compGroupList1` <- renderUI({ selectizeInput('2compgrouplist1', 'Select samples in group 1', choices = mt_samplelist(), multiple = TRUE) })
  output$`2compGroupList2` <- renderUI({ selectizeInput('2compgrouplist2', 'Select samples in group 2', choices = mt_samplelist(), multiple = TRUE) })
  output$`3compGroupList1` <- renderUI({ selectizeInput('3compgrouplist1', 'Select samples in group 1', choices = mt_samplelist(), multiple = TRUE) })
  output$`3compGroupList2` <- renderUI({ selectizeInput('3compgrouplist2', 'Select samples in group 2', choices = mt_samplelist(), multiple = TRUE) })
  output$`3compGroupList3` <- renderUI({ selectizeInput('3compgrouplist3', 'Select samples in group 3', choices = mt_samplelist(), multiple = TRUE) })
  output$`4compGroupList1` <- renderUI({ selectizeInput('4compgrouplist1', 'Select samples in group 1', choices = mt_samplelist(), multiple = TRUE) })
  output$`4compGroupList2` <- renderUI({ selectizeInput('4compgrouplist2', 'Select samples in group 2', choices = mt_samplelist(), multiple = TRUE) })
  output$`4compGroupList3` <- renderUI({ selectizeInput('4compgrouplist3', 'Select samples in group 3', choices = mt_samplelist(), multiple = TRUE) })
  output$`4compGroupList4` <- renderUI({ selectizeInput('4compgrouplist4', 'Select samples in group 4', choices = mt_samplelist(), multiple = TRUE) })
  output$compGroupList1 <- renderUI({ selectizeInput('compgrouplist1', 'Select samples in group 1', choices = mt_samplelist(), multiple = TRUE) })
  output$compGroupList2 <- renderUI({ selectizeInput('compgrouplist2', 'Select samples in group 2', choices = mt_samplelist(), multiple = TRUE) })
  output$compGroupList3 <- renderUI({ selectizeInput('compgrouplist3', 'Select samples in group 3', choices = mt_samplelist(), multiple = TRUE) })
  output$compGroupList4 <- renderUI({ selectizeInput('compgrouplist4', 'Select samples in group 4', choices = mt_samplelist(), multiple = TRUE) })
  output$compGroupList5 <- renderUI({ selectizeInput('compgrouplist5', 'Select samples in group 5', choices = mt_samplelist(), multiple = TRUE) })

  compSamplemetadata <- reactive({
    req(mt_dataTable())
    samplemetadata <- mt_samplemetadata$samplemetadata
    if (input$Nbgroups == 2) {
      req(input$`2compgrouplist1`, input$`2compgrouplist2`)
      samplemetadata$Compgroup <- NA
      samplemetadata[SampleName %in% input$`2compgrouplist1`, Compgroup := "Group 1"]
      samplemetadata[SampleName %in% input$`2compgrouplist2`, Compgroup := "Group 2"]
    }
    if (input$Nbgroups == 3) {
      req(input$`3compgrouplist1`, input$`3compgrouplist2`, input$`3compgrouplist3`)
      samplemetadata$Compgroup <- NA
      samplemetadata[SampleName %in% input$`3compgrouplist1`, Compgroup := "Group 1"]
      samplemetadata[SampleName %in% input$`3compgrouplist2`, Compgroup := "Group 2"]
      samplemetadata[SampleName %in% input$`3compgrouplist3`, Compgroup := "Group 3"]
    }
    if (input$Nbgroups == 4) {
      req(input$`4compgrouplist1`, input$`4compgrouplist2`, input$`4compgrouplist3`, input$`4compgrouplist4`)
      samplemetadata$Compgroup <- NA
      samplemetadata[SampleName %in% input$`4compgrouplist1`, Compgroup := "Group 1"]
      samplemetadata[SampleName %in% input$`4compgrouplist2`, Compgroup := "Group 2"]
      samplemetadata[SampleName %in% input$`4compgrouplist3`, Compgroup := "Group 3"]
      samplemetadata[SampleName %in% input$`4compgrouplist4`, Compgroup := "Group 4"]
    }
    if (input$Nbgroups == 5) {
      req(input$compgrouplist1, input$compgrouplist2, input$compgrouplist3, input$compgrouplist4, input$compgrouplist5)
      samplemetadata$Compgroup <- NA
      samplemetadata[SampleName %in% input$compgrouplist1, Compgroup := "Group 1"]
      samplemetadata[SampleName %in% input$compgrouplist2, Compgroup := "Group 2"]
      samplemetadata[SampleName %in% input$compgrouplist3, Compgroup := "Group 3"]
      samplemetadata[SampleName %in% input$compgrouplist4, Compgroup := "Group 4"]
      samplemetadata[SampleName %in% input$compgrouplist5, Compgroup := "Group 5"]
    }
    samplemetadata <- samplemetadata[!is.na(Compgroup), ]
    return(samplemetadata)
  })

  output$comparisonplot <- renderPlot({
    req(compSamplemetadata())
    datamatrix <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
    Grpcomp(datamatrix, compSamplemetadata(), as.numeric(input$Graphtype), input$comp_intensitythreshold)
  })
  output$grpcomp_plot <- downloadHandler(
    filename = function() { "group_comparison.svg" },
    content = function(file) {
      svg(file, width = 10, height = 8)
      datamatrix <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
      Grpcomp(datamatrix, compSamplemetadata(), as.numeric(input$Graphtype), input$comp_intensitythreshold)
      dev.off()
    }
  )

  # --------------------------------------------------------------------------
  # FOLD CHANGE
  # --------------------------------------------------------------------------
  output$fcGroupList1 <- renderUI({ selectizeInput('fcgrouplist1', 'Select samples in group 1', choices = mt_samplelist(), multiple = TRUE) })
  output$fcGroupList2 <- renderUI({ selectizeInput('fcgrouplist2', 'Select samples in group 2', choices = mt_samplelist(), multiple = TRUE) })

  fcValues <- reactiveValues()
  observeEvent(input$fcCalculateBtn, {
    req(input$fcgrouplist1, input$fcgrouplist2)
    fcValues$data <- fcValuesCalc(mt_dataTable(), input$fcgrouplist1, input$fcgrouplist2)
  })
  output$fcValuesNb <- renderText({ req(fcValues$data); nrow(fcValues$data) })

  fcPlotObj <- reactive({ req(fcValues$data); fcPlotGen(fcValues$data) })
  output$fcplot <- renderPlotly({ fcPlotObj() })
  downloadSvgPlot("fcPlot", fcPlotObj)
  output$fcresults <- renderDT(fcValues$data, filter = "top", options = list(scrollX = TRUE))
  downloadCsvTable("fc_results_table", reactive(fcValues$data))

  fcmzPlotObj <- reactive({ req(fcValues$data); fcpropPlot(fcValues$data, mt_dataTable(), "mz", as.numeric(input$fcpropplottype)) })
  fcrtPlotObj <- reactive({ req(fcValues$data); fcpropPlot(fcValues$data, mt_dataTable(), "RetentionTime", as.numeric(input$fcpropplottype)) })
  output$fcmzPlotly <- renderPlotly({ fcmzPlotObj() })
  output$fcrtPlotly <- renderPlotly({ fcrtPlotObj() })
  downloadSvgPlot("fcmzPlot", fcmzPlotObj)
  downloadSvgPlot("fcrtPlot", fcrtPlotObj)

  # --------------------------------------------------------------------------
  # CORRELATIONS
  # --------------------------------------------------------------------------
  output$cor_datatable <- renderDT(
    cbind(mt_dataTable()[[2]], mt_dataTable()[[1]]),
    filter = "top", options = list(scrollX = TRUE)
  )
  proxyCor <- dataTableProxy('cor_datatable')
  observeEvent(input$cor_resetSelection, { proxyCor %>% selectRows("") })

  corResults <- reactiveValues()
  observeEvent(input$corcalcbutton, {
    req(input$cor_datatable_rows_selected)
    s <- input$cor_datatable_rows_selected
    if (length(s) != 1) { corResults$warning <- "Please select exactly one marker."; return(NULL) }
    corResults$warning <- ""
    marker1 <- mt_dataTable()[[1]][s, ]
    datamatrix <- mt_dataTable()[[1]]
    variablemetadata <- mt_dataTable()[[2]]
    pvalue_threshold <- as.numeric(input$pvalue)
    marker1_values <- as.numeric(marker1)
    cor_results <- list()
    for (i in 1:nrow(datamatrix)) {
      marker2_values <- as.numeric(datamatrix[i, ])
      test <- cor.test(marker1_values, marker2_values)
      if (test$p.value < pvalue_threshold) {
        cor_results[[length(cor_results) + 1]] <- data.table(PrimaryId = variablemetadata[i, PrimaryId], correlation = test$estimate, p.value = test$p.value)
      }
    }
    if (length(cor_results) > 0) {
      corResults$data <- rbindlist(cor_results)
      corResults$marker1 <- marker1
      corResults$marker1_variablemetadata <- variablemetadata[s, ]
    } else { corResults$data <- NULL }
  })
  output$cor_warning <- renderText({ corResults$warning })
  output$cor_correlatedMarkerTable <- renderDT(corResults$data, filter = "top", options = list(scrollX = TRUE))
  proxyCor2 <- dataTableProxy('cor_correlatedMarkerTable')
  observeEvent(input$cor2_resetSelection, { proxyCor2 %>% selectRows("") })

  corSelectedMarkerData <- reactiveValues()
  observe({
    req(input$cor_correlatedMarkerTable_rows_selected); req(corResults$data)
    s <- input$cor_correlatedMarkerTable_rows_selected
    selectedIds <- corResults$data[s, PrimaryId]
    data <- mt_dataTable()
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    selecteddata <- datamatrix[PrimaryId %in% selectedIds, ]
    pm <- melt(selecteddata, id = c("PrimaryId"))
    corSelectedMarkerData$pm <- pm
    corSelectedMarkerData$selectedIds <- selectedIds
  })
  output$corSelectedMarkerPlot <- renderPlotly({
    req(corSelectedMarkerData$pm)
    pm <- corSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type = "bar") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Intensity"))
  })
  output$corPlot <- renderPlotly({
    req(corSelectedMarkerData$selectedIds); req(corResults$marker1)
    marker1_values <- as.numeric(corResults$marker1)
    marker2_id <- corSelectedMarkerData$selectedIds[1]
    marker2_idx <- which(mt_dataTable()[[2]]$PrimaryId == marker2_id)
    marker2_values <- as.numeric(mt_dataTable()[[1]][marker2_idx, ])
    plot_ly(x = marker1_values, y = marker2_values, type = "scatter", mode = "markers") %>%
      layout(xaxis = list(title = paste("Marker 1:", corResults$marker1_variablemetadata$PrimaryId)),
        yaxis = list(title = paste("Marker 2:", marker2_id)))
  })
  saveMt("Correlated markers", reactive("Correlated markers"), reactive({
    req(corResults$data)
    selectedIds <- corResults$data[, PrimaryId]
    data <- mt_dataTable()
    selecteddata <- data[[1]][data[[2]]$PrimaryId %in% selectedIds, ]
    selectedvariablemetadata <- data[[2]][PrimaryId %in% selectedIds, ]
    list(selecteddata, selectedvariablemetadata, data[[3]])
  }), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  # --------------------------------------------------------------------------
  # PCA
  # --------------------------------------------------------------------------
  observe({
    if (input$selectall > 0) {
      if (input$selectall %% 2 == 0) { updateCheckboxGroupInput(session = session, inputId = "pcaSamples", selected = mt_samplelist())
      } else { updateCheckboxGroupInput(session = session, inputId = "pcaSamples", selected = "") }
    }
  })

  pcaSelectedSamples <- eventReactive(input$pcacalcbutton, {
    req(input$pcacalcbutton)
    dt <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
    dt <- dt[rowSums(abs(dt[, -1])) > 0, ]
    remainingmarkers <- dt[, PrimaryId]
    variables <- mt_dataTable()[[2]][PrimaryId %in% remainingmarkers, ]
    statdt <- dt[, input$pcaSamples, with = FALSE]
    statdt <- list(statdt, variables)
    return(statdt)
  })

  res.pca <- eventReactive(input$pcacalcbutton, {
    req(input$pcaSamples)
    pcaCalc(pcaSelectedSamples(), input$scale)
  })

  observeEvent(res.pca(), {
    output$pcasaverds <- renderUI({
      tagList(br(), p("Save PCA result (large prcomp object) as RDS file for further reimportation in R:"),
        downloadRdsButton("pcaResults", "Download as RDS"))
    })
  })
  downloadRdsObject("pcaResults", res.pca)

  res.pca.var.coord <- eventReactive(res.pca(), {
    res.pca.var <- get_pca_var(res.pca())
    res.pca.var.coord <- data.table(res.pca.var$coord)
    dim1 <- res.pca.var.coord[[1]]; dim2 <- res.pca.var.coord[[2]]; dim3 <- res.pca.var.coord[[3]]
    dim4 <- res.pca.var.coord[[4]]; dim5 <- res.pca.var.coord[[5]]; dim6 <- res.pca.var.coord[[6]]
    return(list(dim1, dim2, dim3, dim4, dim5, dim6, res.pca.var.coord))
  })

  pcaMarkerMaxIntensity <- reactive({
    req(res.pca())
    selectedsamples <- pcaSelectedSamples()[[1]]
    primary_id <- pcaSelectedSamples()[[2]][, 1]
    indx <- max.col(selectedsamples, ties.method = 'first')
    selectedsamples <- as.data.frame(selectedsamples)
    max <- as.data.table(selectedsamples[cbind(1:nrow(selectedsamples), indx)])
    setnames(max, "max")
    dt <- cbind(primary_id, max)
    return(dt)
  })

  pcaIndPlotlyObj <- reactive({ pcaIndPlot(res.pca(), input$xdim, input$ydim, mt_samplemetadata$samplemetadata) })
  output$pcaIndPlotly <- renderPlotly({ pcaIndPlotlyObj() })
  downloadSvgPlot("pcaIndPlot", pcaIndPlotlyObj)

  screePlotlyObj <- reactive({ screePlot(res.pca()) })
  output$screePlotly <- renderPlotly({ screePlotlyObj() })
  downloadSvgPlot("pcaScreePlot", screePlotlyObj)

  pcaVarPlotlyObj <- reactive({ pcaVarPlot(res.pca.var.coord(), pcaSelectedSamples(), input$xdim, input$ydim, as.numeric(input$pcamarkerplottype), pcaMarkerMaxIntensity()) })
  output$pcaVarPlotly <- renderPlotly({ pcaVarPlotlyObj() })
  downloadSvgPlot("pcaVarPlot", pcaVarPlotlyObj)

  # PCA selected markers
  pcaSelectedMarkerData <- reactiveValues()
  output$pcaSelectedMarkerTable <- renderDT(pcaSelectedMarkerData$data[[1]], filter = "top", options = list(scrollX = TRUE))
  proxyPca <- dataTableProxy('pcaSelectedMarkerTable')
  observeEvent(input$pca_resetSelection, { proxyPca %>% selectRows("") })

  pca.event.data.clicked <- reactive({ req(res.pca()); event_data("plotly_click", source = "pcaselect") })
  pca.event.data.selected <- reactive({ req(res.pca()); event_data("plotly_selected", source = "pcaselect") })

  observeEvent(pca.event.data.clicked(), {
    req(res.pca())
    event <- pca.event.data.clicked()
    s <- as.numeric(event$pointNumber) + 1
    selecteddata <- mt_dataTable()[[1]][s, ]
    selectedvariablemetadata <- mt_dataTable()[[2]][s, ]
    pcaSelectedMarkerData$data <- list(selecteddata, selectedvariablemetadata, mt_dataTable()[[3]])
    data <- pcaSelectedMarkerData$data
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    pm <- melt(datamatrix, id = c("PrimaryId"))
    pcaSelectedMarkerData$pm <- pm
  })
  observeEvent(pca.event.data.selected(), {
    event <- pca.event.data.selected()
    s <- as.numeric(event$pointNumber) + 1
    selecteddata <- mt_dataTable()[[1]][s, ]
    selectedvariablemetadata <- mt_dataTable()[[2]][s, ]
    pcaSelectedMarkerData$data <- list(selecteddata, selectedvariablemetadata, mt_dataTable()[[3]])
  })
  downloadCsvTable("pcaSelMarkers", reactive(cbind(pcaSelectedMarkerData$data[[2]], pcaSelectedMarkerData$data[[1]])))
  saveMt("Selected markers from PCA", reactive("Selected markers from PCA"), reactive(pcaSelectedMarkerData$data), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  observe({
    req(input$pcaSelectedMarkerTable_rows_selected)
    s <- input$pcaSelectedMarkerTable_rows_selected
    data <- pcaSelectedMarkerData$data
    datamatrix <- cbind(data[[2]][, 1], data[[1]])
    if (length(s)) { p <- datamatrix[s, , drop = FALSE]; pm <- melt(p, id = c("PrimaryId")) } else { pm <- NULL }
    pcaSelectedMarkerData$pm <- pm
  })
  output$pcaSelectedMarkerPlot <- renderPlotly({
    req(pcaSelectedMarkerData$pm)
    pm <- pcaSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type = "bar") %>%
      layout(title = paste("Selected marker (", pm$PrimaryId[1], ") - summary plot", sep = ""),
        xaxis = list(title = ""), yaxis = list(title = "Intensity"))
  })

  # --------------------------------------------------------------------------
  # 3D PCA
  # --------------------------------------------------------------------------
  observe({
    if (input$selectall3d > 0) {
      if (input$selectall3d %% 2 == 0) { updateCheckboxGroupInput(session = session, inputId = "pca3dSamples", selected = mt_samplelist())
      } else { updateCheckboxGroupInput(session = session, inputId = "pca3dSamples", selected = "") }
    }
  })

  pca3dSelectedSamples <- eventReactive(input$pca3dcalcbutton, {
    req(input$pca3dcalcbutton)
    dt <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
    dt <- dt[rowSums(abs(dt[, -1])) > 0, ]
    remainingmarkers <- dt[, PrimaryId]
    variables <- mt_dataTable()[[2]][PrimaryId %in% remainingmarkers, ]
    statdt <- dt[, input$pca3dSamples, with = FALSE]
    statdt <- list(statdt, variables)
    return(statdt)
  })
  res.pca3d <- eventReactive(input$pca3dcalcbutton, {
    req(input$pca3dSamples)
    pcaCalc(pca3dSelectedSamples(), input$scale3d)
  })
  observeEvent(res.pca3d(), {
    output$pca3dsaverds <- renderUI({
      tagList(br(), p("Save PCA result (large prcomp object) as RDS file for further reimportation in R:"),
        downloadRdsButton("pca3dResults", "Download as RDS"))
    })
  })
  downloadRdsObject("pca3dResults", res.pca3d)

  pca3dIndPlotlyObj <- reactive({ pca3dIndPlot(res.pca3d(), input$xdim3d, input$ydim3d, input$zdim3d, input$pca3dmarkersize, mt_samplemetadata$samplemetadata) })
  output$pca3dIndPlotly <- renderPlotly({ pca3dIndPlotlyObj() })
  downloadSvgPlot("pca3dIndPlot", pca3dIndPlotlyObj)

  # --------------------------------------------------------------------------
  # OPLS-DA
  # --------------------------------------------------------------------------
  output$oplsGroup1 <- renderUI({
    selectizeInput("oplsgroup1", "Select group 1:",
      choices = unique(mt_samplemetadata$samplemetadata[, GroupID]),
      options = list(placeholder = 'Please select an option below', onInitialize = I('function() { this.setValue(""); }')))
  })
  output$oplsGroup2 <- renderUI({
    selectizeInput("oplsgroup2", "Select group 2:",
      choices = unique(mt_samplemetadata$samplemetadata[, GroupID]),
      options = list(placeholder = 'Please select an option below', onInitialize = I('function() { this.setValue(""); }')))
  })
  output$oplsGroupList1 <- renderUI({
    bucket_list(header = NULL, group_name = "opls_groups", orientation = "horizontal",
      add_rank_list(text = "Drag from here", labels = mt_samplelist(), input_id = "opls_rank_list_1"),
      add_rank_list(text = "to group 1", labels = NULL, input_id = "oplsgrouplist1"),
      add_rank_list(text = "to group 2", labels = NULL, input_id = "oplsgrouplist2"))
  })

  oplsSelectedSamples <- reactive({
    if (input$oplsRadioGroups == 1) {
      req(input$oplsgroup1); req(input$oplsgroup2)
      selectedgroups <- c(input$oplsgroup1, input$oplsgroup2)
      smt <- mt_samplemetadata$samplemetadata
      samplenames <- smt[smt[, GroupID] %in% selectedgroups, SampleName]
      oplsdt <- mt_dataTable()[[1]][, samplenames, with = FALSE]
      return(oplsdt)
    }
    if (input$oplsRadioGroups == 2) {
      req(input$oplsgrouplist1); req(input$oplsgrouplist2)
      oplsdt <- mt_dataTable()[[1]][, c(input$oplsgrouplist1, input$oplsgrouplist2), with = FALSE]
      return(oplsdt)
    }
  })
  selectedSampleNames <- reactive({ names(oplsSelectedSamples()) })
  variableMetadata <- reactive({ mt_dataTable()[[2]] })

  oplsMarkerMaxIntensity <- reactive({
    req(input$oplscalcbutton)
    selectedsamples <- oplsSelectedSamples()
    primary_id <- variableMetadata()[, 1]
    indx <- max.col(selectedsamples, ties.method = 'first')
    selectedsamples <- as.data.frame(selectedsamples)
    max <- as.data.table(selectedsamples[cbind(1:nrow(selectedsamples), indx)])
    setnames(max, "max")
    dt <- cbind(primary_id, max)
    return(dt)
  })

  groupIDs <- reactive({
    if (input$oplsRadioGroups == 1) {
      smt <- mt_samplemetadata$samplemetadata
      groupIDs <- smt[smt[, SampleName] %in% names(oplsSelectedSamples()), GroupID]
      groupIDs <- as.factor(groupIDs)
      return(groupIDs)
    }
    if (input$oplsRadioGroups == 2) {
      groupIDs <- c(rep(1, length(input$oplsgrouplist1)), rep(2, length(input$oplsgrouplist2)))
      groupIDs <- as.factor(groupIDs)
      return(groupIDs)
    }
  })

  res.opls <- eventReactive(input$oplscalcbutton, {
    oplsCalc(oplsSelectedSamples(), groupIDs(), variableMetadata())
  })
  observeEvent(res.opls(), {
    output$oplssaverds <- renderUI({
      tagList(br(),
        p("Save OPLS result (large list object) as RDS file for further reimportation in R:"),
        downloadRdsButton("oplsResults", "Download as RDS"),
        p("Save OPLS S-plot data as RDS file for further reimportation in R:"),
        downloadRdsButton("oplsSplot", "Download as RDS"))
    })
  })
  downloadRdsObject("oplsResults", res.opls)

  splotdt <- reactive({
    splotdt <- oplsSPlotCalc(variableMetadata(), res.opls())
    maxintensity <- oplsMarkerMaxIntensity()[PrimaryId %in% splotdt$PrimaryId, ]
    splotdt <- merge(splotdt, maxintensity, by = "PrimaryId")
    return(splotdt)
  })
  downloadRdsObject("oplsSplot", splotdt)

  oplsScorePlotlyObj <- reactive({ req(input$oplscalcbutton); oplsScorePlot(res.opls(), selectedSampleNames(), groupIDs()) })
  oplsSPlotlyObj <- reactive({ req(input$oplscalcbutton); oplsSPlot(splotdt(), type = "scatter", input$oplsmarkerplottype) })

  oplsSelectedMarkerData <- reactiveValues()
  output$oplsSelectedMarkerTable <- renderDT(oplsSelectedMarkerData$data[[1]], filter = "top", options = list(scrollX = TRUE))
  proxyOpls <- dataTableProxy('oplsSelectedMarkerTable')
  observeEvent(input$opls_resetSelection, { proxyOpls %>% selectRows("") })

  opls.event.data.clicked <- reactive({ req(res.opls()); event_data("plotly_click", source = "oplsselect") })
  opls.event.data.selected <- reactive({ req(res.opls()); event_data("plotly_selected", source = "oplsselect") })

  observeEvent(opls.event.data.clicked(), {
    req(res.opls())
    event <- opls.event.data.clicked()
    s <- as.numeric(event$pointNumber) + 1
    selectedMarkerId <- splotdt()[s, PrimaryId]
    data <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
    selecteddata <- data[PrimaryId %in% selectedMarkerId, ]
    selectedvariablemetadata <- mt_dataTable()[[2]][PrimaryId %in% selectedMarkerId, ]
    selectedoplsdata <- splotdt()[PrimaryId %in% selectedMarkerId, ]
    selectedvariablemetadata <- merge(selectedvariablemetadata, selectedoplsdata, by = "PrimaryId")
    seldata <- merge(selectedvariablemetadata, selecteddata, by = "PrimaryId")
    oplsSelectedMarkerData$data <- list(seldata, mt_dataTable()[[3]])
    data <- oplsSelectedMarkerData$data
    datamatrix <- data[[1]]
    pm <- melt(datamatrix, id = c("PrimaryId"))
    oplsSelectedMarkerData$pm <- pm
  })
  observeEvent(opls.event.data.selected(), {
    event <- opls.event.data.selected()
    s <- as.numeric(event$pointNumber) + 1
    selectedMarkerId <- splotdt()[s, PrimaryId]
    data <- cbind(mt_dataTable()[[2]][, 1], mt_dataTable()[[1]])
    selecteddata <- data[PrimaryId %in% selectedMarkerId, ]
    selectedvariablemetadata <- mt_dataTable()[[2]][PrimaryId %in% selectedMarkerId, ]
    selectedoplsdata <- splotdt()[PrimaryId %in% selectedMarkerId, ]
    selectedvariablemetadata <- merge(selectedvariablemetadata, selectedoplsdata, by = "PrimaryId")
    seldata <- merge(selectedvariablemetadata, selecteddata, by = "PrimaryId")
    oplsSelectedMarkerData$data <- list(seldata, mt_dataTable()[[3]])
  })

  observe({
    req(input$oplsSelectedMarkerTable_rows_selected)
    s <- input$oplsSelectedMarkerTable_rows_selected
    data <- oplsSelectedMarkerData$data
    datamatrix <- data[[1]][, -(2:8)]
    if (length(s)) { p <- datamatrix[s, , drop = FALSE]; pm <- melt(p, id = c("PrimaryId")) } else { pm <- NULL }
    oplsSelectedMarkerData$pm <- pm
  })

  downloadCsvTable("oplsSelMarkers", reactive(oplsSelectedMarkerData$data[[1]]))
  saveMt("Selected markers from OPLS-DA", reactive("Selected markers from OPLS-DA"), reactive(list(oplsSelectedMarkerData$data[[1]][, -(1:8)], oplsSelectedMarkerData$data[[1]][, 1:8], oplsSelectedMarkerData$data[[2]])), mt_dataTable, reactive(reactiveValuesToList(mt_list)))

  output$oplsScorePlotly <- renderPlotly({ oplsScorePlotlyObj() })
  output$oplsSPlotly <- renderPlotly({ oplsSPlot(splotdt(), type = "scattergl", input$oplsmarkerplottype) })
  output$oplsSelectedMarkerPlot <- renderPlotly({
    req(oplsSelectedMarkerData$pm)
    pm <- oplsSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type = "bar") %>%
      layout(title = paste("Selected marker (", pm$PrimaryId[1], ") - summary plot", sep = ""),
        xaxis = list(title = ""), yaxis = list(title = "Intensity"))
  })

  downloadSvgPlot("oplsScorePlot", oplsScorePlotlyObj)
  downloadSvgPlot("oplsSPlot", oplsSPlotlyObj)
  downloadSvgPlot("oplsSelectedMarkerPlot", reactive({
    req(oplsSelectedMarkerData$pm)
    pm <- oplsSelectedMarkerData$pm
    plot_ly(data = pm, x = pm$variable, y = pm$value, split = pm$PrimaryId, type = "bar") %>%
      layout(title = paste("Selected marker (", pm$PrimaryId[1], ") - summary plot", sep = ""),
        xaxis = list(title = ""), yaxis = list(title = "Intensity"))
  }))

  # --------------------------------------------------------------------------
  # KENDRICK ANALYSIS
  # --------------------------------------------------------------------------
  output$ka_sample1 <- renderUI({ selectizeInput('ka_sample1', 'Select first sample:', choices = mt_samplelist(), multiple = FALSE) })
  output$ka_sample2 <- renderUI({ selectizeInput('ka_sample2', 'Select second sample:', choices = mt_samplelist(), multiple = FALSE) })

  kaKendrickMasses <- reactive({ req(input$ka_ratiogroup); kendrickMassCalc(input$ka_ratiogroup) })
  output$ka_kendrickmass <- renderText({
    masses <- kaKendrickMasses()
    if (input$ka_mode == 2) { -masses["exactmass"][1, ] } else { masses["exactmass"][1, ] }
  })

  kaKendrickResults <- eventReactive(input$ka_calcbutton, {
    req(input$ka_sample1); req(input$ka_sample2)
    data <- cbind(mt_dataTable()[[2]], mt_dataTable()[[1]])
    kendrickComp(data, input$ka_sample1, input$ka_sample2, kaKendrickMasses(), input$ka_mode, input$ka_diffthreshold)
  })
  output$ka_datatable <- renderDT(kaKendrickResults(), filter = "top", options = list(scrollX = TRUE))
  downloadCsvTable("ka_markers", kaKendrickResults)

  ka_kendrickPlotlyObj <- reactive({
    req(input$kendrickSamples)
    ka_kendrickPlot(kaKendrickResults(), input$kendrick_threshold, input$kendrick_bubblesize, input$ka_sample1, input$ka_sample2, session)
  })
  output$ka_kendrickPlot <- renderPlotly({ ka_kendrickPlotlyObj() })
  downloadSvgPlot("ka_kendrickplot", ka_kendrickPlotlyObj)

  # --------------------------------------------------------------------------
  # MARKER TABLE COMPARISON
  # --------------------------------------------------------------------------
  output$cmt_source_table_choice <- renderUI({ selectInput("cmt_ch_source_table", choices = names(reactiveValuesToList(mt_list)), label = NULL) })
  output$cmt_destination_table_choice <- renderUI({ selectInput("cmt_ch_destination_table", choices = names(reactiveValuesToList(mt_list)), label = NULL) })

  cmt_source_table <- reactive({
    if (input$cmt_source_type == 1) {
      req(input$cmt_ch_source_table)
      mt_list[[input$cmt_ch_source_table]]
    } else {
      inFile <- input$cmt_fi_source_table
      if (is.null(inFile)) return(NULL)
      datafile <- fread(inFile$datapath)
      markertable_prep(datafile, inFile$name)
    }
  })
  cmt_destination_table <- reactive({
    if (input$cmt_destination_type == 1) {
      req(input$cmt_ch_destination_table)
      mt_list[[input$cmt_ch_destination_table]]
    } else {
      inFile <- input$cmt_fi_destination_table
      if (is.null(inFile)) return(NULL)
      datafile <- fread(inFile$datapath)
      markertable_prep(datafile, inFile$name)
    }
  })

  cmtMarkerData <- reactiveValues()
  output$cmt_source_name <- renderText({ req(cmt_source_table()); cmt_source_table()[[4]]$rawmtname })
  output$cmt_destination_name <- renderText({ req(cmt_destination_table()); cmt_destination_table()[[4]]$rawmtname })
  output$cmt_source_markernumber <- renderText({ req(cmt_source_table()); cmt_source_table()[[1]][, .N] })
  output$cmt_destination_markernumber <- renderText({ req(cmt_destination_table()); cmt_destination_table()[[1]][, .N] })

  cmt_source_variablemetadata <- reactive({ req(cmt_source_table()); cmt_source_table()[[2]] })
  cmt_destination_variablemetadata <- reactive({ req(cmt_destination_table()); cmt_destination_table()[[2]] })

  output$cmt_source_ccspresence <- renderText({
    req(cmt_source_variablemetadata())
    if ("ccs" %in% names(cmt_source_variablemetadata())) "yes" else "no"
  })
  output$cmt_destination_ccspresence <- renderText({
    req(cmt_destination_variablemetadata())
    if ("ccs" %in% names(cmt_destination_variablemetadata())) "yes" else "no"
  })

  output$cmt_dt_or_ccs <- renderUI({
    if ("ccs" %in% names(cmt_source_variablemetadata()) && "ccs" %in% names(cmt_destination_variablemetadata())) {
      tags$span(HTML('CCS values available in both tables, they will be used for the comparison of markers.'), style = "color: green")
    } else {
      tags$span(HTML('<i class="fa fa-exclamation" style = "color:red;"></i> CCS values not available in all tables of markers. Only Drift Time will be used for the comparison, but keep in mind that drift times can be quite different between different analytical sequences due to recalibration. For more precision, use tables containing CCS values.'), style = "color: red")
    }
  })
  output$cmt_dt_or_ccs_slider <- renderUI({
    if ("ccs" %in% names(cmt_source_variablemetadata()) && "ccs" %in% names(cmt_destination_variablemetadata())) {
      sliderInput("cmt_ccs_tolerance", "CCS tolerance", min = 0, max = 5, value = 2, step = 0.1, round = 0)
    } else {
      sliderInput("cmt_dt_tolerance", "DT tolerance", min = 0, max = 5, value = 1, step = 0.1, round = 0)
    }
  })

  observeEvent(input$cmt_searchbutton, {
    shiny::validate(
      shiny::need(cmt_source_table(), "Please load a source table") %then%
      shiny::need(cmt_destination_table(), "Please load a destination table")
    )
    if (!is.null(input$cmt_ccs_tolerance)) {
      cmtMarkerData$found_markers <- compare_mt(cmt_source_table(), cmt_destination_table(), input$cmt_rt_tolerance, input$cmt_dt_tolerance, input$cmt_mz_tolerance, input$cmt_ccs_tolerance)
    } else {
      cmtMarkerData$found_markers <- compare_mt(cmt_source_table(), cmt_destination_table(), input$cmt_rt_tolerance, input$cmt_dt_tolerance, input$cmt_mz_tolerance)
    }
  })

  output$cmt_found_markers <- renderDT(
    cmtMarkerData$found_markers %>% datatable(class = "nowrap", filter = "top", options = list(scrollX = TRUE))
  )
  downloadCsvTable("cmt_common_markers", reactive(cmtMarkerData$found_markers))

  # --------------------------------------------------------------------------
  # DEGRADATION PRODUCTS MODULE
  # --------------------------------------------------------------------------
  degradationProductsServer(input, output, session, reactive(reactiveValuesToList(mt_list)))

} # end server


# ============================================================================
# RUN APP
# ============================================================================
shinyApp(ui = ui, server = server)
