#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
# http://shiny.rstudio.com/
#

library(shiny)
library(shinydashboard)
library(shinythemes)
library(shinyjqui)
library(shinycssloaders)
library(plotly)
library(DT)
library(data.table)
library(dplyr)
source("load-data.R")
source("kendrickCalc.R")
source("kendrickPlot.R")
source("rawPlot.R")
source("markerSummaryPlot.R")
source("statPlot.R")
source("plotly3D.R")
source("pca.R")
source("oplsda.R")

# Define UI for application that draws a histogram
ui <- dashboardPage(skin = "blue",
                    dashboardHeader(title = "App"),
                    dashboardSidebar(
                      sidebarMenu(
                        menuItem("Input Raw data", tabName = "inputrawdata", icon = icon("file-import")),
                        menuItem("Export files for W4M", tabName = "exportW4M", icon = icon("file-export")),
												menuItem("Preprocess", tabName = "preprocess", icon = icon("cogs"),
												  menuSubItem("fill missing values", tabName = "missingvalues", icon = icon("cogs"))
												         ),
												menuItem("Available marker tables", tabName = "markertables", icon = icon("list")),
                        menuItem("Plots", tabName = "plots", icon = icon("bar-chart"),
												  menuSubItem("Raw Plot", tabName = "rawplot", icon = icon("bar-chart")),
												  menuSubItem("Marker Summary Plot", tabName = "summaryplot", icon = icon("bar-chart")),
												  menuSubItem("Kendrick Plot", tabName = "kendrickplot", icon = icon("bar-chart"))),
						menuItem("Statistics", tabName = "stat", icon = icon("stats", lib = "glyphicon"),
                        	menuSubItem("Basic stats", tabName = "basicstats", icon = icon("stats", lib = "glyphicon")),
                        	menuSubItem("PCA", tabName = "pca", icon = icon("stats", lib = "glyphicon")),
  								        menuSubItem("OPLS-DA", tabName = "opls", icon = icon("stats", lib = "glyphicon"))
                      )
                      )
                    ),

                    ## Body content
                    dashboardBody(
                      tabItems(
                        # First tab content: import of raw marker table
                        tabItem(tabName = "inputrawdata",
                                fluidRow(
                                  box(
                                    title = "Upload marker table",
                                    width = 12,
                                    #Color of the head of the box (primary=Blue,success=Green,info=Blue,warning=Orange,danger=Red)
                                    status = "primary",
                                    # solidHeader = TRUE,
                                    collapsible = TRUE,
                                    "Input marker table must be either:", br(),
                                    tags$ul(
                                      tags$li("a CSV file exported from UNIFI. It should contain:"),
																		  tags$ul(
																			  tags$li("as columns: names of samples, group ID of samples, and names (ID) of all markers"),
                                    	  tags$li("as lines: m/z, RetentionTime, DriftTime, Comment, and intensity values of each marker for each sample")
																		  ), br(),
                                      tags$li("an RDS file exported from a featureGroups object created in R with the patRoon package. It should contain:"),br()
                                    ),
																		"Choose the type of marker table file you want to upload:",br(),
																		selectInput("dataType", label = "Data type",
																		            choices = list("UNIFI CSV file" = 1, "patRoon RDS file" = 2, "demo dataset" = 3),
																		            selected = 1),
																		conditionalPanel("input.dataType == 1",
																		                 fileInput("file0", "Choose CSV File",
																		                           accept = c("text/csv",
																		                                      "text/comma-separated-values,text/plain",
																		                                      ".csv"))
																		                 ),
																		conditionalPanel("input.dataType == 2",
																		                 fileInput("file1", "Choose RDS File",
																		                           accept = c("text/rds",
																		                                      "text/rds",
																		                                      ".rds"))
																		                  )

                                  ),
                                  box(
																		title = "Information about imported marker table",
																		width = 12,
																		collapsible = TRUE,
																		"Number of markers:", textOutput("markernumber"),
																		"Number of samples:", textOutput("samplenumber"),
                                    "Sample metadata:", tableOutput("samplemetadata")
                                  ),
                                  box(
                                    title = "Imported table",
                                    width = 12,
                                    dataTableOutput("datatable1"),
                                    actionButton("resetSelection", "Reset selection")
                                  ),
																	box(title = "Selected marker(s)",
																	    width = 12,
																	    p("Select rows in the table above"),
																	    plotlyOutput("selectedMarkerPlot")

																	      )
                                )
                        ),
                        #Second tab-content: Export marker table to 3 tsv files in zip file to further import to Workflow4metabolomics platform
												tabItem(tabName = "exportW4M",
													fluidRow(
														box(width = 12,
																title = "Export marker table to tsv files",
																status = "primary",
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
												#Third tab-content: preprocess
												tabItem(tabName = "preprocess",
												        fluidRow(
												          box(width = 12,
												              title = "Preprocess marker table",
												              status = "primary",
												              p("preprocess, substract samples (e.g blank)")
												          )
												        )
												),
												tabItem(tabName = "missingvalues",
												        fluidRow(
												          box(width = 12,
												              title = "Fill missing values",
												              status = "primary",
												              p("Make triplicates to zero when at least one zero among triplicates"),
												              p("For each marker, fill all zero values with the minimum value of the marker"),
												              actionButton("missingvaluesbutton", "Process")
												          )
												        )
												),
                                                                                                                                                                                                                                          tabItem(tabName = "markertables",
                                                                                                                                                                                                                                                            fluidRow(
                                                      box(width = 3,
                                                                        title = "Marker tables available in memory",
                                                                        status = "primary",
                                                                        "Please select a marker table to be used in all following steps :",
                                                                        selectInput("availablemarkertables", label = "Available Marker Tables",
                                                                        choices = NULL
                                                                        )

                                                      ),
                                                      box(width = 9,
                                                                        title = "Information about the selected marker table",
                                                                        status = "primary",
                                                                        collapsible = T,
                                                                        "Number of markers:", textOutput("mt_markernumber"),
                                                                        "Number of samples:", textOutput("mt_samplenumber"),
                                                                        "Sample metadata:", tableOutput("mt_samplemetadata")
                                                      ),
                                                      box(width = 12,
                                                                        title = "Marker table",
                                                                        dataTableOutput("mt_datatable"),
                                                                        actionButton("mt_resetSelection", "Reset selection")
                                                                        ),
                                                      box(width = 12,
                                                                        title = "Selected marker(s)",
                                                                        p("Select rows in the table above"),
                                                                        plotlyOutput("mt_selectedMarkerPlot")
                                                           )
                                                                                                                                                                                                                                                            )

                                                                                                                                                                                                                                          ),
												#Third tab-content:

												tabItem(tabName = "rawplot",
												        fluidRow(
												          box(width = 3,
												              title = "Raw Plot",
												              status = "primary",
												              collapsible = TRUE,
												              selectInput("rawplottype", label = "Plot type",
												                          choices = list("2D" = 1, "3D" = 2),
												                          selected = 1),
												              sliderInput("intensitythreshold", "Marker intensity threshold", min = 0, max = 10000,
												                          value = 0, step = 0.1, round = 0),
                                      sliderInput("bubblesize", "Sizes of markers", min = 0, max = 100,
            												                          value = c(1,50), step = 1, round = 0),
												              # 2 dropdown menus to select axes, depending if selected graph mode is 2D
												              conditionalPanel("input.rawplottype == 1",
												                               selectInput("xaxis", label = "X axis",
												                                           choices = list("m/z", "RetentionTime", "DriftTime"),
												                                           selected = "RetentionTime"),
												                               selectInput("yaxis", label = "Y axis",
												                                           choices = list("m/z", "RetentionTime", "DriftTime"),
												                                           selected = "m/z")
												              ),
												              uiOutput("rawsampleList"),
												              hr()
												          ),

												          box(
												            title = "Markers plot",
												            width = 9,
												            height = "100%",
												            status = "primary",
												            conditionalPanel("input.rawplottype == 1",
												                             jqui_resizable(plotlyOutput("rawPlotly", height="100%"))
												            ),
												            conditionalPanel("input.rawplottype == 2",
												                             jqui_resizable(plotlyOutput("rawPlotly3D", height="100%"))

												            )
												          )  # end box
												        )
												),

												tabItem(tabName = "summaryplot",
												        fluidRow(
												          box(width = 3,
												              title = "Summary Plot",
												              status = "primary",
												              collapsible = TRUE,
												              selectInput("selecttable", label = "Select Table",
												                          choices = c("test","test2"),
												                          selected = 1),

												              uiOutput("selectedmarker"),

												              hr()
												          ),

												          box(
												            title = "Marker Summary Plot",
												            width = 9,
												            height = "100%",
												            status = "primary",
												                             jqui_resizable(plotlyOutput("markerSummaryPlotly", height="100%"))

												          )  # end box
												        )
												),
                        # Fourth tab content
                        tabItem(tabName = "kendrickplot",
                                fluidRow(
                                  box(width = 3,
                                      title = "Kendrick Plot",
                                      #Color of the head of the box (primary=Blue,success=Green,info=Blue,warning=Orange,danger=Red)
                                      status = "primary",
                                      # solidHeader = TRUE,
                                      collapsible = TRUE,
                                      selectInput("plottype", label = "Plot type",
                                                  choices = list("Classic" = 1, "Plotly" = 2),
                                                  selected = 2),
                                      textInput("ratiogroup", label = "Formula used as Kendrick reference", value = "Enter formula..."),
                                      uiOutput("kendricksampleList"),
                                      hr(),
                                      actionButton("calculbutton", label = "Calculate and Plot")
                                  ),

                                  box(
                                    title = "Plot",
                                    width = 9,
                                    status = "primary",
                                    conditionalPanel("input.plottype == 1",
                                                     plotOutput("kendrickPlot", height = 500)
                                    ),
                                    conditionalPanel("input.plottype == 2",
                                                     plotlyOutput("kendrickPlotly", height = 500)
                                    )
                                  )

                                )
                        ),

                        #Fifth tab-content: PCA

												tabItem(tabName = "pca",
												        fluidRow(
												          box(width = 3,
												              title = "Statistics: PCA",
												              status = "primary",
												              collapsible = TRUE,
												              selectInput("xdim", label = "Dimension on X axis",
												                          choices = list(1, 2, 3, 4, 5, 6),
												                          selected = 1),
												              selectInput("ydim", label = "Dimension on Y axis",
												                          choices = list(1, 2, 3, 4, 5, 6),
												                          selected = 2),
                                      selectInput("scale", label = "Scaling data",
                                                  choices = list("Yes" = TRUE, "No" = FALSE),
                                                  selected = "Yes"),
                                      uiOutput("pcasampleList"),

												              actionButton("pcacalcbutton", "Calculate and plot")
												          ),


												          box(
												            title = "Principal Component Analysis - Samples plot",
												            width = 9,
												            status = "primary",
												            withSpinner(jqui_resizable(plotlyOutput("pcaIndPlotly", height = "100%")))
                                  ),
                                  box(
                                    title = "Scree plot",
                                    width = 9,
                                    status = "primary",
                                    withSpinner(jqui_resizable(plotlyOutput("screePlotly", height = "100%")))
                                  ),
												          box(
												            title = "PCA - Markers plot",
												            width = 9,
												            status = "primary",
												            withSpinner(jqui_resizable(plotlyOutput("pcaVarPlotly", height = "100%")))
												          ),
												          box(
												            title = "Selected marker summary plot",
												            width = 12,
												            status = "primary",
												            plotlyOutput("pcaSelectedMarkerPlot")

												          )

												          )
												        ),

												#Sixth tab-content : OPLS

												tabItem(tabName = "opls",
												        fluidRow(
												          box(width = 3,
												              title = "Statistics: OPLS-DA",
												              status = "primary",
												              collapsible = TRUE,
												              radioButtons("oplsRadioGroups", label = h4("Choose between option 1 and 2"),
												                           choices = list("1. Select two groups among available group IDs" = 1, "2. Make two groups from the list of samples" = 2),
												                           selected = 1),
												              hr(),
												              conditionalPanel("input.oplsRadioGroups == 1",
												                  tags$b("Select two groups:"),
												                  br(),br(),
												                  uiOutput("oplsGroup1"),
												                  uiOutput("oplsGroup2")
												              ),
												              conditionalPanel("input.oplsRadioGroups == 2",
	    											              tags$b("Make two groups from the list of samples (be careful not to include some samples in both groups):"),
			    									              br(),br(),
	    											              uiOutput("oplsGroupList1"),
					    							              uiOutput("oplsGroupList2")
												              ),

												              #textOutput("selectedGroups"),
												              actionButton("oplscalcbutton", "Calculate and plot")
												          ),


												          box(
												            title = "Orthogonal Partial Least Square - Discriminant Analysis - Score plot",
												            width = 9,
												            status = "primary",
												            withSpinner(jqui_resizable(plotlyOutput("oplsScorePlotly", height = "100%")))
												          ),
												          box(
												            title = "Orthogonal Partial Least Square - Discriminant Analysis - S-plot",
												            width = 9,
												            status = "primary",
												            withSpinner(jqui_resizable(plotlyOutput("oplsSPlotly", height = "100%")))
												          ),
												          box(
												            title = "Selected marker summary plot",
												            width = 12,
												            status = "primary",
												            plotlyOutput("oplsSelectedMarkerPlot")

												          )

												          ) # end FluidRow
												        ) #end tabItem
												) #end tabItems
                      ) #end dashboardBody
                    ) #end dashboardPage
