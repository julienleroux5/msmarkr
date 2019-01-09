#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)
library(shinydashboard)
library(shinythemes)
library(shinyjqui)
library(plotly)
library(DT)
library(data.table)
library(dplyr)
source("load-data.R")
source("kendrickCalc.R")
source("kendrickPlot.R")
source("Raw plot.R")
source("StatPlot.R")
source("plotly3D.R")

# Define UI for application that draws a histogram
ui <- dashboardPage(skin = "blue",
                    dashboardHeader(title = "App"),
                    dashboardSidebar(
                      sidebarMenu(
                        menuItem("Input Raw data", tabName = "inputrawdata", icon = icon("cogs")),
												menuItem("Export files for W4M", tabName = "exportW4M", icon = icon("file-text")),
												menuItem("Preprocess", tabName = "preprocess", icon = icon("cogs")),
												menuItem("Plots", tabName = "plots", icon = icon("bar-chart"),
												  menuSubItem("Raw Plot", tabName = "rawplot", icon = icon("bar-chart")),
												  menuSubItem("Kendrick Plot", tabName = "kendrickplot", icon = icon("bar-chart"))),
												menuItem("Statistics", tabName = "stat", icon = icon("cogs"))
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
                                    "Input marker table must be a csv file exported from Unifi. It should contain:",br(),
																		tags$ul(
																			tags$li("as columns: names of samples, group ID of samples, and names (ID) of all markers"),
                                    	tags$li("as lines: m/z, RetentionTime, DriftTime, Comment, and intensity values of each marker for each sample")
																		), br(),
                                    fileInput("file0", "Choose CSV File",
                                              accept = c("text/csv",
                                                         "text/comma-separated-values,text/plain",
                                                         ".csv"))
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
                                    dataTableOutput("datatable0")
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

												tabItem(tabName = "preprocess",
												        fluidRow(
												          box(width = 12,
												              title = "Preprocess marker table",
												              status = "primary",
												              p("preprocess, substract samples (e.g blank)")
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
												              # 2 or 3 dropdown menus to select axes, depending on selected graph mode (2D or 3D) 
												              conditionalPanel("input.rawplottype == 1",
												                               selectInput("xaxis", label = "X axis",
												                                           choices = list("m/z", "RetentionTime", "DriftTime"),
												                                           selected = "RetentionTime"),
												                               selectInput("yaxis", label = "Y axis",
												                                           choices = list("m/z", "RetentionTime", "DriftTime"),
												                                           selected = "m/z")
												              ),
												              conditionalPanel("input.rawplottype == 2",
												                               selectInput("xaxis", label = "X axis",
												                                           choices = list("m/z", "RetentionTime", "DriftTime"),
												                                           selected = "RetentionTime"),
												                               selectInput("yaxis", label = "Y axis",
												                                           choices = list("m/z", "RetentionTime", "DriftTime"),
												                                           selected = "m/z"),
												                               selectInput("zaxis", label = "Z axis",
												                                           choices = list("m/z", "RetentionTime", "DriftTime"),
												                                           selected = "DriftTime")
												              ),
												              uiOutput("rawsampleList"),
												              hr()
												          ),
												          
												          #jqui_resizable(
												            box(
												            title = "Plot",
												            width = 9,
												            height = "100%",
												            status = "primary",
												            conditionalPanel("input.rawplottype == 1",
												                             jqui_resizable(plotlyOutput("rawPlotly", height="100%"))
												            ),
												            conditionalPanel("input.rawplottype == 2",
												                             plotlyOutput("rawPlotly3D", height = 500)
												                             
												            )
												          )  # end box
												          #)  # end jqui_resizable
												        )
												),
												
												
                        #Fourth tab-content
												
												tabItem(tabName = "stat",
												        fluidRow(
												          box(width = 3,
												              title = "Statistics",
												              status = "primary",
												              collapsible = TRUE,
												              selectInput("statplottype", label = h4("Plot type"),
												                          choices = list("Symbols" = 1, "Plotly" = 2),
												                          selected = 2),
												              selectInput("xaxis", label = h4("X axis"),
												                          choices = list("m/z", "RetentionTime", "DriftTime"),
												                          selected = "RetentionTime"),
												              selectInput("yaxis", label = h4("Y axis"),
												                          choices = list("m/z", "RetentionTime", "DriftTime"),
												                          selected = "m/z"),
												              uiOutput("statsampleList"),
												              hr(),
												              actionButton("statplot", "New plot")
												          ),
												          
												          
												          box(
												            title = "Plot",
												            width = 9,
												            status = "primary",
												            conditionalPanel("input.statplottype == 1",
												                             plotOutput("statPlot", height = 500)
												            ),
												            conditionalPanel("input.statplottype == 2",
												                             plotlyOutput("statPlotly", height = 500)
												                             
												            )
												          )
												        )
												),
												

                        # Fifth tab content
                        tabItem(tabName = "kendrickplot",
                                fluidRow(
                                  box(width = 3,
                                      title = "Kendrick Plot",
                                      #Color of the head of the box (primary=Blue,success=Green,info=Blue,warning=Orange,danger=Red)
                                      status = "primary",
                                      # solidHeader = TRUE,
                                      collapsible = TRUE,
                                      selectInput("plottype", label = h4("Plot type"),
                                                  choices = list("Classic" = 1, "Plotly" = 2),
                                                  selected = 2),
                                      textInput("ratiogroup", label = h4("Formula used as Kendrick reference"), value = "Enter formula..."),
                                      uiOutput("sampleList"),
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
                        )
                      )
                    )
)
