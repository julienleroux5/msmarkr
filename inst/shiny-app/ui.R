#
# ui.R — MarkerTable Shiny Application
#
# Libraries, modules, and helper functions are loaded via global.R.
# To launch: msmarkr::run_markertable_app()
#

# Define UI
ui <- dashboardPage(skin = "blue",
                    header = dashboardHeader(
                      title = dashboardBrand(
                        title = "Markers app",
                        color = "white",
                        image = "logo.svg",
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
												  # menuSubItem("Van Krevelen Plot", tabName = "vankrevelenplot", icon = icon("chart-bar"))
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
                      menuItem("Degradation Products", tabName = "degradation", icon = icon("vial")),
                      menuItem("PFAS screening", tabName = "pfas", icon = icon("filter"))
                      ),
						tags$div(
						  tags$p("v0.9.2", style="position:relative;padding-left:10%;color:#b8c7ce"),
						  style = "position:fixed;bottom:0;width:230px"
						        )

                    ),
                    
                    ## Body content
                    dashboardBody(
                      tags$head(tags$script(src="jstree.js")),
                      tags$link(rel = "stylesheet", type = "text/css", href = "style.min.css"),
                      
                      
                      useShinyjs(),
                      extendShinyjs(script = "auth.js", functions = c("getToken", "useToken")),
                      extendShinyjs(script = "explorer.js", functions = c("loadFolders", "loadSamples", "loadComponents", "loadSpectra", "loadChrom", "loadChromData")),
                      extendShinyjs(script = "dtccsconversion.js", functions = c("convertDt")),
                      # clickable valueBox inspired from https://stackoverflow.com/questions/37169039/direct-link-to-tabitem-with-r-shiny-dashboard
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
                        # First tab content: welcome page
                        tabItem(tabName = "welcome",
                                fluidRow(
                                  box(
                                    title = "Welcome to the marker app",
                                    width = 12,
                                    status = "primary",
                                    p("This application takes a list of markers exported from Unifi or patRoon and allows their visualization and statistical analyses. It uses the", em("data.table"), "package for fast computing."),
                                    p(strong("Tables of markers"), "can be modified (e.g., filtered, normalized or substracted) and", strong("saved in the memory"), "for further processing in the app, or ", strong("exported as .csv files.")),
                                    p("If available, the app can be connected to the Unifi API to retrieve CCS values by conversion of the Drift Time values."),
                                    p(strong("Figures"), "can be saved as ", strong(".png files"), "directly with the plotly option in the legend, or exported as ", strong(".svg files"), "for further editing in a vector drawing software."),
                                    p("Results of ", strong("statistical analyses"), "(PCA, OPLS-DA) can be exported as ", strong(".RDS files"), "to import them later in R for further visualization or processing."),
                                    br(),
                                    a(
                                      valueBox("Start", "Load some data!", icon = icon("download"), color = "lightblue")
                                      , onclick = "openTab('inputrawdata')", href="#")
                                  )
                                )
                        ),
                        # second tab: importation of raw marker table
                        tabItem(tabName = "inputrawdata",
                                fluidRow(
                                  box(
                                    title = "Upload marker table",
                                    width = 12,
                                    status = "primary",
                                    collapsible = TRUE,
                                    "Input marker table must be either:", br(),
                                    tags$ul(
                                      tags$li("a CSV file exported from UNIFI. It should contain:"),
                                      tags$ul(
                                        tags$li("as columns: names of samples, group ID of samples, and names (ID) of all markers"),
                                        tags$li("as lines: m/z, RetentionTime, DriftTime, Comment, and intensity values of each marker for each sample. CCS values can also be present if exported previously from the app.")
                                      ),br(),
                                      tags$p("Ideally, the groupID column should contain names of samples to group ",tags$i("replicates")," of a given sample."),  br(),
                                      tags$li("an RDS file exported from a featureGroups object (S4) created in R with the patRoon package. It should contain:"),

                                      tags$ul(
                                        tags$li("a ",tags$i("groups")," slot containing intensity values of each marker for each sample"),
                                        tags$li("an ",tags$i("analysisInfo")," slot containing sample names (\"analysis\") and group IDs (\"group\")"),
                                        tags$li("a ",tags$i("groupInfo")," slot containing m/z (\"mzs\") and Retention time (\"rts\") values of all markers")
                                      ),
                                      br(),
                                      tags$li("a feature list exported from MZmine as a CSV file.")
                                    ),
																		"Choose the type of marker table file you want to upload:",br(),
																		selectInput("dataType", label = "Data type",
																		            choices = list("UNIFI CSV file" = 1, "MZmine CSV features list" = 2, "patRoon RDS file" = 3, "demo dataset" = 4),
																		            selected = 1),
																		conditionalPanel("input.dataType == 1",
																		                 fileInput("file0", "Choose CSV File",
																		                           accept = c("text/csv",
																		                                      "text/comma-separated-values,text/plain",
																		                                      ".csv"))
																		                 ),
                                                                                         conditionalPanel("input.dataType == 2",
                                                                                         fileInput("file1", "Choose CSV File",
                                                                                                   accept = c("text/csv",
                                                                                                              "text/comma-separated-values,text/plain",
                                                                                                              ".csv"))
                                                                                     ),
																		conditionalPanel("input.dataType == 3",
																		                 fileInput("file2", "Choose featureGroups RDS File",
																		                           accept = c("text/rds",
																		                                      "text/rds",
																		                                      ".rds")),
																		                 fileInput("file3", "Choose formulas RDS File",
																		                           accept = c("text/rds",
																		                                      "text/rds",
																		                                      ".rds"))
																		                  )

                                  ),
                                  box(
                                    title = "Information about imported marker table",
                                    width = 12,
                                    collapsible = TRUE,
                                    "Name:", textOutput("mtname", inline = T), br(),
                                    "Number of markers:", textOutput("markernumber"),
                                    "Number of samples:", textOutput("samplenumber"),
                                    br(),
                                    infoBoxOutput("importationInfobox")
                                  )
                                )
                        ),
                        #Third tab-content: Export marker table to 3 tsv files in zip file to further import to Workflow4metabolomics platform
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
												#Third tab-content: Connect to UNIFI API to retrieve MS spectrum of markers
												tabItem(tabName = "unificonnect",
													fluidRow(
														box(width = 12,
																title = "Connect to UNIFI API to retrieve MS spectra of markers",
																status = "primary",	
                                selectInput(
                                  "connection_profile",
                                  label = strong("Connection profile"),
                                  choices = setNames(
                                    seq_along(unifi_connections),
                                    sapply(unifi_connections, `[[`, "name")
                                  ),
                                  selected = 1
                                ),
                                uiOutput("profile_description"),
                                hr(),

                                p("The UNIFI API must be installed. Create a client ID with:"),
                                tags$ul(
                                  tags$li("Client ID : simplefolder"),
                                  tags$li("Response type : token"),
                                  tags$li("Scope : unifi"),
                                  tags$li("State : 1234")
                                ),

                                uiOutput("ssh_section"),

                                uiOutput("dynamic_serverurl"),
                                uiOutput("dynamic_authorizationurl"),
              #  conditionalPanel("input.unifi_platform==1",
							# 	p("Please enter the IP address of the UNIFI computer or server :"),
							# 	textInput("serverurl", label = "Server URL", value = "localhost:50034/unifi/v1", placeholder = "localhost:50034/unifi/v1"),
							# 	textInput("authorizationurl", label = "Authorization URL", value = "http://localhost:50333/identity/connect/authorize", placeholder = "http://localhost:50333/identity/connect/authorize"),
							# 	textInput("unifiuser", label = "Unifi username", value = "administrator", placeholder = "administrator"),
							# 	textInput("unifipwd", label = "Unifi password", value = "administrator", placeholder = "administrator")
              # ),
              #   conditionalPanel("input.unifi_platform==2",
              #   p("Please enter the IP address of the UNIFI computer or server :"),
							# 	textInput("serverurl", label = "Server URL", value = "https://localhost:48505/unifi/v1", placeholder = "https://localhost:48505/unifi/v1"),
							# 	textInput("authorizationurl", label = "Authorization URL", value = "https://localhost:48333/connect/token", placeholder = "https://localhost:48333/connect/token"),
							textInput("unifiuser", label = "Unifi username", value = "administrator", placeholder = "administrator"),
								textInput("unifipwd", label = "Unifi password", value = "administrator", placeholder = "administrator"),
              #),

								#actionButton("connecttounifi", "Connect to UNIFI API"),
								#actionButton("usetoken", "Use token"),


                                actionButton("connecttounifi", "Connect", class = "btn-primary"),
                                br(), br(),
                                infoBoxOutput("connectionInfobox"),
                                htmlOutput("authed", inline = T),
                                p(strong("Click on the following button to load folders available in Unifi")), p("Once the list of folders is displayed, select the folder containing the Analysis related to the marker table that was loaded in the Input raw data panel"),
								actionButton("loadfolders", "Load Folders"),
								jstreeOutput("jstreefolders"),
								htmlOutput("folders"),
                                p(strong("Select the Analysis related to the loaded marker table in the following table")),
                                p("Once selected, the app will verify that the Analysis and the marker table match (number of samples and sample names)"),
                                dataTableOutput("analysis_datatable"),
                                actionButton("analysis_resetSelection", "Reset selection"),
                                br(), br(),
                                htmlOutput("selAnalysisBef", inline = T),
                                verbatimTextOutput("selAnalysis"),
                                # dataTableOutput("samples_list"),
                                # verbatimTextOutput("samples_names"),
                                htmlOutput("analysisCheck"),
                                dataTableOutput("samples_list"),
                                htmlOutput("selSampleBef"),
                                htmlOutput("ccsAdded", inline = T)

															) #end box
														), # end fluidrow

														fluidRow(
															box(width = 12,
																title     = "Retrieve MS Spectra",
																status    = "info",
																collapsible = TRUE,
																# Save / reload
																fluidRow(
																	column(6,
																		strong("Load previously retrieved spectra"), br(),
																		fileInput("reload_spectra_file", label = NULL, accept = ".rds",
																			placeholder = "Select .rds file"),
																		actionButton("reload_spectra", "Load from file", icon = icon("upload"))
																	),
																	column(6,
																		uiOutput("spectra_save_section")
																	)
																),
																hr(),
																fluidRow(
																	column(4,
																		radioButtons("spectra_aggregation", strong("Aggregation"),
																			choices  = c("Best sample per marker (fastest)" = "max_sample",
																			"Mean across all samples"           = "mean"),
																			selected = "max_sample")
																	),
																	column(4,
																		radioButtons("spectra_source", strong("Data source"),
																			choices  = c("UNIFI API"           = "api",
																			"Local Parquet files"  = "parquet"),
																			selected = "api")
																	),
																	column(4,
																		conditionalPanel("input.spectra_source == 'parquet'",
																			textInput("parquet_dir", "Parquet directory", placeholder = "/path/to/parquet/"),
																			radioButtons("parquet_engine", "Engine",
																				choices  = c("Auto (recommended)" = "auto",
																				"DuckDB (fastest)"   = "duckdb",
																				"Arrow"              = "arrow"),
																				selected = "auto", inline = TRUE)
																		)
																	)
																),
																actionButton("retrieve_spectra", "Retrieve Spectra",
																	class = "btn-primary", icon = icon("database")),
																br(), br(),
																uiOutput("spectra_status"),
																br(),
																box(width = 12, title = "Advanced options",
																	collapsible = TRUE, collapsed = TRUE, status = "secondary",
																	fluidRow(
																		column(4,
																			strong("Tolerances & IMS"), br(),
																			numericInput("spectra_rt_tolerance", "RT tolerance (min)", 0.05, min = 0, step = 0.01),
																			numericInput("spectra_dt_tolerance", "DT tolerance (bins)", 1, min = 0, step = 1),
																			checkboxInput("spectra_use_ims",       "Apply IMS filtering", TRUE),
																			checkboxInput("spectra_combine_scans", "Combine scans within RT window", TRUE),
																			checkboxInput("spectra_combine_bins",  "Combine DT bins", FALSE)
																		),
																		column(4,
																			strong("Centroiding"), br(),
																			checkboxInput("spectra_centroid", "Centroid spectra", FALSE),
																			conditionalPanel("input.spectra_centroid == true",
																				numericInput("spectra_mz_window", "m/z window (Da)", 0.01, min = 0, step = 0.001)
																			),
																			br(), strong("Cache"), br(),
																			selectInput("spectra_cache_mode", "Cache mode",
																				choices  = c("Load and save" = "both", "Save only" = "save",
																				"Load only"     = "load", "Disabled"   = "none"),
																				selected = "both"),
																			textInput("spectra_cache_file", "Cache file", value = "arcMS_spectra_cache.sqlite")
																		),
																		column(4,
																			strong("Parallelism"), br(),
																			checkboxInput("spectra_parallel", "Parallel retrieval", FALSE),
																			conditionalPanel("input.spectra_parallel == true",
																				numericInput("spectra_n_workers", "Workers", 4, min = 1, step = 1)
																			),
																			numericInput("spectra_n_api_workers", "API workers (0 = auto)", 0, min = 0, step = 1),
																			br(), strong("Scope"), br(),
																			selectizeInput("spectra_markers", "Restrict to markers",
																				choices = NULL, multiple = TRUE,
																				options = list(placeholder = "All markers")),
																			selectizeInput("spectra_samples_scope", "Restrict to samples",
																				choices = NULL, multiple = TRUE,
																				options = list(placeholder = "All samples"))
																		)
																	)
																)
															)
														),

														fluidRow(
															uiOutput("spectra_results_box")
														)
													),
												#Fourth tab-content: preprocess
												tabItem(tabName = "preprocess",
												        fluidRow(
												          box(width = 12,
												              title = "Replicate filtration",
												              status = "primary",
                                                              collapsible = T,
												              p("For each GroupID (e.g. group of replicate injections of a sample), markers with missing intensity values (i.e. with at least one 0 value) are identified and all intensity values are replaced by a value chosen by the user (menu below). Markers with NULL values in all samples are removed."),
												              p("Missing values can be replaced by 0 (NULL), by an equivalent to the limit of detection (Min value (LD)) or by a defined intensity threshold (Intensity threshold)"),
												              selectInput("Missingvaluetype", label = "Missing value type",
												                          choices = list("NULL" = 1, "Min value (LD)" = 2, "Area threshold" = 3),
												                          selected = 1),
												              conditionalPanel("input.Missingvaluetype==3",
												                               numericInput("missing_val_threshold", "Enter threshold value",50)),
												              p("Number of markers before filtration:", textOutput("markernumberbefore")),
												              p("Number of markers after filtration:", textOutput("markernumberafter")),br(),
                                      p(strong("Download the filtered marker table as a CSV file compatible with reimportation in the app, or save it to the memory for further processing")),
                                      p("Once saved into the memory, the filtered marker table can be selected in the ", em("Available marker tables"), " panel"),
                                      downloadMtButton("filteredreplicates","Download as csv file"),
                                      saveMtButton("Filtered markertable", "Save markertable in memory"),
                                      htmlOutput("Filtered markertable-savemt", inline = T)
                                  ),
                                  box(width = 12,
                                      title = "Blank substraction",
                                      status = "primary",
                                      collapsible = T,
                                      p("Blank substraction by removing all markers present in blank samples."),
                                      uiOutput("blankSamplesSelection"),
                                      p("Number of markers before substraction:", textOutput("markernumberbeforesub")),
                                      p("Number of markers after substraction:", textOutput("markernumberaftersub")),br(),
                                      downloadMtButton("substracted","Download as csv file"),
                                      saveMtButton("Blank-substracted markertable", "Save markertable in memory"),
                                      htmlOutput("Blank-substracted markertable-savemt", inline = T)
												          ),
                                                          box(width = 12,
												              title = "Markertable modifications",
												              status = "primary",
                                                              collapsible = T,
                                                              h4("Sample selection"),
                                                              uiOutput("sampleselection"),
                                                              h4("Filtration by intensity"),
                                                              p("Remove all markers with intensities lower than a specific intensity value"),
                                                              numericInput("filtration_threshold", "Enter threshold value", 10000),
                                                              p("Number of markers before filtration:", textOutput("markernumberbeforefiltration")),
												              p("Number of markers after filtration:", textOutput("markernumberafterfiltration")),br(),
                                                              downloadMtButton("modified","Download as csv file"),
                                                              saveMtButton("Modified markertable", "Save markertable in memory"),
                                                              htmlOutput("Modified markertable-savemt", inline = T)
                                                  ),
                                                  box(width = 12,
                                                      status = "primary",
                                                      title = "Normalization",
                                                      collapsible = T,
                                                      p("Normalize intensities of markers between samples."),
                                                      p("Two methods can be used:"),
                                                      tags$ul(
                                                        tags$li("normalization by dividing all intensities by the intensity of an internal standard in each sample"),
                                                        tags$li("normalization by dividing all intensities by the total intensity (sum of intensities of all markers) of each sample")
                                            ),
                                                      selectInput("normalizationmethod", label = "Normalization method",
                                                                  choices = list("Internal standard" = 1, "Total intensity" = 2),
                                                                  selected = 1),
                                                      conditionalPanel("input.normalizationmethod==1",
                                                           textInput("normalizationisid", label = "ID of internal standard", value = "e.g. 415.14532_8.640_6.38")),

                                                           downloadMtButton("normalized","Download as csv file"),
                                                           saveMtButton("Normalized markertable", "Save markertable in memory"),
                                                           htmlOutput("Normalized markertable-savemt", inline = T)
												        )
				)							),
												# tabItem(tabName = "missingvalues",
												#         fluidRow(
												#           box(width = 12,
												#               title = "Fill missing values",
												#               status = "primary",
												#               p("Make triplicates to zero when at least one zero among triplicates"),
												#               p("For each marker, fill all zero values with the minimum value of the marker"),
												#               actionButton("missingvaluesbutton", "Process")
												#           )
												#         )
												# ),

												#Fifth tab-content: list of available marker tables
                                                                                                                                                                                                                                          tabItem(tabName = "markertables",
                                                                                                                                                                                                                                                            fluidRow(
                                                      box(width = 3,
                                                                        title = "Marker tables available in memory",
                                                                        status = "primary",
                                                                        "Please select a marker table to be used in all following steps :",
                                                                        selectInput("availablemarkertables", label = "Available Marker Tables",
                                                                        choices = NULL
                                                                    ),
                                                                    downloadRdsButton("availableMT", "Download selected table as RDS")
                                                      ),
                                                      box(width = 9,
                                                                        title = "Information about the selected marker table",
                                                                        status = "primary",
                                                                        collapsible = T,
                                                                        "Name of imported raw marker table:", textOutput("mt_mtname", inline = T), br(),
                                                                        "Process steps performed:", textOutput("mt_mtprocess", inline = T), br(),
                                                                        "Number of markers:", textOutput("mt_markernumber"),
                                                                        "Number of samples:", textOutput("mt_samplenumber"),
                                                                        "Sample metadata (values can be edited in the table):",
                                                                        htmlOutput("groupIDCheckMessage", inline = T), htmlOutput("groupIDCheckButton", inline = T), DTOutput("mt_samplemetadata")
                                                      ),
                                                      box(width = 12,
                                                        title = "Reorder samples",
                                                        status = "primary",
                                                        collapsible = T,
                                                        collapsed = T,
                                                        p("Drag and drop sample names to change their order, then click Apply."),
                                                        uiOutput("sample_ranklist_ui"),
                                                        actionButton("apply_sample_order", "Apply sample order", class = "btn-primary btn-sm"),
                                                        actionButton("reset_sample_order", "Reset order", class = "btn-default btn-sm")
                                                      ),
                                                      box(width = 12,
                                                                        title = "Marker table",
                                                                        dataTableOutput("mt_datatable"),
                                                                        actionButton("mt_resetSelection", "Reset selection"),
                                  										downloadMtButton("available","Download as csv file compatible with reimportation")
                                                                        ),
                                                      box(width = 12,
                                                                        title = "Selected marker(s) - Summary plot",
                                                                        p("Select rows in the table above"),
                                                                        jqui_resizable(plotlyOutput("mt_selectedMarkerPlot"))
                                                           ),
                                                       box(width = 12,
                                                                         title = "Selected marker - MS spectra",
                                                                         textOutput("mt_selectedMarkerMSPlot"),
                                                                         dataTableOutput("components_list"),
                                                                         plotlyOutput("mt_selectedMarkerMSPlotlyLow")

                                                            )

                                                                                                                                                                                                                                                            )

                                                                                                                                                                                                                                          ),
												#Sixth tab-content: various plots

												tabItem(tabName = "rawplot",
												        fluidRow(
                                                            column(
                                                                width=3,
												          box(width = 12,
												              title = "Raw Plot",
												              status = "primary",
												              collapsible = TRUE,
												              selectInput("rawplottype", label = "Plot type",
												                          choices = list("2D" = 1, "3D" = 2),
												                          selected = 1),
												              sliderInput("intensitythreshold", "Marker intensity threshold", min = 0, max = 10000,
												                          value = 0, step = 0.1, round = 0),
												              numericInput("intensity_threshold_num", "Marker intensity threshold (manual value)", value = 0),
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
                                      checkboxGroupInput("Samples", "Select sample(s)", c("Samples"),selected=c("Samples")),
												              hr()
												          )
                                                      ),
                                                      column(
                                                          width = 9,

												          box(
												            title = "Markers plot",
												            width = 12,
												            height = "100%",
												            status = "primary",
												            conditionalPanel("input.rawplottype == 1",
												                             jqui_resizable(plotlyOutput("rawPlotly", height="100%")),
												                             downloadSvgButton("raw2Dplot", "Download plot as svg (vector format)")
												            ),
												            conditionalPanel("input.rawplottype == 2",
												                             jqui_resizable(plotlyOutput("rawPlotly3D", height="100%"))

												            )
                                                           ),  # end box
                                                           box(
                                                             title = "Selected marker(s) table",
                                                             width = 12,
                                                             status = "primary",
                                                             dataTableOutput("rawSelectedMarkerTable"),
                                                             actionButton("raw_resetSelection", "Reset selection"),
                                                             downloadCsvButton("rawSelMarkers", "Download table as csv file"),
                                                             saveMtButton("Selected markers from raw plot", "Save markertable in memory"),
                                                             htmlOutput("Selected markers from raw plot-savemt", inline = T)
                                                           ),
                                                          box(title = "Selected marker(s)",
                                                             width = 12,
                                                             p("Select (click) a marker in the plot above"),
                                                             jqui_resizable(plotlyOutput("rawSelectedMarkerPlot"))
                                                               )
                                                           ) # end column
                                                           ) # end fluidRow
												),

                        tabItem(tabName = "kendrickplot",
                                fluidRow(
                                    column(
                                        width = 3,
                                          box(width = 12,
                                              title = "Kendrick Plot",
                                              #Color of the head of the box (primary=Blue,success=Green,info=Blue,warning=Orange,danger=Red)
                                              status = "primary",
                                              # solidHeader = TRUE,
                                              collapsible = TRUE,
                                              #selectInput("plottype", label = "Plot type",
                                              #            choices = list("Classic" = 1, "Plotly" = 2),
                                              #            selected = 2),
                                              textInput("ratiogroup", label = "Formula used as Kendrick reference", value = "CH2"),
                                              p("Kendrick mass:", textOutput("kendrickmass", inline=T)),
                                              sliderInput("kendrick_threshold", label="Marker intensity threshold", min = 0, max = 10000,
        												                          value = 0, step = 0.1, round = 0),
                                              numericInput("kendrick_threshold_num", "Marker intensity threshold (manual value)", value = 0),
                                              sliderInput("kendrick_bubblesize", "Sizes of markers", min = 0, max = 100, value = c(1,50), step = 1, round = 0),
                                              checkboxGroupInput("kendrickSamples", "Select sample(s)", c("Samples"),selected=c("Samples")),
                                              hr()
                                             # actionButton("calculbutton", label = "Calculate and Plot")
                                          )
                                      ),
                                      column(
                                          width = 9,
                                          box(
                                            title = "Kendrick plot",
                                            width = 12,
                                            status = "primary",
                                            jqui_resizable(plotlyOutput("kendrickPlot", height="100%")),
                                            downloadSvgButton("kendrickplot", "Download plot as svg (vector format)")
                                          ),
                                          box(
                                            title = "Selected marker(s) table",
                                            width = 12,
                                            status = "primary",
                                            dataTableOutput("kendrickSelectedMarkerTable"),
                                            actionButton("kendrick_resetSelection", "Reset selection"),
                                            downloadCsvButton("kendrickSelMarkers", "Download table as csv file"),
                                            saveMtButton("Selected markers from Kendrick plot", "Save markertable in memory"),
                                            htmlOutput("Selected markers from Kendrick plot-savemt", inline = T)
                                          ),
                                          box(title = "Selected marker(s)",
                                             width = 12,
                                             p("Select (click) a marker in the plot above"),
                                             jqui_resizable(plotlyOutput("kendrickSelectedMarkerPlot"))
                                          )
                                      )
                                )
                        ),


								tabItem(tabName = "vankrevelenplot",
								        fluidRow(
                                            column(
                                                width = 3,
        								          box(width=12,
        								              title = "Van Krevelen plot",
        								              status = "primary",
        								              selectInput("xratio", label = "Ratio for x axis",
        								                          choices = list("O/C" = 1, "H/C" = 2, "N/C" = 3),
        								                          selected = 1),
        								              selectInput("yratio", label = "Ratio for y axis",
        								                          choices = list("O/C" = 1, "H/C" = 2, "N/C" = 3),
        								                          selected = 2),
        								              checkboxGroupInput("vanKrevelenSamples", "Select sample(s)", c("Samples"),selected=c("Samples"))
        								              )
                                                  ),
                                                  column(
                                                      width = 9,
            								          box(width=12,
            								              title = "Van Krevelen plot",
            								              status= "primary",
            								              collapsible = T)
                                                  )
								        )
								        ),
								# summary statistics
								tabItem(tabName = "basicstats",
								        fluidRow(
                                            column(
                                                width = 3,
        								          box(width=12,
        								              title = "Summary statistics",
        								              status="primary",
        								              checkboxGroupInput("basicStatsSamples", "Select sample(s)", c("Samples"),selected=c("Samples"))
        								          )
                                              ),
                                            column(
                                               width = 9,
        								          box(width = 12,
        								              title = "Number and total intensity of markers per sample",
        								              status = "primary",
                                                                                                              collapsible = T,
                                                                                                              selectInput("summary_graphchoice", label = "Pick one choice",
                                                                                                                        choices = list("Number of markers" = 1, "Total intensity of markers" = 2)
                                                                                                                        ),
                                                                                                            sliderInput("basic_intensitythreshold", "Marker intensity range", min = 0, max = 10000, value = c(0,10000), step = 0.1, round = 0),
                                                                                                              conditionalPanel("input.summary_graphchoice == 1",
                                                                                                                          dataTableOutput("markernumbersinsamples"), hr(),
               								              p("The number of markers displayed in the bar plot is the average number for the sample's replicates (defined by GroupID):"),
               								              jqui_resizable(plotlyOutput("MarkersbySample", height = 500)),
                                            downloadSvgButton("markersNbPlot", "Download plot as svg (vector format)"),
                                                                                                                 ),
                                                                                                              conditionalPanel("input.summary_graphchoice == 2",
                                                                                                                       dataTableOutput("totalintensityinsamples"), hr(),
                                                                                                                       p("The total intensity of markers displayed in the bar plot is the average number for the sample's replicates (defined by GroupID):"),
                                                                                                                       jqui_resizable(plotlyOutput("totalIntensityBySample", height = 500)), downloadSvgButton("markersIntensityPlot", "Download plot as svg (vector format)"),
                                                                                                            )

        								          ),
        								          box(width = 12,
        								              title = "Properties of markers",
        								              status = "primary",
        								              collapsible = T,
                                                      h4("Mean values"),
        								              tableOutput("average"),
                                                      h4("Median values"),
                                                      tableOutput("median")
        								          ),
        								          box(width = 12,
        								              title = "Properties of markers - Distribution",
        								              status = "primary",
        								              collapsible = T,
        								              selectInput("distributionaxis", label = "Distribution type",
        								                          choices = list("m/z" = 1, "Retention Time" = 2, "Drift Time" = 3, "Markers' Area"= 4),
        								                          selected = 1),
        								              jqui_resizable(plotlyOutput("distribution", height = 500))
        								              )
                                                  )
								          )
								        ),
                                        # group comparisons
								tabItem(tabName = "comparison",
								        fluidRow(
                                            column(
                                                width = 3,
                                                box(width=12,
    								              title = "Group Comparison",
    								              selectInput("Graphtype", label = "Comparison plot type",
    								                          choices = list("Venn diagram" = 1, "Euler diagram" = 2, "Upset diagram" = 3),
    								                          selected = 1),
    								              numericInput("comp_intensitythreshold", "Marker intensity threshold", min = 0, max = 50000, value = 0, step = 1),
    								              numericInput("Nbgroups", label = "Choose the number of groups to compare", 2,
    								                           min=2, max=5, step=1),
    								              conditionalPanel("input.Nbgroups==2",
    								                               uiOutput("2compGroupList1"),
    								                               uiOutput("2compGroupList2")),
    								              conditionalPanel("input.Nbgroups==3",
    								                               uiOutput("3compGroupList1"),
    								                               uiOutput("3compGroupList2"),
    								                               uiOutput("3compGroupList3")),
    								              conditionalPanel("input.Nbgroups==4",
    								                               uiOutput("4compGroupList1"),
    								                               uiOutput("4compGroupList2"),
    								                               uiOutput("4compGroupList3"),
    								                               uiOutput("4compGroupList4")),
    								              conditionalPanel("input.Nbgroups==5",
    								                               uiOutput("compGroupList1"),
    								                               uiOutput("compGroupList2"),
    								                               uiOutput("compGroupList3"),
    								                               uiOutput("compGroupList4"),
    								                               uiOutput("compGroupList5")),
      actionButton("compCalculateBtn", "Calculate Group Comparison", class = "btn-primary"),
      p(style = "font-size: 0.8em; color: #666; margin-top: 10px;",
        "Click the button above to perform the group comparison analysis.")
       )
                                         ),
                                          column(
                                              width = 9,
    								          box(width = 12,
    								              title = "Comparison plot",
    								              jqui_resizable(plotOutput("comparisonplot", height = 500)),
                                                  downloadButton("grpcomp_plot", "Download plot as svg (vector format)")
                                              )
                                      ),
                                      # Marker group analysis – full-width row below the plot
                                      fluidRow(
                                        column(
                                          width = 12,
                                          box(
                                            width = 12,
                                            title = "Marker Group Analysis",
                                            status = "primary",
                                            collapsible = TRUE,
                                            
                                        h5("Summary Statistics — All Groups"),
                                            dataTableOutput("grpcomp_summary_stats_table"),
                                            br(),
                                            downloadButton("download_all_summary", "Download all groups summary as CSV"),
                                            hr(),
                                            h5("Detailed View: Markers and Properties"),
                                            uiOutput("marker_group_tabpanels")
                                          )
                                        )
                                      )
                                  ),
                                  ),
                                  # fold change
                                  tabItem(tabName = "foldchange",
                                  fluidRow(
                                      column(
                                          width = 3,
                                          box(width=12,
                                            title = "Fold change analysis",
                                            p("Select two samples or groups of samples to compare the changes in markers intensities (e.g., before/after treatment)."),
                                            uiOutput("fcGroupList1"),
                                            uiOutput("fcGroupList2"),
                                            actionButton("fcCalculateBtn", "Calculate Fold Change", class = "btn-primary"),
                                            br(), br(),
                                            selectInput("fcpropplottype", label = "Type of plot for properties (density or histogram)",
                                                       choices = list("density" = 1, "histogram" = 2),
                                                       selected = 1)
                                        )
                                    ),
                                    column(
                                        width = 9,
                                        box(width = 12,
                                            title = "Fold change results",
                                            p("Number of markers present in at least one group:", textOutput("fcValuesNb", inline = T)),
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
                                            downloadCsvButton("fc_category_stats", "Download category statistics as CSV"),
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

                                # correlations
                                tabItem(tabName = "correlations",
                                        fluidRow(
                                            column(
                                                width = 3,
                                                box(
                                                    width = 12,
                                                    title = "Statistics: correlations between markers",
                                                    status = "primary",
                                                    p("Find correlations between markers."),
                                                    selectInput("pvalue", label = "Select p-value threshold:",
      								                          choices = list(0.05, 0.01, 0.001, 0.0001),
      								                          selected = 1),
                                                          actionButton("corcalcbutton", "Calculate"),
                                                          conditionalPanel("input.corcalcbutton >= 1",
                                                          textOutput('cor_warning')
                                                            )
                                                )
                                            ),
                                            column(
                                                width = 9,
                                                box(
                                                    width = 12,
                                                    status = "primary",
                                                    title = "Marker 1 selection",
                                                    p("Please select a marker (marker 1) in the table and click on the ", tags$i("Calculate")," button in the left column."),
                                                    dataTableOutput("cor_datatable"),
                                                    actionButton("cor_resetSelection", "Reset selection")
                                                ),
                                                box(
                                                    width = 12,
                                                    status = "primary",
                                                    title = "Markers correlated with marker 1",
                                                    p("Please select a marker (marker 2) in the table."),
                                                    withSpinner(dataTableOutput("cor_correlatedMarkerTable")),
                                                    actionButton("cor2_resetSelection", "Reset selection"),
                                                    saveMtButton("Correlated markers", "Save markertable in memory"),
                                                    htmlOutput("Correlated markers-savemt", inline = T)
                                                ),
                                                box(
           								            title = "Marker(s) 2 summary plot",
           								            width = 12,
           								            status = "primary",
           								            jqui_resizable(plotlyOutput("corSelectedMarkerPlot", height = "100%"))
                                                ),
                                                box(
           								            title = "Correlation plot between marker 1 and marker(s) 2",
           								            width = 12,
           								            status = "primary",
           								            jqui_resizable(plotlyOutput("corPlot", height = "100%"))
                                                 )
                                            )
                                  )
                                ),
                        

# PCA

								tabItem(tabName = "pca",
								        fluidRow(
                          column(
                              width = 3,
								          box(width = 12,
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
                                                selected = 1),
                                              actionButton("selectall", label="Select/Deselect all"),
                                              checkboxGroupInput("pcaSamples", "Select sample(s)", c("Samples"),selected=c("Samples")),

								              actionButton("pcacalcbutton", "Calculate and plot"),
                                              htmlOutput("pcasaverds")

								          )
                                      ),
                                      column(
                                          width = 9,
								          box(
								            title = "Principal Component Analysis - Samples plot",
								            width = 12,
								            status = "primary",
								            withSpinner(jqui_resizable(plotlyOutput("pcaIndPlotly", height = "100%"))),
                                            downloadSvgButton("pcaIndPlot", "Download plot as svg (vector format)")
                                        ),
                                        box(
                                        title = "Scree plot",
                                        width = 12,
                                        status = "primary",
                                        withSpinner(jqui_resizable(plotlyOutput("screePlotly", height = "100%"))),
                                        downloadSvgButton("pcaScreePlot", "Download plot as svg (vector format)")
                                        ),
								          box(
								            title = "PCA - Markers plot",
								            width = 12,
								            status = "primary",
                            selectInput("pcamarkerplottype", label = "Type of marker",
                                        choices = list("point" = 1, "proportional to max intensity" = 2),
                                        selected = 1),
								            textOutput("pcatype"),
								            withSpinner(jqui_resizable(plotlyOutput("pcaVarPlotly", height = "100%"))),
                                            downloadSvgButton("pcaVarPlot", "Download plot as svg (vector format)")
								          ),
            box(
                           title = "Selected marker(s) table",
                           width = 12,
                           status = "primary",
                           dataTableOutput("pcaSelectedMarkerTable"),
                           actionButton("pca_resetSelection", "Reset selection"),
                           downloadCsvButton("pcaSelMarkers", "Download table as csv file"),
                           saveMtButton("Selected markers from PCA", "Save markertable in memory"),
                           htmlOutput("Selected markers from PCA-savemt", inline = T)
         ),				          box(
								            title = "Selected marker summary plot",
								            width = 12,
								            status = "primary",
								            jqui_resizable(plotlyOutput("pcaSelectedMarkerPlot")),
                                            downloadSvgButton("pcaSelectedMarkerPlot", "Download plot as svg (vector format)")
                                        )
                                    )
                                    )
                                ), #end tabItem pca

                            tabItem(tabName = "3dpca",
						        fluidRow(
                                  column(
                                      width = 3,
        								          box(width = 12,
        								              title = "Statistics: 3D PCA",
        								              status = "primary",
        								              collapsible = TRUE,
        								              selectInput("xdim3d", label = "Dimension on X axis",
        								                          choices = list(1, 2, 3, 4, 5, 6),
        								                          selected = 1),
        								              selectInput("ydim3d", label = "Dimension on Y axis",
        								                          choices = list(1, 2, 3, 4, 5, 6),
        								                          selected = 2),
                                                      selectInput("zdim3d", label = "Dimension on Z axis",
        								                          choices = list(1, 2, 3, 4, 5, 6),
        								                          selected = 3),
                                                      selectInput("scale3d", label = "Scaling data",
                                                        choices = list("Yes" = TRUE, "No" = FALSE),
                                                        selected = 1),
                                                        sliderInput("pca3dmarkersize", "Points size", min = 0, max = 12, value = 5, step = 1),
                                                      actionButton("selectall3d", label="Select/Deselect all"),
                                                      checkboxGroupInput("pca3dSamples", "Select sample(s)", c("Samples"),selected=c("Samples")),

        								              actionButton("pca3dcalcbutton", "Calculate and plot"),
                                                      htmlOutput("pca3dsaverds")

        								          )
                                              ),
                                              column(width = 9,
                                                  box(
        								            title = "3D Principal Component Analysis - Samples plot",
        								            width = 12,
        								            status = "primary",
        								            withSpinner(jqui_resizable(plotlyOutput("pca3dIndPlotly", height = "100%"))),
                                                    downloadSvgButton("pca3dIndPlot", "Download plot as svg (vector format)")
                                                )
                                            )
                                          ) # end fluidRow

                                          ), #end tabItem pca3D


								tabItem(tabName = "opls",
								        fluidRow(
								          box(width = 12,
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
									              uiOutput("oplsGroupList1")
								              ),

								              #textOutput("selectedGroups"),
								              actionButton("oplscalcbutton", "Calculate and plot"),
                                              htmlOutput("oplssaverds")
								          ),


								          box(
								            title = "Orthogonal Partial Least Square - Discriminant Analysis - Score plot",
								            width = 12,
								            status = "primary",
								            withSpinner(jqui_resizable(plotlyOutput("oplsScorePlotly", height = "100%"))),
                                            downloadSvgButton("oplsScorePlot", "Download plot as svg (vector format)")
								          ),
								          box(
								            title = "Orthogonal Partial Least Square - Discriminant Analysis - S-plot",
								            width = 12,
								            status = "primary",
                                            selectInput("oplsmarkerplottype", label = "Type of marker",
                                                        choices = list("point" = 1, "proportional to max intensity" = 2),
                                                        selected = 1),
								            withSpinner(jqui_resizable(plotlyOutput("oplsSPlotly", height = "100%"))),
                                            downloadSvgButton("oplsSPlot", "Download plot as svg (vector format)")
								          ),
								          box(
								            title = "Selected marker(s) table",
								            width = 12,
								            status = "primary",
								            dataTableOutput("oplsSelectedMarkerTable"),
								            actionButton("opls_resetSelection", "Reset selection"),
                                            downloadCsvButton("oplsSelMarkers", "Download table as csv file"),
                                            saveMtButton("Selected markers from OPLS-DA", "Save markertable in memory"),
                                            htmlOutput("Selected markers from OPLS-DA-savemt", inline = T)
								          ),
								          box(
								            title = "Selected marker summary plot",
								            width = 12,
								            status = "primary",
								            jqui_resizable(plotlyOutput("oplsSelectedMarkerPlot")),
                                            downloadSvgButton("oplsSelectedMarkerPlot", "Download plot as svg (vector format)")
								          )

								          ) # end FluidRow
                                      ), #end tabItem

                                      # Kendrick analysis
                                      tabItem(tabName = "kendrickanalysis",
                                                fluidRow(
                                                    column(
                                                        width = 3,
                                                        box(
                                                            width = 12,
                                                            collapsible = TRUE,
                                                            title = "Kendrick analysis between two samples",
                                                            status = "primary",
                                                            p("This option finds markers with similar Kendrick Mass Defect (KMD) values and separated by a chosen mass (selected atom or group) in two different samples. This can be useful to find couples of precursors/products for a reaction (e.g., hydroxylation, chlorination...)"),
                                                            textInput("ka_ratiogroup", label = "Formula used as Kendrick reference", value = "CH2"),
                                                            selectInput("ka_mode", label = "Mode",
                                                                        choices = list("addition" = 1, "removal" = 2),
                                                                        selected = 1),
                                                            p("Kendrick mass:", textOutput("ka_kendrickmass", inline=T)),
                                                            uiOutput("ka_sample1"),
                                                            uiOutput("ka_sample2"),
                                                            sliderInput("ka_diffthreshold", "Difference threshold (%)", min = 0, max = 100,
                                                                        value = 20, step = 5, round = 0),
                                                                  actionButton("ka_calcbutton", "Calculate")
                                                        )
                                                    ),
                                                    column(
                                                        width = 9,
                                                        box(
                                                            width = 12,
                                                            collapsible = TRUE,
                                                            status = "primary",
                                                            title = "Kendrick analysis results: markers",
                                                            dataTableOutput("ka_datatable"),
                                                            actionButton("ka_resetSelection", "Reset selection"),
                                                            downloadCsvButton("ka_markers", "Download table as csv file")
                                                        ),
                                                        box(
                                                            width = 12,
                                                            collapsible = TRUE,
                                                            status = "primary",
                                                            title = "Kendrick analysis plot",
                                                            withSpinner(jqui_resizable(plotlyOutput("ka_kendrickPlot", height = "100%"))),
                                                            downloadSvgButton("ka_kendrickplot", "Download plot as svg (vector format)")
                                                        )
                                                       )
                                                   ) # end fluidRow
                                               ), # end tabItem
                                              tabItem(tabName = "pfas",
                                                fluidRow(
                                                  column(
                                                    width = 3,
                                                    box(
                                                      width = 12,
                                                      collapsible = TRUE,
                                                      title = "PFAS screening",
                                                      status = "primary",
                                                      radioButtons("pfas_polarity", "Ionization mode",
                                                                   choices = c("Negative" = "negative", "Positive" = "positive"),
                                                                   selected = "negative", inline = TRUE),
                                                      numericInput("pfas_mz_tolerance", "m/z tolerance (ppm)", value = 10, min = 1, max = 100, step = 1),
                                                      numericInput("pfas_ccs_percent", "Total CCS window (%)", value = 2, min = 0, max = 20, step = 0.5),
                                                      numericInput("pfas_pred_ccs_extra", "Predicted CCS extra window", value = 10, min = 0, max = 50, step = 1),
                                                      numericInput("pfas_exp_ccs_extra", "Experimental CCS extra window", value = 0, min = 0, max = 50, step = 1),
                                                      numericInput("pfas_kmd_tolerance", "KMD grouping tolerance", value = 0.001, min = 0.0001, max = 0.1, step = 0.0005),
                                                      sliderInput("pfas_md_range", "Mass defect filter", min = -0.5, max = 0.5, value = c(-0.11, 0.12), step = 0.01),
                                                      hr(),
                                                      p(strong("Sample selection for abundance"), style = "margin-bottom: 4px;"),
                                                      p("Choose which samples contribute to the max abundance used for point sizing in plots. The core matching (m/z, CCS, KMD) is unaffected.",
                                                        style = "font-size: 0.85em; color: #666; margin-bottom: 6px;"),
                                                      uiOutput("pfas_sample_selector"),
                                                      actionButton("pfas_run", "Run PFAS screening", icon = icon("play"), class = "btn-primary")
                                                    ),
                                                    box(
                                                      width = 12,
                                                      collapsible = TRUE,
                                                      collapsed = TRUE,
                                                      title = "Repeating units",
                                                      status = "primary",
                                                      p("Select which repeating units to use for homologous series detection. Units and their enabled status are read from the FluoroMatch CSV; you can override them here.",
                                                        style = "font-size:0.85em; color:#666;"),
                                                      uiOutput("pfas_repeating_units_selector")
                                                    ),
                                                    box(
                                                      width = 12,
                                                      collapsible = TRUE,
                                                      collapsed = TRUE,
                                                      title = "FluoroMatch resource paths",
                                                      status = "primary",
                                                      textOutput("pfas_repeating_units_path"),
                                                      textOutput("pfas_ccs_library_path")
                                                    )
                                                  ),
                                                  column(
                                                    width = 9,
                                                    fluidRow(
                                                      valueBoxOutput("pfas_total_candidates", width = 4),
                                                      valueBoxOutput("pfas_confident_ids", width = 4),
                                                      valueBoxOutput("pfas_series_count", width = 4)
                                                    ),
                                                    box(
                                                      width = 12,
                                                      collapsible = TRUE,
                                                      status = "primary",
                                                      title = "PFAS score overview",
                                                      withSpinner(plotlyOutput("pfas_score_plot")),
                                                      downloadSvgButton("pfas_score_plot", "Download plot as svg (vector format)")
                                                    ),
                                                    box(
                                                      width = 12,
                                                      collapsible = TRUE,
                                                      status = "primary",
                                                      title = "PFAS visualizations",
                                                      tabsetPanel(
                                                        tabPanel("Kendrick mass defect", withSpinner(plotlyOutput("pfas_kmd_plot", height = "650px"))),
                                                        tabPanel("CCS filtering", withSpinner(plotlyOutput("pfas_ccs_plot", height = "650px"))),
                                                        tabPanel("Homologous series", withSpinner(plotlyOutput("pfas_series_plot", height = "650px"))),
                                                        tabPanel("3D m/z · RT · DT/CCS",
                                                                 p("Each point is one marker. Points within a homologous series are connected by lines (ordered by m/z). Z-axis uses CCS when available, drift time otherwise.",
                                                                   style = "font-size:0.85em; color:#888; padding: 6px 12px 0;"),
                                                                 withSpinner(plotlyOutput("pfas_3d_plot", height = "700px"))),
                                                        tabPanel("Kaufmann (eC)",
                                                                 p("Requires a C13 isotope intensity column in the marker table (e.g. from MZmine). UNIFI exports do not include this.",
                                                                   style = "font-size:0.85em; color:#888; padding: 6px 12px 0;"),
                                                                 withSpinner(plotlyOutput("pfas_kaufmann_plot", height = "650px")))
                                                      )
                                                    ),
                                                    box(
                                                      width = 12,
                                                      collapsible = TRUE,
                                                      status = "primary",
                                                      title = "PFAS screening table",
                                                      dataTableOutput("pfas_results"),
                                                      downloadCsvButton("pfas_results", "Download table as csv file")
                                                    )
                                                  )
                                                )
                                        ), # end tabItem
                                        tabItem(tabName = "comparemt",
                                                  fluidRow(
                                                      column(
                                                          width = 12,
                                                          box(width = 12,
                                                          collapsible = TRUE,
                                                          status = "primary",
                                                          title = "Find common markers between two marker tables",
                                                              p("This option is to search for markers from a", em("source"), "table in a ", em("destination"), "table."),
                                                              p("All markers from the ", em("source"), "table will be searched in the", em("destination"), "table, using defined tolerances for rt, m/z and dt parameters."),
                                                              p("Each of the source and destination tables can be either selected from tables available in the app memory or from a CSV file exported from Unifi."),
                                                              hr(),
                                                              h4("Source table"),
                                                              radioButtons("cmt_source_type", label = "Choose between a table available in the app memory or from a CSV file",
                								                           choices = list("Table in app memory" = 1, "Import table from CSV file" = 2),
                								                           selected = 1),
                                                               strong("Please select source table:"),
                                                               br(),br(),
                								              conditionalPanel("input.cmt_source_type == 1",
                								                  uiOutput("cmt_source_table_choice")
                								              ),
                								              conditionalPanel("input.cmt_source_type == 2",
                                                                  fileInput("cmt_fi_source_table", "Choose CSV File",
                                                                                    accept = c("text/csv",
                                                                                               "text/comma-separated-values,text/plain",
                                                                                               ".csv"))
                								              ),
                                                              "Name of marker table:", textOutput("cmt_source_name", inline = T),
                                                              " ; Number of markers:", textOutput("cmt_source_markernumber", inline = T),
                                                              " ; CCS values present in table:",
                                                              textOutput("cmt_source_ccspresence", inline = T),
                                                              hr(),
                                                              h4("Destination table"),
                                                              radioButtons("cmt_destination_type", label = "Choose between a table available in the app memory or from a CSV file",
                								                           choices = list("Table in app memory" = 1, "Import table from CSV file" = 2),
                								                           selected = 1),
                                                               strong("Please select destination table:"),
                                                               br(),br(),
                								              conditionalPanel("input.cmt_destination_type == 1",
                								                  uiOutput("cmt_destination_table_choice")
                								              ),
                								              conditionalPanel("input.cmt_destination_type == 2",
                                                                  fileInput("cmt_fi_destination_table", "Choose CSV File",
                                                                                    accept = c("text/csv",
                                                                                               "text/comma-separated-values,text/plain",
                                                                                               ".csv"))
                								              ),
                                                              "Name of marker table:", textOutput("cmt_destination_name", inline = T),
                                                              " ; Number of markers:", textOutput("cmt_destination_markernumber", inline = T),
                                                              " ; CCS values present in table:",
                                                              textOutput("cmt_destination_ccspresence", inline = T),
                                                              hr(),
                                                              uiOutput("cmt_dt_or_ccs")
                                                          ), # end box 1
                                                      ) # end column
                                                  ), # end fluidRow
                                                  fluidRow(
                                                      column(
                                                          width = 4,
                                                          box(width = 12,
                                                              sliderInput("cmt_rt_tolerance", "RT tolerance", min = 0, max = 10, value = 0.5, step = 0.1, round = 0)
                                                          )
                                                      ),
                                                      column(
                                                          width = 4,
                                                          box(width = 12,
                                                              sliderInput("cmt_mz_tolerance", "m/z tolerance", min = 0, max = 0.1, value = 0.02, step = 0.005, round = 0)
                                                          )
                                                      ),
                                                      column(
                                                          width = 4,
                                                          box(width = 12,
                                                              uiOutput("cmt_dt_or_ccs_slider"),
                                                              tags$style(type="text/css", "#cmt_dt_tolerance-label {color : red;}")
                                                          )
                                                      )
                                                  ), # end fluidRow
                                                  fluidRow(
                                                      column(
                                                          width = 12,
                                                          box(width = 12,
                                                              actionButton("cmt_searchbutton", "Search markers from source in destination table")
                                                          ),

                                                          box(
                                                            title = "Markers from source table found in destination table",
                                                            width = 12,
                                                            withSpinner(dataTableOutput("cmt_found_markers")),
                                                            downloadCsvButton("cmt_common_markers", "Download table as csv file")
                                                      ) # end box 2
                                                  ) # end column
                                              ) # end fluidRow
                                               ), # end tabItem


                                                 # SECTION DEGRADATION PRODUCTS
                        # ============================================
                        tabItem(tabName = "degradation",
                                fluidRow(
                                  column(
                                    width = 3,
                                    box(
                                      width = 12,
                                      title = "Degradation Product Search",
                                      status = "primary",
                                      collapsible = TRUE,
                                      
                                      h4("📊 Comparison Mode"),
                                      radioButtons("deg_comparison_mode",
                                                   label = NULL,
                                                   choices = list(
                                                     "Intra-table (Sample vs Sample)" = 1,
                                                     "Inter-table (Specific Samples)" = 2,
                                                     "Table vs Table (All samples average)" = 3
                                                   ),
                                                   selected = 1),
                                      
                                      hr(),
                                      
                                      conditionalPanel(
                                        "input.deg_comparison_mode == 1",
                                        h4("1. Select Table & Samples"),
                                        
                                        radioButtons("deg_mode1_table_type", 
                                                     label = "Table source:",
                                                     choices = list("From memory" = 1, "Import CSV" = 2),
                                                     selected = 1,
                                                     inline = TRUE),
                                        
                                        conditionalPanel("input.deg_mode1_table_type == 1",
                                                         uiOutput("deg_mode1_table_choice")
                                        ),
                                        conditionalPanel("input.deg_mode1_table_type == 2",
                                                         fileInput("deg_mode1_file", NULL,
                                                                   accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))
                                        ),
                                        
                                        uiOutput("deg_mode1_sample1_choice"),
                                        uiOutput("deg_mode1_sample2_choice"),
                                        
                                        div(
                                          style = "margin-top: 10px;",
                                          uiOutput("deg_mode1_info")
                                        )
                                      ),
                                      
                                      conditionalPanel(
                                        "input.deg_comparison_mode == 2",
                                        h4("1. Select Tables & Samples"),
                                        
                                        strong("Reference Table:"),
                                        radioButtons("deg_mode2_table1_type", 
                                                     label = NULL,
                                                     choices = list("From memory" = 1, "Import CSV" = 2),
                                                     selected = 1,
                                                     inline = TRUE),
                                        
                                        conditionalPanel("input.deg_mode2_table1_type == 1",
                                                         uiOutput("deg_mode2_table1_choice")
                                        ),
                                        conditionalPanel("input.deg_mode2_table1_type == 2",
                                                         fileInput("deg_mode2_file1", NULL,
                                                                   accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))
                                        ),
                                        
                                        uiOutput("deg_mode2_sample1_choice"),
                                        
                                        hr(),
                                        
                                        strong("Comparison Table:"),
                                        radioButtons("deg_mode2_table2_type", 
                                                     label = NULL,
                                                     choices = list("From memory" = 1, "Import CSV" = 2),
                                                     selected = 1,
                                                     inline = TRUE),
                                        
                                        conditionalPanel("input.deg_mode2_table2_type == 1",
                                                         uiOutput("deg_mode2_table2_choice")
                                        ),
                                        conditionalPanel("input.deg_mode2_table2_type == 2",
                                                         fileInput("deg_mode2_file2", NULL,
                                                                   accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))
                                        ),
                                        
                                        uiOutput("deg_mode2_sample2_choice"),
                                        
                                        # ✅ AFFICHAGE STYLÉ MODE 2
                                        div(
                                          style = "margin-top: 10px;",
                                          uiOutput("deg_mode2_info")
                                        )
                                      ),
                                      
                                      # MODE 3: Table vs Table - INCHANGÉ
                                      conditionalPanel(
                                        "input.deg_comparison_mode == 3",
                                        h4("1. Select Tables"),
                                        
                                        strong("Reference Table (Parent Compounds):"),
                                        p("All samples will be averaged.", 
                                          style = "font-size: 0.85em; color: gray; font-style: italic;"),
                                        radioButtons("deg_source_type", 
                                                     label = NULL,
                                                     choices = list("From memory" = 1, "Import CSV" = 2),
                                                     selected = 1,
                                                     inline = TRUE),
                                        
                                        conditionalPanel("input.deg_source_type == 1",
                                                         uiOutput("deg_source_table_choice")
                                        ),
                                        conditionalPanel("input.deg_source_type == 2",
                                                         fileInput("deg_fi_source_table", NULL,
                                                                   accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))
                                        ),
                                        textOutput("deg_source_info"),
                                        
                                        hr(),
                                        
                                        strong("Comparison Table (Search Space):"),
                                        p("All samples will be averaged.", 
                                          style = "font-size: 0.85em; color: gray; font-style: italic;"),
                                        radioButtons("deg_destination_type", 
                                                     label = NULL,
                                                     choices = list("From memory" = 1, "Import CSV" = 2),
                                                     selected = 1,
                                                     inline = TRUE),
                                        
                                        conditionalPanel("input.deg_destination_type == 1",
                                                         uiOutput("deg_destination_table_choice")
                                        ),
                                        conditionalPanel("input.deg_destination_type == 2",
                                                         fileInput("deg_fi_destination_table", NULL,
                                                                   accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv"))
                                        ),
                                        textOutput("deg_destination_info")
                                      ),
                                      
                                      hr(),
                                      
                                      h4("2. Search Parameters"),
                                      numericInput("deg_mass_tolerance", 
                                                   "Mass tolerance (ppm):", 
                                                   value = 10, 
                                                   min = 1, 
                                                   max = 100, 
                                                   step = 1),
                                      
                                      checkboxInput("deg_use_rt_filter", 
                                                    "Enable RT filter (optional)", 
                                                    value = FALSE),
                                      conditionalPanel("input.deg_use_rt_filter == true",
                                                       sliderInput("deg_rt_tolerance",
                                                                   "RT tolerance (± minutes):",
                                                                   min = 0.1,
                                                                   max = 10,
                                                                   value = 2,
                                                                   step = 0.1),
                                                       p("⚡ RT filter is optimized but may slow down search", 
                                                         style = "font-size: 0.85em; color: orange; font-style: italic;")
                                      ),
                                      
                                      hr(),
                                      
                                      h4("3. Filter by Reaction"),
                                      selectInput("deg_family_filter", 
                                                  "Reaction family:",
                                                  choices = c("All families", 
                                                              "Dealkyl group",
                                                              "Oxygen addition",
                                                              "Reaction of carboxylic acid",
                                                              "Reaction of amine",
                                                              "Reaction of nitro/nitroso group",
                                                              "Reaction of halides",
                                                              "Reaction of sulfur",
                                                              "Other reactions"),
                                                  selected = "All families"),
                                      conditionalPanel(
                                        "input.deg_family_filter != 'All families'",
                                        uiOutput("deg_transformation_filter")
                                      ),
                                      
                                      hr(),
                                      
                                      h4("4. Suspect Screening (Optional)"),
                                      checkboxInput("deg_use_suspect_screening", 
                                                    "Enable suspect screening", 
                                                    value = FALSE),
                                      
                                      conditionalPanel(
                                        "input.deg_use_suspect_screening == true",
                                        radioButtons("deg_suspect_mode",
                                                     "Input method:",
                                                     choices = list(
                                                       "Manual entry (comma/space separated)" = 1,
                                                       "Upload CSV file (one mass per line)" = 2
                                                     ),
                                                     selected = 1),
                                        
                                        conditionalPanel(
                                          "input.deg_suspect_mode == 1",
                                          textAreaInput("deg_suspect_mass_manual",
                                                        "Enter suspect masses:",
                                                        placeholder = "e.g., 450.2345, 523.1234, 678.9876",
                                                        rows = 3)
                                        ),
                                        
                                        conditionalPanel(
                                          "input.deg_suspect_mode == 2",
                                          fileInput("deg_suspect_mass_file",
                                                    "Upload CSV with suspect masses:",
                                                    accept = c("text/csv", ".csv"))
                                        ),
                                        
                                        p("💡 Only markers matching these masses will be searched", 
                                          style = "font-size: 0.85em; color: #0073e6; font-style: italic;")
                                      ),
                                      
                                      hr(),
                                      
                                      actionButton("deg_search", "Search Degradation Products", 
                                                   icon = icon("search"),
                                                   class = "btn-primary btn-lg",
                                                   style = "width: 100%;")
                                    )
                                  ),
                                  column(
                                    width = 9,
                                    # Statistics boxes
                                    fluidRow(
                                      valueBoxOutput("deg_total_matches", width = 4),
                                      valueBoxOutput("deg_top_family", width = 4),
                                      valueBoxOutput("deg_avg_error", width = 4)
                                    ),
                                    
                                    # Results table
                                    box(
                                      width = 12,
                                      title = "Degradation Products Found",
                                      status = "primary",
                                      collapsible = TRUE,
                                      withSpinner(dataTableOutput("deg_results_table")),
                                      downloadCsvButton("deg_results", "Download results as CSV")
                                    ),
                                    
                                    # Radar chart seulement si "All families"
                                    conditionalPanel(
                                      "input.deg_family_filter == 'All families'",
                                      box(
                                        width = 12,
                                        title = "Distribution by Reaction Family",
                                        status = "info",
                                        collapsible = TRUE,
                                        plotlyOutput("deg_radar_plot", height = "450px")
                                      )
                                    ),
                                    
                                    # Bar chart avec bouton download CSV
                                    box(
                                      width = 12,
                                      title = "Top Transformations by Count",
                                      status = "info",
                                      collapsible = TRUE,
                                      plotlyOutput("deg_bar_transformations", height = "400px"),
                                      br(),
                                      downloadCsvButton("deg_bar_chart", "Download Top Transformations as CSV")
                                    ),
                                    
                                    # Scatter plot
                                    box(
                                      width = 12,
                                      title = "m/z vs RT: Before → After Transformation",
                                      status = "info",
                                      collapsible = TRUE,
                                      plotlyOutput("deg_scatter_plot", height = "500px")
                                    )
                                  )
                                )
                        ) # end tabItem degradation
                        
                        
                      ) #end tabItems
                    ) #end dashboardBody
) #end dashboardPage
