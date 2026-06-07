#' Visualization functions for marker table data
#'
#' @description Functions for creating various plots including Kendrick plots, fold change plots, and raw data plots.
#'
#' @name visualization
NULL

#' Create Kendrick mass plot
#'
#' @param df Data frame with Kendrick mass data
#' @param threshold Intensity threshold for filtering
#' @param bubblesize Bubble size range
#' @param session Shiny session (optional)
#'
#' @return Plotly scatter plot showing Kendrick mass distribution
#'
#' @export
kendrickPlot <- function(df, threshold, bubblesize, session = NULL) {

  if("DriftTime" %in% colnames(df)) {
    hovertext = paste("RT (min):", df[, RetentionTime], "; m/z:", df[, mz], 
                     "; Drift Time (ms):", df[, DriftTime], "; intensity:", df[, value])
  } else {
    hovertext = paste("RT (min):", df[, RetentionTime], "; m/z:", df[, mz], 
                     "; intensity:", df[, value])
  }

  max <- max(df[, value])
  if(!is.null(session)) {
    updateSliderInput(session, "kendrick_threshold", step = 1, min = 0, max = max)
    updateNumericInput(session, "kendrick_threshold_num", min = 0, max = max)
  }

  p <- plot_ly(type = 'scattergl', mode = "markers", x = ~KMn, y = ~KMD, data = df, 
               size = ~value, fill = ~'', sizes = bubblesize, split = df$variable, 
               key = ~PrimaryId, source = "kendrickselect",
               marker = list(
                 symbol = 'circle',
                 sizemode = 'diameter',
                 opacity = 0.5,
                 line = list(width = 0.5, color = 'rgba(100, 100, 100,0.5)')
               ),
               text = hovertext
             )
  
  p <- plotly::layout(p,
              xaxis = list(title = "Nominal Kendrick Mass"),
              yaxis = list(title = "Kendrick Mass Defect"),
              legend = list(x = 0, y = -0.3, orientation = 'h', itemsizing = 'constant')
            )
  return(p)
}

#' Calculate fold change values between two groups
#'
#' @param mt Marker table data list
#' @param group1 Vector of sample names for group 1
#' @param group2 Vector of sample names for group 2
#'
#' @return Data table with fold change values and classifications
#'
#' @export
fcValuesCalc <- function(mt, group1, group2) {
  datamatrix = cbind(mt[[2]], mt[[1]])
  samplemetadata = mt[[3]]
  
  g1meta = samplemetadata[samplemetadata$SampleName %in% group1, ]
  g1meta$Compgroup = "Group1"
  g2meta = samplemetadata[samplemetadata$SampleName %in% group2, ]
  g2meta$Compgroup = "Group2"
  selmeta = rbind(g1meta, g2meta)

  group <- as.factor(selmeta$Compgroup) # Group factors

  data = datamatrix
  dtIds <- as.data.table(data[, PrimaryId])
  colnames(dtIds) <- "PrimaryId"
  
  # Calculate intensity mean for each marker by group
  for(i in 1:nlevels(group)) {
    samplenames <- selmeta[selmeta[, Compgroup %in% levels(group)[i]], SampleName]
    tdt <- data[, names(data)[names(data) %in% samplenames], with = FALSE]
    tdt[, mean := rowMeans(.SD)]
    dtIds <- cbind(dtIds, tdt$mean)
    names(dtIds)[names(dtIds) == "V2"] <- levels(group)[i]
  }
  
  # Remove markers with 0 intensity in both group
  dtIds = dtIds[Group1 != 0 | Group2 != 0, ]
  
  # Replace zero values by small value
  setDT(dtIds)[Group1 == 0, Group1 := 0.0000000001]
  setDT(dtIds)[Group2 == 0, Group2 := 0.0000000001]
  
  # Calculate fold change values
  dtIds[, fc := Group2/Group1]

  # Add category name for each class
  dtIds = dtIds %>% mutate(fcclass =
                           case_when(fc < 0.2 ~ "eliminated",
                                    fc < 0.5 & fc > 0.2 ~ "decreased",
                                    fc < 2 & fc > 0.5 ~ "consistent",
                                    fc < 5 & fc > 2 ~ "increased",
                                    fc >= 5 ~ "formed")
                           ) %>% mutate(fcclass = fct_relevel(fcclass,
                           "consistent", "eliminated", "decreased",
                           "increased", "formed"))

  return(dtIds)
}

#' Create fold change plot
#'
#' @param t Data table with fold change values
#'
#' @return Plotly bar plot showing fold change distribution
#'
#' @export
fcPlotGen <- function(t) {
  g <- ggplot(t, aes(fcclass, fill = factor(fcclass)))
  ggplotly(g + geom_bar() + geom_text(stat = "count", aes(label = after_stat(count), 
                                                           y = after_stat(count) + 100), 
                                      position = position_dodge(width = 0.9)) + 
            labs(y = "count") + theme_light() + 
            theme(axis.title.x = element_blank(), legend.position = "none") + 
            scale_fill_brewer(palette = "Spectral", direction = -1))
}

#' Create fold change property plot
#'
#' @param fcvalues Fold change values data table
#' @param mt Marker table data list
#' @param var Variable to plot (mz, RetentionTime, etc.)
#' @param type Plot type (1=density, 2=histogram)
#'
#' @return Plotly plot showing property distribution by fold change category
#'
#' @export
fcpropPlot <- function(fcvalues, mt, var, type) {
  # Filter only categories of interest
  fc_filtered <- fcvalues[fcclass %in% c("consistent", "eliminated", "formed"),
                          .(PrimaryId, cat = as.character(fcclass))]

  # Join with marker data
  df <- mt[[2]][fc_filtered, on = "PrimaryId", nomatch = NULL]
  df[, cat := fc_filtered[.SD, cat, on = "PrimaryId"]]

  colors <- c("consistent" = "#00AFBB", "eliminated" = "#E7B800", "formed" = "#FC4E07")

  if (type == 1) {
    # Density plot
    p <- plot_ly()
    for (cat_name in unique(df$cat)) {
      subset_data <- df[cat == cat_name, get(var)]
      if (length(subset_data) > 1) {
        dens <- density(subset_data, na.rm = TRUE)
        mean_val <- mean(subset_data, na.rm = TRUE)
        max_y <- max(dens$y)
        p <- p |> add_lines(x = dens$x, y = dens$y, name = cat_name,
                            line = list(color = colors[cat_name]),
                            fill = "tozeroy", fillcolor = paste0(colors[cat_name], "40"))
        # Vertical line for mean
        p <- p |> add_segments(x = mean_val, xend = mean_val, y = 0, yend = max_y,
                               line = list(color = colors[cat_name], dash = "dash", width = 2),
                               showlegend = FALSE)
      }
    }
    p <- p |> layout(xaxis = list(title = var), yaxis = list(title = "Density"))
  } else {
    bw <- if (var == "RetentionTime") 2 else 50
    p <- plot_ly(df, x = as.formula(paste0("~", var)), color = ~cat,
                 colors = colors, type = "histogram") |>
      layout(barmode = "group", xaxis = list(title = var))
  }

  p
}

#' Create raw data plot
#'
#' @param datamatrix Data matrix with marker intensities
#' @param samplelist Vector of sample names to include
#' @param plottype Type of plot (1=scatter, 2=line)
#' @param xaxis X-axis variable (mz or RetentionTime)
#' @param yaxis Y-axis variable (value or DriftTime)
#'
#' @return Plotly plot showing raw data
#'
#' @export
rawPlot <- function(datamatrix, samplelist, plottype, xaxis, yaxis) {

  if("DriftTime" %in% colnames(datamatrix)) {
    selectedsampledata <- datamatrix[, c("RetentionTime", "mz", "DriftTime", noquote(samplelist)), with = FALSE]
    datastack2 <- melt(selectedsampledata, id = c("RetentionTime", "mz", "DriftTime"))
  } else {
    selectedsampledata <- datamatrix[, c("RetentionTime", "mz", noquote(samplelist)), with = FALSE]
    datastack2 <- melt(selectedsampledata, id = c("RetentionTime", "mz"))
  }

  datastack2 <- datastack2 %>% dplyr::filter(value > 0)
  datastack2 <- as.data.table(datastack2)

  if(xaxis == 1) {
    xvals <- datastack2$mz
    xaxistitle <- "m/z"
  } else {
    xvals <- datastack2$RetentionTime
    xaxistitle <- "Retention Time (min)"
  }

  if(yaxis == 1) {
    yvals <- datastack2$value
    yaxistitle <- "Intensity"
  } else {
    yvals <- datastack2$DriftTime
    yaxistitle <- "Drift Time (ms)"
  }

  if(plottype == 1) {
    plot_type <- "scatter"
    plot_mode <- "markers"
  } else {
    plot_type <- "scatter"
    plot_mode <- "lines"
  }

  p <- plot_ly(alpha = 0.5)
  for (smp in unique(datastack2$variable)) {
    x_smp <- xvals[datastack2$variable == smp]
    y_smp <- yvals[datastack2$variable == smp]
    p <- p %>% add_trace(
      x = x_smp,
      y = y_smp,
      name = as.character(smp),
      type = plot_type,
      mode = plot_mode
    )
  }

  p <- p %>% plotly::layout(
    xaxis = list(title = xaxistitle),
    yaxis = list(title = yaxistitle)
  )
  return(p)
}

#' Create 2D scatter plot with Plotly
#'
#' @param selecteddata Data frame with marker data
#' @param selectedxaxis X-axis variable (mz, RetentionTime, or DriftTime)
#' @param selectedyaxis Y-axis variable (mz, RetentionTime, or DriftTime)
#' @param threshold Intensity threshold for filtering
#' @param bubblesize Bubble size range
#' @param type Plot type (scatter or scattergl)
#' @param session Shiny session (optional)
#'
#' @return Plotly scatter plot
#'
#' @export
plotly2Dscattergl <- function(selecteddata, selectedxaxis, selectedyaxis, threshold, bubblesize, type, session = NULL) {

  require(dplyr)

  # Set x-axis with defensive programming
  if(selectedxaxis == "m/z" || selectedxaxis == "mz"){xaxis <- ~mz; xaxistitle <- "m/z"}
  else if(selectedxaxis == "RetentionTime" || selectedxaxis == "Retention Time"){xaxis <- ~RetentionTime; xaxistitle <- "Retention Time (min)"}
  else if(selectedxaxis == "DriftTime" || selectedxaxis == "Drift Time"){xaxis <- ~DriftTime; xaxistitle <- "Drift Time (ms)"}
  else {stop("Invalid x-axis selection: ", selectedxaxis)}

  # Set y-axis with defensive programming
  if(selectedyaxis == "m/z" || selectedyaxis == "mz"){yaxis <- ~mz; yaxistitle <- "m/z"}
  else if(selectedyaxis == "RetentionTime" || selectedyaxis == "Retention Time"){yaxis <- ~RetentionTime; yaxistitle <- "Retention Time (min)"}
  else if(selectedyaxis == "DriftTime" || selectedyaxis == "Drift Time"){yaxis <- ~DriftTime; yaxistitle <- "Drift Time (ms)"}
  else {stop("Invalid y-axis selection: ", selectedyaxis)}

  # Set hovertext based on available columns
  if("DriftTime" %in% colnames(selecteddata)) {
    hovertext = paste("RT (min):", selecteddata[,RetentionTime], "; m/z:", selecteddata[,mz], "; Drift Time (ms):", selecteddata[,DriftTime], "; intensity:", selecteddata[,value])
  } else {
    hovertext = paste("RT (min):", selecteddata[,RetentionTime], "; m/z:", selecteddata[,mz], "; intensity:", selecteddata[,value])
  }

  # intensities <- selecteddata[, get(noquote(selectedsample))]
  tmax <- max(selecteddata[,value])
  if(!is.null(session)) {
    updateSliderInput(session, "intensitythreshold", step = 1, min = 0, max = tmax)
    updateNumericInput(session, "intensity_threshold_num", min = 0, max = tmax)
  }

# fill = ~'' to avoid error : `line.width` does not currently support multiple values. See https://stackoverflow.com/questions/52692760/spurious-warning-when-mapping-marker-size-in-plotly-r
  p <- plot_ly(selecteddata, type=type, mode="markers", x = xaxis, y = yaxis, size=~value, fill = ~'', split = ~variable, key = ~PrimaryId, source = "rawplotselect",
               #Choosing the range of the bubbles' sizes:
               sizes = bubblesize,
               marker = list(
                 symbol = 'circle',
                 sizemode = 'diameter',
                 opacity = 0.5,
                 line = list(width = 0.5, color = 'rgba(100, 100, 100,0.5)')
                 ),

                 text = hovertext
        )
  p <- layout(p,
                  xaxis=list(title=xaxistitle
                            #,range=c(0,26)
                            ),
                  yaxis = list(title=yaxistitle
                            #,range=c(0,910)
                            ), legend = list(x=0, y=-0.3, orientation = 'h', itemsizing='constant'))

  return(p)
}

#' Create 3D scatter plot with Plotly
#'
#' @param selecteddata Data frame with marker data
#' @param threshold Intensity threshold for filtering
#' @param bubblesize Bubble size range
#' @param session Shiny session (optional)
#'
#' @return Plotly 3D scatter plot
#'
#' @export
plotly3Dscatter <- function(selecteddata, threshold, bubblesize, session = NULL) {

  # selectedsampledata <- sample[, c("RetentionTime", "m/z", "DriftTime", noquote(selectedsample)), with=F]
  # selectedsampledata <- selectedsampledata[apply(selectedsampledata[,noquote(selectedsample), with=F], MARGIN = 1, function(x) any(x > threshold)), ]
  # datastack <- melt(selectedsampledata, id=c("RetentionTime","m/z","DriftTime"))

  # intensities <- selectedsampledata[, get(noquote(selectedsample))]
  tmax <- max(selecteddata[,value])
  if(!is.null(session)) {
    updateSliderInput(session, "intensitythreshold", step = 1, min = 0, max = tmax)
  }

p <- plot_ly(selecteddata, type='scatter3d', mode='markers', x = ~RetentionTime, y = ~mz, z = ~DriftTime, split = ~variable, size = ~value, colors = '#4AC6B7', key = ~PrimaryId, source = "rawplotselect",
             marker = list(symbol = 'circle', sizemode = 'diameter'),
             sizes = bubblesize,
             text = paste("RT (min):", selecteddata[,RetentionTime], "; m/z:", selecteddata[,mz], "; Drift Time (ms):", selecteddata[,DriftTime], "; intensity:", selecteddata[,value])
             ) %>%
  layout(
         scene = list(xaxis = list(title = 'RT (min)',
                                   gridcolor = 'rgb(255, 255, 255)',
                                   zerolinewidth = 1,
                                   ticklen = 5,
                                   gridwidth = 2),
                      yaxis = list(title = 'm/z',
                                   gridcolor = 'rgb(255, 255, 255)',
                                   zerolinewidth = 1,
                                   ticklen = 5,
                                   gridwith = 2),
                      zaxis = list(title = 'Drift Time (ms)',
                                   gridcolor = 'rgb(255, 255, 255)',
                                   zerolinewidth = 1,
                                   ticklen = 5,
                                   gridwith = 2)
                   ),
                   legend = list(x=0, y=-0.3)
  )
return(p)
}