#' Summary statistics functions for marker table data
#'
#' @description Functions to calculate and visualize summary statistics for marker data.
#'
#' @name summary_stats
NULL

#' Calculate number of features per sample
#'
#' @param data Marker table data list
#' @param samplemetadata Sample metadata
#'
#' @return Plotly bar plot showing number of markers per sample group
#'
#' @export
NbMarker <- function(data, samplemetadata) {
  datamatrix <- cbind(data[[2]][, 1], data[[1]])
  namesnb = names(datamatrix)
  Number <- as.data.table(colSums(datamatrix > 0))
  Number$SampleName = namesnb
  Number <- Number[-1, ]
  
  # Merge with samplemetadata to get whole number of samples
  Number = Number[samplemetadata, on = .(SampleName)]
  
  # Replace NA with 0 or mean/stdev are not calculated
  Number[is.na(Number)] = 0
  
  dt <- setDT(Number)[, .(mean(V1)), by = GroupID]
  stdev <- setDT(Number)[, .(stdev = sd(V1)), by = GroupID]
  dt <- cbind(dt, stdev$stdev)
  
  fig <- plot_ly(
    x = dt$GroupID,
    y = dt$V1,
    type = "bar",
    error_y = ~list(array = dt$V2, color = '#000000')
  )
  fig <- fig %>% layout(yaxis = list(title = 'Number of markers'), 
                       xaxis = list(title = 'Samples'))
  return(fig)
}

#' Calculate total intensity of features per sample
#'
#' @param data Marker table data list
#' @param samplemetadata Sample metadata
#'
#' @return Plotly bar plot showing total intensity per sample group
#'
#' @export
totalIntensity <- function(data, samplemetadata) {
  datamatrix <- data[[1]]
  ti = datamatrix[, lapply(.SD, sum)]
  namesti = names(ti)
  ti = as.data.table(t(ti))
  ti$SampleName = namesti
  
  # Merge ti and samplemetadata tables
  ti2 = ti[samplemetadata, on = .(SampleName)]
  
  # Replace NA with 0
  ti2[is.na(ti2)] = 0
  
  dt <- setDT(ti2)[, .(mean(V1)), by = GroupID]
  stdev <- setDT(ti2)[, .(stdev = sd(V1)), by = GroupID]
  dt <- cbind(dt, stdev$stdev)
  
  fig <- plot_ly(
    x = dt$GroupID,
    y = dt$V1,
    type = "bar",
    error_y = ~list(array = dt$V2, color = '#000000')
  )
  fig <- fig %>% layout(yaxis = list(title = 'Total intensity of markers'), 
                       xaxis = list(title = 'Samples'))
  return(fig)
}

#' Create distribution plot for marker properties
#'
#' @param datamatrix Data matrix with marker intensities
#' @param samplelist Vector of sample names to include
#' @param distributionaxis Axis to plot (1=mz, 2=RT, 3=DT, 4=log(Area))
#'
#' @return Plotly histogram showing distribution
#'
#' @export
distribution <- function(datamatrix, samplelist, distributionaxis) {

  if("DriftTime" %in% colnames(datamatrix)) {
    selectedsampledata <- datamatrix[, c("RetentionTime", "mz", "DriftTime", noquote(samplelist)), with = FALSE]
    datastack2 <- melt(selectedsampledata, id = c("RetentionTime", "mz", "DriftTime"))
  } else {
    selectedsampledata <- datamatrix[, c("RetentionTime", "mz", noquote(samplelist)), with = FALSE]
    datastack2 <- melt(selectedsampledata, id = c("RetentionTime", "mz"))
  }

  datastack2 <- datastack2 %>% dplyr::filter(value > 0)
  datastack2 <- as.data.table(datastack2)

  if(distributionaxis == 1) { 
    xvals <- datastack2$mz; 
    bin <- 10; 
    xaxistitle <- "m/z" 
  }
  if(distributionaxis == 2) { 
    xvals <- datastack2$RetentionTime; 
    bin <- 15; 
    xaxistitle <- "Retention Time (min)" 
  }
  if(distributionaxis == 4) { 
    xvals <- log10(datastack2$value); 
    bin <- 15; 
    xaxistitle <- "log(Area)" 
  }
  if(distributionaxis == 3) { 
    xvals <- datastack2$DriftTime; 
    bin <- 15; 
    xaxistitle <- "Drift Time (ms)" 
  }

  # Compute shared bin breaks across all samples to ensure alignment
  breaks <- pretty(range(xvals, na.rm = TRUE), n = bin)

  p <- plot_ly(alpha = 0.5)
  for (smp in unique(datastack2$variable)) {
    x_smp <- xvals[datastack2$variable == smp]
    counts <- hist(x_smp, breaks = breaks, plot = FALSE)$counts
    p <- p %>% add_bars(
      x = breaks[-length(breaks)],
      y = counts,
      name = as.character(smp)
    )
  }

  p <- p %>% plotly::layout(
    barmode = "overlay",
    bargap = 0.1,
    xaxis = list(title = xaxistitle),
    yaxis = list(title = "Counts")
  )
  return(p)
}

#' Calculate average marker properties per sample
#'
#' @param datamatrix Data matrix with marker intensities
#' @param samplelist Vector of sample names to include
#'
#' @return Data table with average m/z, retention time, drift time, and intensity
#'
#' @export
Propaverage <- function(datamatrix, samplelist) {
  if("DriftTime" %in% colnames(datamatrix)) {
    selectedsampledata <- datamatrix[, c("mz", "RetentionTime", "DriftTime", noquote(samplelist)), with = FALSE]
    datastack3 <- melt(selectedsampledata, id = c("mz", "RetentionTime", "DriftTime"))
    columnnames <- cbind("Sample", "Average m/z", "Average Retention Time (min)", 
                        "Average Drift Time (ms)", "Average Intensity")
  } else {
    selectedsampledata <- datamatrix[, c("mz", "RetentionTime", noquote(samplelist)), with = FALSE]
    datastack3 <- melt(selectedsampledata, id = c("mz", "RetentionTime"))
    columnnames <- cbind("Sample", "Average m/z", "Average Retention Time (min)", 
                        "Average Intensity")
  }
  
  dt <- datastack3 %>% 
    dplyr::filter(value > 0) %>% 
    dplyr::select(variable, everything())
  dt <- as.data.table(dt)
  average <- aggregate(dt[, -1], list(dt$variable), mean)
  colnames(average) <- columnnames
  return(average)
}

#' Calculate median marker properties per sample
#'
#' @param datamatrix Data matrix with marker intensities
#' @param samplelist Vector of sample names to include
#'
#' @return Data table with median m/z, retention time, drift time, and intensity
#'
#' @export
Propmedian <- function(datamatrix, samplelist) {
  if("DriftTime" %in% colnames(datamatrix)) {
    selectedsampledata <- datamatrix[, c("mz", "RetentionTime", "DriftTime", noquote(samplelist)), with = FALSE]
    datastack3 <- melt(selectedsampledata, id = c("mz", "RetentionTime", "DriftTime"))
    columnnames <- cbind("Sample", "m/z median", "Retention Time median (min)", 
                        "Drift Time median (ms)", "Intensity median")
  } else {
    selectedsampledata <- datamatrix[, c("mz", "RetentionTime", noquote(samplelist)), with = FALSE]
    datastack3 <- melt(selectedsampledata, id = c("mz", "RetentionTime"))
    columnnames <- cbind("Sample", "m/z median", "Retention Time median (min)", 
                        "Intensity median")
  }
  
  dt <- datastack3 %>% 
    dplyr::filter(value > 0) %>% 
    dplyr::select(variable, everything())
  dt <- as.data.table(dt)
  median <- aggregate(dt[, -1], list(dt$variable), median)
  colnames(median) <- columnnames
  return(median)
}

#' Create boxplots for marker intensities
#'
#' @param dtstackfiltered Melted data table in long format
#' @param session Shiny session (optional)
#'
#' @return Plotly boxplot showing intensity distribution per sample
#'
#' @export
summaryBoxplots <- function(dtstackfiltered, session = NULL) {

  p <- plot_ly(data = dtstackfiltered, x = ~variable, y = ~value, 
               type = "box", boxpoints = "all", jitter = 0.3)

  return(p)
}