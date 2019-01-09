plotly2Dscattergl <- function(sample, selectedsample, selectedxaxis, selectedyaxis, threshold, bubblesize, session) {

  require(dplyr)

  if(selectedxaxis=="m/z"){xaxis <- ~`m/z`; xaxistitle <- "m/z"}
  if(selectedxaxis=="DriftTime"){xaxis <- ~DriftTime; xaxistitle <- "Drift Time (ms)"}
  if(selectedxaxis=="RetentionTime"){xaxis <- ~RetentionTime; xaxistitle <- "Retention Time (min)"}
  if(selectedyaxis=="m/z"){yaxis <- ~`m/z`; yaxistitle <- "m/z"}
  if(selectedyaxis=="DriftTime"){yaxis <- ~DriftTime; yaxistitle <- "Drift Time (ms)"}
  if(selectedyaxis=="RetentionTime"){yaxis <- ~RetentionTime; yaxistitle <- "Retention Time (min)"}

  #selectedsample <<- selectedsample
  selectedsampledata <- sample[, c("RetentionTime", "m/z", "DriftTime", noquote(selectedsample)), with=F]
  selectedsampledata <- selectedsampledata[apply(selectedsampledata[,noquote(selectedsample), with=F], MARGIN = 1, function(x) any(x > threshold)), ]
  datastack <- melt(selectedsampledata, id=c("RetentionTime","m/z","DriftTime"))

  intensities <- selectedsampledata[, get(noquote(selectedsample))]
  tmax <- max(datastack[,value])
  updateSliderInput(session, "intensitythreshold", step = 1, min = 0, max = tmax)


  p <- plot_ly(datastack, type='scattergl', mode="markers", x = xaxis, y = yaxis, split = ~variable, size=~value, colors = '#4AC6B7',
               marker = list(symbol = 'circle', sizemode = 'diameter', opacity = 0.5, line = list(color = '#4AC6AA',width = 0.2)), sizes = bubblesize, text = paste("RT (min):", datastack[,RetentionTime], "; m/z:", datastack[,`m/z`], "; Drift Time (ms):", datastack[,DriftTime], "; intensity:", datastack[,value])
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
                                gridwith = 2)
                   ))
  p = layout(p, xaxis=list(title=xaxistitle), yaxis = list(title=yaxistitle), legend = list(x=0, y=-0.3))

  return(p)
}
