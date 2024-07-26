plotly2Dscattergl <- function(selecteddata, selectedxaxis, selectedyaxis, threshold, bubblesize, type, session) {

  require(dplyr)

  if(selectedxaxis=="m/z"){xaxis <- ~mz; xaxistitle <- "m/z"}
  if(selectedxaxis=="RetentionTime"){xaxis <- ~RetentionTime; xaxistitle <- "Retention Time (min)"}
  if(selectedyaxis=="m/z"){yaxis <- ~mz; yaxistitle <- "m/z"}
  if(selectedyaxis=="RetentionTime"){yaxis <- ~RetentionTime; yaxistitle <- "Retention Time (min)"}

  if("DriftTime" %in% colnames(selecteddata)) {
    if(selectedxaxis=="DriftTime"){xaxis <- ~DriftTime; xaxistitle <- "Drift Time (ms)"}
    if(selectedyaxis=="DriftTime"){yaxis <- ~DriftTime; yaxistitle <- "Drift Time (ms)"}
    hovertext = paste("RT (min):", selecteddata[,RetentionTime], "; m/z:", selecteddata[,mz], "; Drift Time (ms):", selecteddata[,DriftTime], "; intensity:", selecteddata[,value])
  } else {
    hovertext = paste("RT (min):", selecteddata[,RetentionTime], "; m/z:", selecteddata[,mz], "; intensity:", selecteddata[,value])
  }

  #selectedsample <<- selectedsample
  # selectedsampledata <- sample[, c("RetentionTime", "m/z", "DriftTime", noquote(selectedsample)), with=F]
  # selectedsampledata <- selectedsampledata[apply(selectedsampledata[,noquote(selectedsample), with=F], MARGIN = 1, function(x) any(x > threshold)), ]
  # datastack <- melt(selectedsampledata, id=c("RetentionTime","m/z","DriftTime"))

  # intensities <- selectedsampledata[, get(noquote(selectedsample))]
  tmax <- max(selecteddata[,value])
  updateSliderInput(session, "intensitythreshold", step = 1, min = 0, max = tmax)
  updateNumericInput(session, "intensity_threshold_num", min = 0, max = tmax)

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
