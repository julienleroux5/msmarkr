markerSummaryPlot<-function(dt, selectedmarker){
  selectedmarkerData <- dt[which(dt[,PrimaryId]==selectedmarker),6:ncol(dt)]
  selectedmarkerDatat <- as.data.frame(t(selectedmarkerData))
  p <- plot_ly(data = selectedmarkerDatat,
          x= names(selectedmarkerData), 
          y= ~V1, 
          type="bar")
  p <- layout(p, yaxis = list(title="Marker Intensity"))
  return(p)
  }