#Raw plot
RawPlot <- function(df, selectedxaxis, selectedyaxis, type = c("classic","plotly")){
  library(plotly)

  if(selectedxaxis=="m/z"){xaxis <- df$`m/z`}
  if(selectedxaxis=="DriftTime"){xaxis <- df$DriftTime}
  if(selectedxaxis=="RetentionTime"){xaxis <- tdt$RetentionTime}
  if(selectedyaxis=="m/z"){yaxis <- tdt$`m/z`}
  if(selectedyaxis=="DriftTime"){yaxis <- df$DriftTime}
  if(selectedyaxis=="RetentionTime"){yaxis <- df$RetentionTime}
  
  # graph "classic"
  if(type=="classic"){ 
    p <- plot(xaxis,yaxis)
  }
  
  #Graphes avec plotly
  if(type=="plotly"){
    p <- plot_ly(x = xaxis, y = yaxis, data=tdt[,7])
  }
  p <- toWebGL(p)
  return(p)
}
p
