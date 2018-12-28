#Raw plot
RawPlot <- function(df, selectedxaxis, selectedyaxis, type = c("classic","plotly")){
  library(plotly)

  if(selectedxaxis=="m/z"){xaxis <- df$`m/z`}
  if(selectedxaxis=="DriftTime"){xaxis <- df$DriftTime}
  if(selectedxaxis=="RetentionTime"){xaxis <- df$RetentionTime}
  if(selectedyaxis=="m/z"){yaxis <- df$`m/z`}
  if(selectedyaxis=="DriftTime"){yaxis <- df$DriftTime}
  if(selectedyaxis=="RetentionTime"){yaxis <- df$RetentionTime}
  
  # graph "classic"
  if(type=="classic"){ 
    p <- plot(xaxis,yaxis)
  }
  
  #Graphes avec plotly
  if(type=="plotly"){
    p <- plot_ly(x = xaxis, y = yaxis, data=df)
  }
  p <- toWebGL(p)
  return(p)
}

