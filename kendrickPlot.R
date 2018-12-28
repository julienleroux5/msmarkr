#Kendrick plot
RawKendrickPlot <- function(df, type = c("classic","plotly")){
library(plotly)


#Assigne un numéro "n" correspondant à la position dans la liste de l'élément dftstack
#n <- which(input$Samples == samplename)
#Crée un df à partir d'un dftstack.n
#df <- get(paste("dftstack",n,sep=""))

# graph "classic" Kendrick plot
  if(type=="classic"){ 
    p <- plot(df$NKM,df$KMD)
  }
  
#Graphes avec plotly
  if(type=="plotly"){
    radius <- sqrt(df$value/ pi) * 0.5
    p <- plot_ly(x = ~NKM, y = ~KMD, data=df, size = radius)
    p <- add_trace(p, text = paste("value : ",df$value))
  }
  p <- toWebGL(p)
  return(p)
}

#RawKendrickPlot("Diclo 0","plotly")
