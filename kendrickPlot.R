#Kendrick plot
RawKendrickPlot <- function(df, threshold, session){
library(plotly)


#Assigne un numéro "n" correspondant à la position dans la liste de l'élément dftstack
#n <- which(input$Samples == samplename)
#Crée un df à partir d'un dftstack.n
#df <- get(paste("dftstack",n,sep=""))

# graph "classic" Kendrick plot
  #if(type==1){ 
   # p <- plot(df$KMn,df$KMD, split=df$variable)
  #}
  
#Graphes avec plotly
  max<-max(df$value)
  updateSliderInput(session, "intensitythreshold", step = 1, min = 0, max = max)
  df<-df%>%filter(value>threshold)
  radius <- sqrt(df$value/ pi) * 0.5
  p <- plot_ly(alpha=0.5, x = ~KMn, y = ~KMD, data=df, size = radius, split = df$variable)
  return(p)
}

#RawKendrickPlot("Diclo 0","plotly")
