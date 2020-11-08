#Kendrick plot
kendrickPlot <- function(df, threshold, bubblesize, session){
#Assigne un numéro "n" correspondant à la position dans la liste de l'élément dftstack
#n <- which(input$Samples == samplename)
#Crée un df à partir d'un dftstack.n
#df <- get(paste("dftstack",n,sep=""))

# graph "classic" Kendrick plot
  #if(type==1){
   # p <- plot(df$KMn,df$KMD, split=df$variable)
  #}

  max<-max(df[,value])
  updateSliderInput(session, "kendrick_threshold", step = 1, min = 0, max = max)

  # df<-df%>%filter(value>threshold)
  # radius <- sqrt(df$value/ pi) * 0.5
  p <- plot_ly(type='scattergl', mode = "markers", x = ~KMn, y = ~KMD, data=df, size=~value, sizes = bubblesize, split = df$variable, key = ~PrimaryId, source="kendrickplotselect",
  marker = list(
    symbol = 'circle',
    sizemode = 'diameter',
    opacity = 0.5,
    line = list(width = 0.5, color = 'rgba(100, 100, 100,0.5)')
    ),

    text = paste("RT (min):", df[,RetentionTime], "; m/z:", df[,`m/z`], "; Drift Time (ms):", df[,DriftTime], "; intensity:", df[,value]))
  p <- layout(p, legend = list(x=0, y=-0.3, orientation = 'h', itemsizing='constant'))
  return(p)
}

#RawKendrickPlot("Diclo 0","plotly")
