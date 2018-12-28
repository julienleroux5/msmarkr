#Stat calcul and plot
StatPlot <- function(df, type = c("classic","plotly")){
  library(plotly)

  
  #Créer un dataframe avec les moyennes de (m/z), RT et DT pour un dftstack
  
  #df <- dftstack1
  
  df$RetentionTime <- as.numeric(as.character(df$RetentionTime))
  df$`m/z` <- as.numeric(as.character(df$`m/z`))
  df$DriftTime <- as.numeric(as.character(df$DriftTime))
  
  statdf <- data.frame(mean(df$RetentionTime), mean(df$`m/z`),mean(df$DriftTime) )
  row.names(statdf) = dftstack1[1,4]
  
  
  #Faire pareille mais avec une boucle pour faire les calculs pour l'ensemble des dftstack.i
  #assign("samplelist", unique(dftstack$sample), envir = .GlobalEnv) 
  
  #for (i in 1:length(samplelist)) {
  #  df <- ("dftstack",i)
  #  df$RetentionTime <- as.numeric(as.character(df$RetentionTime))
  #  df$`m/z` <- as.numeric(as.character(df$`m/z`))
  #  df$DriftTime <- as.numeric(as.character(df$DriftTime))
    
  #  statdf <- data.frame(mean(df$RetentionTime), mean(df$`m/z`),mean(df$DriftTime) )
  #  row.names(statdf) = dftstack1[1,4]
  #}

  
  # graph "classic" Kendrick plot
  if(type=="classic"){ 
    p <- plot(df$meanRT,df$meanmass)
  }
  
  #Graphes avec plotly
  if(type=="plotly"){
    radius <- sqrt(df$value/ pi) * 0.5
    p <- plot_ly(x = ~meanRT, y = ~meanmass, data=df, size = radius)
    p <- add_trace(p, text = paste("value : ",df$value))
  }
  p <- toWebGL(p)
  return(p)
}

#StatPlot("Diclo 0","plotly")
