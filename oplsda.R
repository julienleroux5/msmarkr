## ropls package for OPLS-DA

oplsCalc <- function(dt, factors){
library(ropls)

datamatrix <- transpose(dt)
# print(levels(factors))
res.opls <- opls(datamatrix, factors,
                 predI = 1, orthoI = NA)

#plot(res.opls, typeVc="x-score")
#plot(res.opls, typeVc="x-loading")
return(res.opls)
}

  # Score plot
  oplsScorePlot <- function(res.opls, samplenames, groups) {
    
    xaxis <- "scores1"
    yaxis <- "orthoscores1"
    
    scoreplotdt <- data.table(
      lv1 = res.opls@scoreMN[,1],
      lv2 = res.opls@orthoScoreMN[,1]
    )
    
    xlim <- max(abs(scoreplotdt[,lv1]))*1.1
    ylim <- max(abs(scoreplotdt[,lv2]))*1.1          
    
    # get code for "stat_ellipse"
    library(devtools)
    library(ggplot2)
    library(proto) #source_url("https://raw.github.com/JoFrhwld/FAAV/master/r/stat-ellipse.R")
    
    p <- qplot(data = scoreplotdt, x = scoreplotdt[,lv1], y = scoreplotdt[,lv2], 
               colour = groups, aes(text = samplenames)) +
      xlab("t1") + ylab("to1") +
      stat_ellipse() 
    #%>%
    #  layout(xaxis = list(range=c(-xlim, xlim)), yaxis = list(range=c(-ylim, ylim)))
    
    p <- ggplotly(p)
    
    #p <- plot_ly(scoreplotdt, x = scoreplotdt[,lv1], y = scoreplotdt[,lv2], 
    #             text = samplenames, 
    #             color = groups,
    #             type= "scattergl", mode = "markers", marker = list(size = 6)) %>%
   #   layout(xaxis = list(range=c(-xlim, xlim)), yaxis = list(range=c(-ylim, ylim)))
    
    return(p)
  }
  
  # S-plot
  oplsSPlotCalc <- function(dt, variablemetadata, res.opls) {
    
    s <- transpose(dt)
    T <- res.opls@scoreMN
    
    covresult <- sapply(s, FUN= function(x) {cov(x,T)})
   
    t <- transpose(s)
    sds <- apply(t, 1, sd)
    #much slower :
    #system.time(sds <- datamatrix[ ,lapply(.SD, sd)])
    den <- sd(T)*sds
    corr1 <- covresult/den
    pcorr1 <- corr1
    xaxis <- "p1"
    yaxis <- "p(corr)1"
    
    splotdt <- data.table(
      #varnames = names(covresult),
      PrimaryId = variablemetadata[,PrimaryId],
      p1 = covresult,
      "pcorr1" = pcorr1 
    )
    # manage NA values to get same row number than pointNumber selected from plot
    splotdt[is.na(splotdt)] <- 0
    return(splotdt)
  }
  oplsSPlot <- function(splotdt) {
    p <- plot_ly(splotdt, x = splotdt[,p1], y = splotdt[,pcorr1], 
                 text=splotdt$PrimaryId,
                 type= "scattergl", mode = "markers", source = "oplsselect", marker = list(size = 3))
    return(p)
  }
  