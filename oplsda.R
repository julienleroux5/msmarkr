## ropls package for OPLS-DA

oplsCalc <- function(dt, factors){
library(ropls)

  factors<- c(rep("Group1", 18), rep("Group2", 18))

  # remove variables with only 0s in all samples
  
  excludedt <- dt[rowSums(dt==0, na.rm=TRUE)<ncol(dt), ]
  excludedt <- dt[rowSums(abs(dt[, -1]))>0, ]
datamatrix <- IMIFA::pareto_scale(dt, centering = TRUE)
datamatrix <- transpose(as.data.table(datamatrix))
datamatrix <- transpose(excludedt)

# print(levels(factors))
res.opls <- ropls::opls(datamatrix, factors,
                 predI = 1, orthoI = 3, scaleC = c("pareto"))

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
  # adapted from https://rdrr.io/github/xia-lab/MetaboAnalystR/src/R/stats_chemometrics.R

  s <- as.matrix(s);
  # T <- as.matrix(mSetObj$analSet$oplsda$scoreMN)
   p1 <- c()
   for (i in 1:ncol(s)) {
     scov <- cov(s[,i], T)
     p1 <- matrix(c(p1, scov), ncol=1)
   }
   pcorr1 <- c()
   for (i in 1:nrow(p1)) {
     den <- apply(T, 2, sd)*sd(s[,i])
     corr1 <- p1[i,]/den
     pcorr1 <- matrix(c(pcorr1, corr1), ncol=1)
   }
  #
  
  oplsSPlotCalc <- function(dt, variablemetadata, res.opls) {

    s <- transpose(excludedt)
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
    pcorr1 = log(pcorr1)
    p1 = log(covresult)
    pcorr = (pcorr1-mean(pcorr1))/(sd(pcorr1))
    p1 = (covresult-mean(covresult))/sd(covresult)
    
    splotdt <- data.table(
      #varnames = names(covresult),
      #PrimaryId = variablemetadata[,PrimaryId],

      "p1" = (p1 - min(p1))/(max(p1)-min(p1)),
      "pcorr1" = pcorr
      #"pcorr1" = (pcorr - min(pcorr))/(max(pcorr) - min(pcorr))
    )
    # manage NA values to get same row number than pointNumber selected from plot
    splotdt[is.na(splotdt)] <- 0
    return(splotdt)
  }
  oplsSPlot <- function(splotdt) {
    p <- plot_ly(splotdt, x = splotdt[,p1], y = splotdt[,pcorr1],
                 text=splotdt$PrimaryId,
                 type= "scattergl", mode = "markers", source = "oplsselect", marker = list(size = 3))
    p <- layout(p, xaxis=list(title="p[1]"), yaxis = list(title="p(corr)[1]"))
    return(p)
  }
p
