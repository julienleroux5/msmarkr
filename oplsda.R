## OPLS-DA calculation based on muma package

#res.opls <- oplsCalc(selecteddata, groupIDs, variablemetadata)
#oplsScorePlot(res.opls, samplenames = names(selecteddata), groupIDs)

# add some option to remove samples from the mt in the preprocess panel

oplsCalc <- function(dt, factors, variablemetadata){
#library(ropls)

  #factors <- as.factor(c(rep(1, 18), rep(2, 18)))
  factors <- as.numeric(factors)
 #factors <- Kclass
  #dt <- readRDS("/mnt/ntfs/Cloudstation/markertables/PFA/oplsselectedsamples.RDS")
  dt <- cbind(variablemetadata[,1], dt)
  #excludedt <- dt[rowSums(dt==0, na.rm=TRUE)<ncol(dt), ]

  # remove variables (markers) with only 0s in all of the selected samples
  excludedt <- dt[rowSums(abs(dt[, -1]))>0, ]
#datamatrix <- IMIFA::pareto_scale(dt, centering = TRUE)
#datamatrix <- transpose(as.data.table(datamatrix))
 # datamatrix <- transpose(excludedt)

# print(levels(factors))

  # using ropls package

  #res.opls <- ropls::opls(datamatrix, factors,
   #              predI = 1, orthoI = 3, scaleC = c("pareto"))

  # using code adapted from muma package

  # transpose only afterwards for faster replacement of all negative or zero values using data.table
  # muma used a for loop with a matrix, much slower

  tx <- excludedt[,-1]
 # tx <- dt[, -c(1:5)]
#  tx <- excludedt
# for each column/sample, replace zero/negative values with low value sampled in uniform distribution
  for(i in seq_along(tx)) tx[[i]][tx[[i]] <= 0] <- runif(nrow(tx), 0, 0.0000000001)

  x.x <- data.table::as.data.table(t(tx))
  names(x.x) <- excludedt$PrimaryId

  normalize <- TRUE
  if (normalize) {
    x.t <- t(x.x)
    x.s <- matrix(colSums(x.t), nrow = 1)
    uni = matrix(rep(1, nrow(x.t)), ncol = 1)
    area.uni <- uni %*% x.s
    x.areanorm <- x.t/area.uni
    x.areanorm = t(x.areanorm)
    x.processed <- x.areanorm
  }
  else {
    x.processed <- x.x
  }
  scaling <- "pareto"
  if (scaling == "Pareto" | scaling == "pareto" | scaling ==
      "P" | scaling == "p") {

    x.areanorm.tc <- scale(x.processed, center = TRUE, scale = FALSE)
    all.sd <- matrix(apply(x.areanorm.tc, 2, sd), nrow = 1)
    uni.exp.all = matrix(rep(1, nrow(x.areanorm.tc)),
                         ncol = 1)
    all.sdm = uni.exp.all %*% all.sd
    all.sqsd = sqrt(all.sdm)
    all.pareto <- x.areanorm.tc/all.sqsd
    all.processed <- as.data.table(all.pareto)
  }

  #PCA
  # pc.all <- prcomp(all.processed, center = FALSE, scale = FALSE)
  # p.v <- matrix(((pc.all$sdev^2)/(sum(pc.all$sdev^2))), ncol = 1)
  # p.i <- round(p.v * 100, 1)
  # p.z <- matrix(1, nrow(p.i), 1)
  # p.f <- cbind(p.i, p.z)

  # pwd.loadings <- pc.all$rotation
  # pwd.score <- pc.all$x

  # Score.x <- pwd.score[, 2:ncol(pwd.score)]
  # rownames(Score.x) <- pwd.score[, 1]

  # Loading <- pwd.loadings
  # Loading.x <- Loading[, 2:ncol(Loading)]
  # rownames(Loading.x) <- Loading[, 1]

  # Pvar <- p.f

  #names(all.processed) <- excludedt[,PrimaryId]
  #x <- cbind(names(tx), all.processed)
  x.n = cbind(factors, all.processed)
  sorted = x.n
  # sorted = x.n[order(x.n[,1]),]
  k = matrix(sorted[,1], ncol=1)
  g = c()
  for (i in 1:nrow(sorted)) {
   # if (any(g == sorted[i,1])) {
    #  g=g
  #  } else {
      g=matrix(c(g,sorted[i,1]), ncol=1)
   # }
  }
  Y = matrix(rep(NA, nrow(sorted)), ncol=1)
  for (i in 1:nrow(sorted)) {
    for (l in 1:2) {
      if (sorted[i,1] == l) {
        Y[i,] = 0}
      else {
        Y[i,] = 1
      }
    }
  }
  X = as.matrix(sorted[,-c(1,2)], ncol=ncol(sorted)-1)
  nf = 1
  T=c()
  P=c()
  C=c()
  W=c()
  Tortho=c()
  Portho=c()
  Wortho=c()
  Cortho=c()
  for (j in 1:nf) {
    w = (t(X)%*%Y)%*%solve(t(Y)%*%Y)
    w1 = t(w)%*%w
    w2 = abs(sqrt(w1))
    w = w%*%solve(w2)
    t = (X%*%w)%*%solve(t(w)%*%w)
    t1 = t(t)%*%t
    c = t(Y)%*%t%*%solve(t1)
    c1 = t(c)%*%c
    u = Y%*%c%*%solve(c1)
    u1 = t(u)%*%u
    u2 = abs(sqrt(u1))
    #conv = abs((u2-o2)%*%solve(o2))
    p = (t(X)%*%t)%*%solve(t1)
    wortho = p - w
    wortho1 = t(wortho)%*%wortho
    wortho2 = abs(sqrt(abs(wortho1)))
    wortho = wortho%*%solve(wortho2)
    tortho = X%*%wortho%*%solve(t(wortho)%*%wortho)
    tortho1 = t(tortho)%*%tortho
    portho = t(X)%*%tortho%*%solve(tortho1)
    cortho = t(Y)%*%tortho%*%solve(tortho1)
    X = X - tortho%*%t(portho)

    T=matrix(c(T,t))
    P=matrix(c(P,p))
    C=matrix(c(C,c))
    W=matrix(c(W,w))
    Tortho=matrix(c(Tortho,tortho))
    Portho=matrix(c(Portho,portho))
    Wortho=matrix(c(Wortho,wortho))
    Cortho=matrix(c(Cortho,cortho))
  }
  T = matrix(T, ncol=nf)
  T = scale(T, scale=FALSE, center=TRUE)
  P = matrix(P, ncol=nf)
  C = matrix(C, ncol=nf)
  W = matrix(W, ncol=nf)
  Tortho = matrix(Tortho, ncol=nf)
  Portho = matrix(Portho, ncol=nf)
  Cortho = matrix(Cortho, ncol=nf)
  Wortho = matrix(Wortho, ncol=nf)
  Xortho = Tortho%*%t(Portho)


  res.opls <- list(sorted, T, Tortho)
#plot(res.opls, typeVc="x-score")
#plot(res.opls, typeVc="x-loading")
return(res.opls)
}

  # Score plot
  oplsScorePlot <- function(res.opls, samplenames, groups) {

    #factors <- as.numeric(groups)
    factors <- res.opls[[1]][,1]

    #samplenames <- res.opls[[1]][,2]
    names(samplenames) <- "name"
    #factors <- as.factor(c(rep("Group1", 18), rep("Group2", 18)))
    xaxis <- "scores1"
    yaxis <- "orthoscores1"

    scoreplotdt <- data.table(
    #   lv1 = res.opls@scoreMN[,1],
    #   lv2 = res.opls@orthoScoreMN[,1]

    lv1 = as.vector(res.opls[[2]]),
    lv2 = as.vector(res.opls[[3]]),
    samplenames
    )
    #xlim <- max(abs(scoreplotdt[,lv1]))*1.1
    #ylim <- max(abs(scoreplotdt[,lv2]))*1.1

    max.pc1 = 1.1*(max(abs(scoreplotdt[,lv1])))
    max.pc2 = 1.1*(max(abs(scoreplotdt[,lv2])))
    xlim = c(-max.pc1,max.pc1)
    ylim = c(-max.pc2,max.pc2)

    tutticolors=matrix(c(1,2,3,4,5,6,7,8,"rosybrown4", "green4", "navy", "purple2", "orange", "pink", "chocolate2", "coral3", "khaki3","thistle","turquoise3","palegreen1","moccasin","olivedrab3","azure4","gold3","deeppink"), ncol=1)
    col=c()
    for(i in 1:nrow(factors)) {
      col=c(col, tutticolors[as.numeric(factors[i]),])
    }

    # get code for "stat_ellipse"
    #library(devtools)
    library(ggplot2)
    library(proto) #source_url("https://raw.github.com/JoFrhwld/FAAV/master/r/stat-ellipse.R")

    # plot(T[,nf],Tortho[,1])
    # plot(T[,nf], Tortho[,1], col=col, pch=19, xlim = lim, ylim = lim, xlab="T score [1]", ylab = "Orthogonal T score [1]", main = "OPLS-DA score scatter plot")
    #text(T[,nf], Tortho[,1], col=col, labels=rownames(sorted), cex=0.5, pos=1)
    # axis(1, at=lim*2, pos=c(0,0), labels=FALSE, col="grey", lwd=0.7)
    # axis(2, at=lim*2, pos=c(0,0), labels=FALSE, col="grey", lwd=0.7)
    # library(car)
    # dataEllipse(T[,nf], Tortho[,1], levels = c(0.95), add=TRUE, col = "black", lwd = 0.4, plot.points=FALSE, center.cex=0.2)

    p <- ggplot(data = scoreplotdt, aes(x = scoreplotdt[,lv1], y = scoreplotdt[,lv2], color = col, label=scoreplotdt[,samplenames])) +
      geom_point() +
      lims(x = xlim, y = ylim) +
      xlab("t1") + ylab("to1") +
      labs(color = "Groups")  +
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

 # s <- as.matrix(s);
  # T <- as.matrix(mSetObj$analSet$oplsda$scoreMN)
   # p1 <- c()
   # for (i in 1:ncol(s)) {
   #   scov <- cov(s[,i], T)
   #   p1 <- matrix(c(p1, scov), ncol=1)
   # }
   # pcorr1 <- c()
   # for (i in 1:nrow(p1)) {
   #   den <- apply(T, 2, sd)*sd(s[,i])
   #   corr1 <- p1[i,]/den
   #   pcorr1 <- matrix(c(pcorr1, corr1), ncol=1)
   # }
  #

  oplsSPlotCalc <- function(variablemetadata, res.opls) {

    #s <- transpose(excludedt)
    s <- res.opls[[1]][,-1]
    T <- res.opls[[2]]

    p1 <- sapply(s, FUN= function(x) {cov(x,T)})


    t <- transpose(s)
    sds <- apply(t, 1, sd)
    #much slower :
    #system.time(sds <- datamatrix[ ,lapply(.SD, sd)])
    den <- sd(T)*sds
    corr1 <- p1/den
    pcorr1 <- corr1
    xaxis <- "p1"
    yaxis <- "p(corr)1"

    splotdt <- data.table(
      #varnames = names(covresult),
      #PrimaryId = variablemetadata[,PrimaryId],

      "p1" = p1,
      "pcorr1" = pcorr1,
      "PrimaryId" = names(s)
      #"pcorr1" = (pcorr - min(pcorr))/(max(pcorr) - min(pcorr))
    )
    # manage NA values to get same row number than pointNumber selected from plot
    splotdt[is.na(splotdt)] <- 0
    return(splotdt)
  }
  oplsSPlot <- function(splotdt, type, markertype) {
    if (markertype == 2) {
      markersize = splotdt$max
      markersizes <- c(0,50)
      markersizelist <- list(symbol = 'circle', sizemode = 'diameter')
    }
    else {
      markersize = 3
      markersizes <- 3
      markersizelist <- NULL
    }
  # type <- "scattergl"
    p <- plot_ly(splotdt, x = splotdt[,p1], y = splotdt[,pcorr1],
      text=paste("Marker PrimaryID:", splotdt[,PrimaryId], "; Maximum intensity among samples :", splotdt[,max]),
                 type= type, mode = "markers", source = "oplsselect", size = markersize, sizes = markersizes, marker = markersizelist)
    p <- layout(p, xaxis=list(title="p[1]"), yaxis = list(title="p(corr)[1]"))
    return(p)
  }
