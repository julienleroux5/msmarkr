#ACP

pcaCalc <- function(dt, scale){

scale <- as.logical(scale)
#scale <- TRUE
# replace zero values by small values
tx <- dt[[1]]
for(i in seq_along(tx)) tx[[i]][tx[[i]] <= 0] <- runif(nrow(tx), 0, 0.0000000001)

# microbenchmark::microbenchmark(
  #library("Morpho") #,
  tdt <- t(tx) #,
  res.pca <- Morpho::prcompfast(tdt, center = TRUE, scale = scale)
#  , times=5
#  )
 # microbenchmark::microbenchmark(
#library("bigalgebra")
#library("bigpca")
#  tx <- tdt[, -c(1:5)],
#  ttx <- t(tx),
#  ttx <- scale(ttx),
#  x <- t(ttx),

#res.pca <- bigpca::big.PCA(x, center = TRUE, svd=FALSE),
#res.pca.scores <- data.frame(res.pca$PCs),
#plot_ly(res.pca.scores, x = res.pca.scores$PC1, y = res.pca.scores$PC2),
#times=5)
# works
return(res.pca)
}

pcaIndPlot <- function(res.pca, xdim, ydim, samplemetadata){

  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  res.pca.scores <- data.frame(res.pca$x)
  res.pca.eig <- data.frame(get_eigenvalue(res.pca))
  # get percentage of variance explained by components displayed on x and y axes
  xvarianceperc <- round(res.pca.eig[xdim, 2], 1)
  yvarianceperc <- round(res.pca.eig[ydim, 2], 1)

  #xaxis <- paste("coord.Dim.",xdim,sep="")
  #yaxis <- paste("coord.Dim.",ydim,sep="")
  if (all(is.na(samplemetadata$GroupID))) {
    col = NULL
  } else {
    col = samplemetadata[samplemetadata[,SampleName] %in% row.names(res.pca.scores), GroupID]
  }
  p <- plot_ly(res.pca.scores, x = res.pca.scores[[xdim]], y = res.pca.scores[[ydim]], text=row.names(res.pca.scores),
              color = col,
               type= "scattergl", mode = "markers", marker = list(size = 11))

  p <- layout(p,
              xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep="")),
              yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep=""))
              )
  return(p)
}
screePlot <- function(res.pca){

  res.pca.eig <- data.frame(get_eigenvalue(res.pca))

  p <- plot_ly(x= row.names(res.pca.eig[1:6,]), y = res.pca.eig[1:6, 2],
               type= "bar")

#  p <- layout(p,
#              xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep="")),
#              yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep="")),
#              )
  return(p)
}

# variables plot (markers plot)
pcaVarPlot <- function(coord, pcaselectedsamples, xdim, ydim, markertype, markermaxintensity) {
  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  varnames = pcaselectedsamples[[2]][,PrimaryId]
  #xaxis <- paste("coord.Dim.",xdim,sep="")
  #yaxis <- paste("coord.Dim.",ydim,sep="")

  if (markertype == 2) {
    maxintensity <- markermaxintensity[,max]
    markersize = maxintensity
    markersizes <- c(0,50)
    markersizelist <- list(symbol = 'circle', sizemode = 'diameter')
  }
  else {
    maxintensity <- "Please select 2nd type of marker in menu above"
    markersize = 3
    markersizes <- 3
    markersizelist <- NULL
  }
  p <- plot_ly(coord[[7]], x = coord[[xdim]], y = coord[[ydim]],
                size = markersize, sizes = markersizes, marker = markersizelist,
               type= "scattergl", mode = "markers", source = "pcaselect", text = varnames
               # marker = list(size = 3)
             )
  return(p)
  }
#fviz_screeplot(res.pca, addlabels = TRUE, ylim = c(0, 50))
#fviz_contrib(res.pca, choice = "var", axes = 1, top = 100)
#fviz_contrib(res.pca, choice = "ind", axes = 1, top = 10)
#fviz_pca_var(res.pca, axes=c(1,2))
#fviz_pca_ind(res.pca)

#library(data.table)
#caro <- readRDS("/media/data/julien/marker-table/fGroupsTestCaroopenms.rds")
#caro <- fGroupsxcms
#dt <- caro@groups
#tdt <- transpose(dt)
#setnames(tdt, old = names(tdt), new = caro@analysisInfo[["analysis"]])
#tdt2 <- tdt[,1:39]
#res.pca <- pcaCalc(tdt2, F)
#res.pca.scores <- data.frame(res.pca$ind)
# attention type=scattergl ne fonctionne pas dans rstudio, ouvrir le graph dans une fenetre de navigateur
#p <- plot_ly(res.pca.scores, x = res.pca.scores[["coord.Dim.1"]], y = res.pca.scores[["coord.Dim.2"]], text=row.names(res.pca.scores), color=caro@analysisInfo[["group"]][1:39], type="scattergl", mode = "markers", marker = list(size = 11))
#p


#table2 <- load("/media/data/julien/Caroline/table2.Rda")
#row.names(table3)
#dt <- caro@groups
#tdt <- transpose(dt)
#setnames(tdt, old = names(tdt), new = caro@analysisInfo[["analysis"]])
#tdt2 <- tdt[,1:33]
#res.pca <- pcaCalc(t(table3), T)
#res.pca.scores <- data.frame(res.pca$ind)
#p <- plot_ly(res.pca.scores, x = res.pca.scores[["coord.Dim.1"]], y = res.pca.scores[["coord.Dim.2"]], text=row.names(res.pca.scores), type="scattergl", mode = "markers", marker = list(size = 11))
#p

pca3dIndPlot <- function(res.pca, xdim, ydim, zdim, markersize, samplemetadata){

  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  zdim <- as.numeric(zdim)
  res.pca.scores <- data.frame(res.pca$x)
  res.pca.eig <- data.frame(get_eigenvalue(res.pca))
  # get percentage of variance explained by components displayed on x and y axes
  xvarianceperc <- round(res.pca.eig[xdim, 2], 1)
  yvarianceperc <- round(res.pca.eig[ydim, 2], 1)
  zvarianceperc <- round(res.pca.eig[zdim, 2], 1)

  #xaxis <- paste("coord.Dim.",xdim,sep="")
  #yaxis <- paste("coord.Dim.",ydim,sep="")
  p <- plot_ly(res.pca.scores, x = res.pca.scores[[xdim]], y = res.pca.scores[[ydim]], z = res.pca.scores[[zdim]], text=row.names(res.pca.scores),
              color = samplemetadata[samplemetadata[,SampleName] %in% row.names(res.pca.scores), GroupID],
              type = "scatter3d", mode = "markers", marker = list(size = markersize))

  p <- layout(p,
              scene = list(
              xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep="")),
              yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep="")),
              zaxis = list(title = paste("PC ", zdim, " (", zvarianceperc, "%)", sep=""))
              )
             )
  return(p)
}
