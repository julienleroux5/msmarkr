#ACP
pcaCalc <- function(dt, scale){

library("FactoMineR")
library("factoextra")

res.pca <- PCA(t(dt), scale.unit = scale,  graph = FALSE)
return(res.pca)
}

pcaPlot <- function(res.pca, xdim, ydim, samplemetadata){

  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  res.pcascores <- data.frame(res.pca$ind)
  res.pcaeig <<- data.frame(res.pca$eig)
  # get percentage of variance explained by components displayed on x and y axes
  xvarianceperc <- round(res.pcaeig[xdim, 2], 1)
  yvarianceperc <- round(res.pcaeig[ydim, 2], 1)

cat(file=stderr(), "variance value", round(res.pcaeig[xdim, 2], 1), "\n")

  xaxis <- paste("coord.Dim.",xdim,sep="")
  yaxis <- paste("coord.Dim.",ydim,sep="")
  p <- plot_ly(res.pcascores, x = res.pcascores[[xaxis]], y = res.pcascores[[yaxis]], text=row.names(res.pcascores),
              color = samplemetadata[samplemetadata[,SampleName] %in% row.names(res.pcascores), GroupID],
               type= "scattergl", mode = "markers", marker = list(size = 11))

  p <- layout(p,
              xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep="")),
              yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep=""))
              )
  return(p)
}
screePlot <- function(res.pca){

  res.pcaeig <- data.frame(res.pca$eig)

  p <- plot_ly(x= row.names(res.pcaeig[1:6,]), y = res.pcaeig[1:6, 2],
               type= "bar")

#  p <- layout(p,
#              xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep="")),
#              yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep="")),
#              )
  return(p)
}
#fviz_screeplot(res.pca, addlabels = TRUE, ylim = c(0, 50))
#fviz_contrib(res.pca, choice = "var", axes = 1, top = 100)
#fviz_contrib(res.pca, choice = "ind", axes = 1, top = 10)
