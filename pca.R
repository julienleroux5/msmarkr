#ACP
pcaCalc <- function(dt, scale){

library("FactoMineR")
library("factoextra")

res.pca <- PCA(t(dt), scale.unit = scale,  graph = FALSE)
return(res.pca)
}

pcaIndPlot <- function(res.pca, xdim, ydim, samplemetadata){

  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  res.pca.scores <- data.frame(res.pca$ind)
  res.pca.eig <- data.frame(res.pca$eig)
  # get percentage of variance explained by components displayed on x and y axes
  xvarianceperc <- round(res.pca.eig[xdim, 2], 1)
  yvarianceperc <- round(res.pca.eig[ydim, 2], 1)

  xaxis <- paste("coord.Dim.",xdim,sep="")
  yaxis <- paste("coord.Dim.",ydim,sep="")
  p <- plot_ly(res.pca.scores, x = res.pca.scores[[xaxis]], y = res.pca.scores[[yaxis]], text=row.names(res.pca.scores),
              color = samplemetadata[samplemetadata[,SampleName] %in% row.names(res.pca.scores), GroupID],
               type= "scattergl", mode = "markers", marker = list(size = 11))

  p <- layout(p,
              xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep="")),
              yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep=""))
              )
  return(p)
}
screePlot <- function(res.pca){

  res.pca.eig <- data.frame(res.pca$eig)

  p <- plot_ly(x= row.names(res.pca.eig[1:6,]), y = res.pca.eig[1:6, 2],
               type= "bar")

#  p <- layout(p,
#              xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep="")),
#              yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep="")),
#              )
  return(p)
}
pcaVarPlot <- function(res.pca, xdim, ydim) {
  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  res.pca.var <- data.frame(res.pca$var)
  
  xaxis <- paste("coord.Dim.",xdim,sep="")
  yaxis <- paste("coord.Dim.",ydim,sep="")
  p <- plot_ly(res.pca.var, x = res.pca.var[[xaxis]], y = res.pca.var[[yaxis]], text=row.names(res.pca.var),
               type= "scattergl", mode = "markers", marker = list(size = 3))
}
#fviz_screeplot(res.pca, addlabels = TRUE, ylim = c(0, 50))
#fviz_contrib(res.pca, choice = "var", axes = 1, top = 100)
#fviz_contrib(res.pca, choice = "ind", axes = 1, top = 10)
