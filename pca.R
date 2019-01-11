#ACP
pcaCalc <- function(dt){

library("FactoMineR")
library("factoextra")

#tdf3 <- tdf2[, 5:19] / apply(tdf2[,5:19], 2, sum)  # => normalisation, même chose que scale.unit dans factominer
res.pca <- PCA(t(dtf2[,6:ncol(dtf2)]), scale.unit = T,  graph = FALSE)

return(res.pca)
}

pcaPlot <- function(res.pca){
  fviz_pca(res.pca)
}
  #fviz_pca_ind(res.pca)

#fviz_screeplot(res.pca, addlabels = TRUE, ylim = c(0, 50))
#fviz_contrib(res.pca, choice = "var", axes = 1, top = 100)
#fviz_contrib(res.pca, choice = "ind", axes = 1, top = 10)

#datamatrix <- as.matrix(datamatrix)
#datamatrixdf <- as.data.frame(datamatrix)
#res.pca2 <- PCA(t(datamatrix),  graph = FALSE)
#fviz_pca_ind(res.pca2)
