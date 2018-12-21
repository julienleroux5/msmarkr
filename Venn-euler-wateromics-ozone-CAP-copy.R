#charger les données avec fread (beaucoup plus rapide que read.csv)
library(data.table)
MarkerTable_ozone_cap_pos <- fread("MarkerTable-roulepur-ozone-pos.csv")
df <- as.data.frame(MarkerTable_ozone_cap_pos)
rownames(df) <- df$PrimaryId

df <- df[,-(1:9)]
tdf <- t(df)
plot(tdf[,1]~tdf[,2])

df <- df[-(1:4),]
nrow(df)
rownames(df[1,])



#enlever les marqueurs présents dans le blanc (ATTENTION il faut que le blanc soit dans la ligne indiquée dans la commande suivante) de toutes les données
dfsub <- df[,-which(df[5,]!=0)]
tdfsub <- t(dfsub)
plot(tdfsub[,1]~tdfsub[,2]) # graph de tous les marqueurs de tous les échantillons sauf le blanc

#ACP 
library("FactoMineR")
library("factoextra")
tdf2 <- tdf[,-20]
tdf3 <- tdf2[,5:19] / apply(tdf2[,5:19], 2, sum)  # => normalisation, même chose que scale.unit dans factominer 

res.pca <- PCA(t(tdf2[,5:19]), scale.unit = T,  graph = FALSE)
fviz_pca(res.pca)
fviz_pca_ind(res.pca)

fviz_screeplot(res.pca, addlabels = TRUE, ylim = c(0, 50))
fviz_contrib(res.pca, choice = "var", axes = 1, top = 100)
fviz_contrib(res.pca, choice = "ind", axes = 1, top = 10)

datamatrix <- as.matrix(datamatrix)
datamatrixdf <- as.data.frame(datamatrix)
res.pca2 <- PCA(t(datamatrix),  graph = FALSE)
fviz_pca_ind(res.pca2)

tdfsubtwosamples <- subset(tdfsub,tdfsub[,12]>0 | tdfsub[,13]>0)
tdfsubsample1 <- subset(cbind(tdfsubtwosamples[,1:3],tdfsubtwosamples[,12]),tdfsubtwosamples[,12]>0)
tdfsubsample2 <- subset(cbind(tdfsubtwosamples[,1:3],tdfsubtwosamples[,13]),tdfsubtwosamples[,13]>0)
plot(tdfsubsample1[,1]~tdfsubsample1[,2],pch=20)
points(tdfsubsample2[,1]~tdfsubsample2[,2],col='red', pch=20)
#or :
symbols(x=tdfsubsample1[,1], y=tdfsubsample1[,2], circles=tdfsubsample1[,4], inches=1/5, bg="steelblue2", fg=NULL)
symbols(x=tdfsubsample2[,1], y=tdfsubsample2[,2], circles=tdfsubsample2[,4], inches=1/5, bg="tomato", fg=NULL, add=T)
library("rgl")
library(car)
library(plot3D)
library(plot3Drgl)
plot3d(tdfsubsample1, size=2)
plot3d(tdfsubsample2,col="red",add=T)

plot3d(cbind(tdfsubsample1[,1:2],tdfsubsample1[,4]))
plot3d(cbind(tdfsubsample2[,1:2],tdfsubsample2[,4]),col="red",add=T)

tdfsubsample3d <- cbind(tdfsubsample1[,1:2],tdfsubsample1[,4])
scatter3d(tdfsubsample1[,1],tdfsubsample1[,2],tdfsubsample1[,3], surface=F, point.col="black")

#mettre deux échantillons sur meme graph 3D avec scatter3d et scatter 3D?

scatter3D(tdfsubsample1[,1],tdfsubsample1[,2],tdfsubsample1[,3], colvar=tdfsubsample1[,4])
scatter3D(tdfsubsample2[,1],tdfsubsample2[,2],tdfsubsample2[,3], colvar=tdfsubsample2[,4])
library("plot3Drgl")
plotrgl()

library(plotly)

tdfsample1 <- as.data.frame(tdfsubsample1)
tdfsample2 <- as.data.frame(tdfsubsample2)

plotly3Dscatter(tdfsample1, tdfsample2)
plotly2Dscattergl(tdfsample1)

#répartition des masses
hist(tdfsubsample1[,1],breaks=20, col=rgb(0, 0, 1, 1), xlim=c(0,1000))
hist(tdfsubsample2[,1], add=T,col=rgb(0, 1, 0, 0.3),breaks=20, xlim=c(0,1000))

#compter nombres de marqueurs présents dans deux échantillons (avec seuil d'intensité fixé)

ncol(dfsub[,which(dfsub[6,]>2500)])
ncol(dfsub[,which(dfsub[7,]>2500)])

# comparer les intensités de tous les marqueurs (y compris nuls)
tdfsub2 <- t(dfsub[c(6,7),])
boxplot(tdfsub2, ylim=c(0,10000))
summary(tdfsub2)
t.test(tdfsub2)

# même principe de comparaison mais des marqueurs présents en intensité supérieure au seuil défini, soit dans l'un soit dans l'autre)
tdfsub3 <- subset(tdfsub2,tdfsub2[,1]>2500 | tdfsub2[,2]>2500)
boxplot(tdfsub3, ylim=c(0,30000))

#filtrer les valeurs non nulles (retourne une colonne avec des booléens, puis réassemble le tout en matrice)

x=NULL
y=NULL
  for (i in 1:nrow(df2)) {
    xsamplename <- rownames(df2[i,])
    y.i <- (df2[i,] > 0)
    x <- rbind(x,y.i)
  }
x <- as.data.frame(x)
tx <- t(x)

# enlever les marqueurs qui sont nuls dans tous les échantillons d'une sélection puis boxplots
df3 <- df2[c(2,3,4,5,6),]
tdf3 <- t(df3[,colSums(df3 != 0)>0])
boxplot(tdf3, ylim=c(0,5000),range=10)
summary(tdf3)

# enlever les marqueurs qui sont nuls dans tous les échantillons d'une sélection puis boxplots
df3 <- df2[c(2,3,4,5,6),]
tdf3 <- t(df3[,colSums(df3 != 0)>0])
boxplot(tdf3, ylim=c(0,5000),range=10)
summary(tdf3)

#généner et afficher un tableau comparant le nombre de valeurs communes aux échantillons
library(limma)
venncount <- vennCounts(tx)
venncount

venncount2 <- vennCounts(tx[,c(2,3,6)])
venncount2

#afficher le diagramme de Venn (avec les nombres de valeurs dans chaque échantillon et aux intersections)
vennDiagram(venncount2)
#diagramme d'Euler (sans les nombres de valeurs)
library(venneuler)
ve <- venneuler(venncount2)
plot(ve)


#isoler marqueurs communs (différents de 0) à deux cercles (ne prend pas en compte les pics apparus ou complètement disparus)
# ici avec les echantillons des lignes 2 et 6
dftwosamples <- df2[c(2,6),]

dfmarqueurscommuns <- dftwosamples[,which(dftwosamples[1,]!=0)]
dfmarqueurscommuns <- dfmarqueurscommuns[,which(dfmarqueurscommuns[2,]!=0)]


#transposer le tableau des marqueurs communs pour comparer les intensités
tdfcommuns <- t(dfmarqueurscommuns)
boxplot(tdfcommuns, ylim=c(0,1000000),range=5)
summary(tdfcommuns)
t.test(tdfcommuns)
wilcox.test(tdfcommuns)
#graph des moyennes (barplot)
barplottable <- cbind(mean(tdfcommuns[,1]),mean(tdfcommuns[,2]))
barplot(barplottable)

#afficher les histogrammes sous forme de lignes (densité) pour les deux échantillons (pas terrible)
plot(density(tdfcommuns[,1]),xlim=c(0,10000))
points(density(tdfcommuns[,2]),type='l',col='red',xlim=c(0,10000))

#afficher les valeurs sous forme de 2 univariate scatterplots
x1=rep(1,nrow(tdfcommuns))
x2=rep(2,nrow(tdfcommuns))
plot(x1,tdfcommuns[,1],col='blue',xlim=c(0,3))
points(x2,tdfcommuns[,2], col='red')


