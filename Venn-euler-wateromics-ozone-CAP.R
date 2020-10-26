#modes possibles à paramétrer :
# 2D :
#scatter :
# 1 sample : scatter plot with color ramp
# >=1 samples: scatter plot with one color per sample
# bubble plot :
# 1 sample with color ramp?
# 2 or more samples with one color per sample
# 3D :
#


#plot marker if intensity higher than defined threshold in any sample
threshold <- 100000
sel_markers <- tdt[apply(tdt[, 6:ncol(tdt)], MARGIN = 1, function(x) any(x > threshold)), ]
sel_markers[,.(plot(RetentionTime,`m/z`))]
typeof(tdt$`Blanc EUP 2 POS_replicate_1`)
str(tdt)
#Select one sample
sample1 <- "SIAAP 0gO3 POS_replicate_1"
dtsample1 <- sel_markers[,.(RetentionTime,`m/z`, intensity=as.numeric(get(sample1)))]
#Create a function to generate a continuous color palette
rbPal <- colorRampPalette(c('red','blue'))
typeof(dtsample1[,.(intensity)])
typeof(dtsample1$intensity)
#This adds a column of color values
# based on the y values
ColRamp <- rbPal(10)[as.numeric(cut(dtsample1$intensity, breaks = 200))]
dtsample1[,.(plot(RetentionTime,`m/z`, pch=20, col=ColRamp))]
plot(dtsample1$RetentionTime,dtsample1$`m/z`,col=ColRamp)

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

tdf <- tdfsub
tdfsubtwosamples <- subset(tdfsub,tdfsub[,12]>0 | tdfsub[,13]>0)
tdfsubsample1 <- subset(cbind(tdf[,1:3],tdf[,12]),tdf[,12]>0)
tdfsubsample2 <- subset(cbind(tdf[,1:3],tdf[,13]),tdf[,13]>0)
plot(tdfsubsample1[,1]~tdfsubsample1[,2],pch=20)
points(tdfsubsample2[,1]~tdfsubsample2[,2],col='red', pch=20)
#or :
symbols(x=tdfsubsample1[,1], y=tdfsubsample1[,2], circles=tdfsubsample1[,4], inches=1/5, bg="steelblue2", fg=NULL)
symbols(x=tdfsubsample2[,1], y=tdfsubsample2[,2], circles=tdfsubsample2[,4], inches=1/5, bg="tomato", fg=NULL, add=T)
library("rgl")
library(car)
library(plot3D)
library(plot3Drgl)
plot3d(tdfsubsample1, type="s", radius = scaling*50)
plot3d(tdfsubsample2,type="s", radius = ss(tdfsubsample2[,4])*50, col="red",add=T)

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

library(scatterplot3d)
library(plotrix) # for rescale()
with(mtcars, 
     scatterplot3d(disp, 
                   hp, 
                   wt, 
                   cex.symbol = rescale(qsec, c(.5, 5)), # .5 <= size <= 5
                   color = "#00000066", # overplotting, so add transparency 
                   pch = 19)
)

tdfsample1 <- as.data.frame(tdfsubsample1)
tdfsample2 <- as.data.frame(tdfsubsample2)

plotly3Dscatter(tdfsample1, tdfsample2)
plotly2Dscattergl(dtsample1)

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




set.seed(101)
dd <- data.frame(x=rnorm(100),y=rnorm(100),z=rnorm(100),
                 c=rnorm(100),s=rnorm(100))
ss <- function(x) scale(x,center=min(x),scale=diff(range(x)))
cvec <- apply(colorRamp(c("red","blue"))(ss(dd$c))/255,1,
              function(x) rgb(x[1],x[2],x[3]))
with(dd,plot3d(x,y,z,type="s",radius=ss(s), col=cvec))


library(parallel)
detectCores()
scaling <- ss(tdfsubsample1[,4])
f <- function(i) {
  plot3d(i, type="s", radius = scaling*50)
}
hi <- hist(tdfsubsample1[,4], breaks=20)
hi
summary(tdfsubsample1[,4])
#définir un seuil pour l'affichage des spheres (trop lourd si trop de spheres)
tdfsubsamplecut1 <- tdfsubsample1[-which(tdfsubsample1[,4]<5000),]
tdfsubsamplecut2 <- tdfsubsample2[-which(tdfsubsample2[,4]<5000),]
system.time(mapply(tdfsubsample1, f))
plot3d(tdfsubsamplecut1, type="s", radius = ss(tdfsubsamplecut1[,4])*50)
plot3d(tdfsubsamplecut2, type="s", radius = ss(tdfsubsamplecut2[,4])*50, col="red",add=T)

# travail sur échantillons PFA SIAAP

tdtlab <- tdt
tdtlab[,`V3-S_replicate_1`:=NULL]
tdtlabmatrix <- tdtlab[,7:12]
samplemetadatalab <- samplemetadatalab[(2:7),]

tdtindus <- tdt
tdtindus[, `pool_replicate_1`:=NULL]

library(data.table)  
fGroups3 <- readRDS("fGroups3.rds")
tdtmatrix <- tdt[,-(1:5)]
fGroups3PFAneg@groups <- transpose(dtstackfiltereddcast)
samplemetadatalab$path <- rep("path")
fGroups3PFAneg@analysisInfo$group <- c(rep("blanc", 3), rep("V0.3",3), rep("V0.2-d", 3), 
                                       rep("V3", 3), rep("V0.1", 3), rep("V0.4-d2", 3), 
                                       rep("V2", 3), rep("Sc1", 3), rep("V3-d", 3), 
                                       rep("V0.2", 3), "blanc", rep("V0.4-d1", 3), rep("Sc2", 3),
                                       rep("V2-d", 3), rep("Sc2-d", 3), rep("V0.3-d", 3), 
                                       rep("V4-d1", 3), rep("Sc1-d", 3), rep("V4-d2", 3), 
                                       rep("V1", 3), rep("V0.1-d", 3), rep("V1-d", 3), 
                                       rep("blanc",4), rep("pool", 3), "blanc", rep("EI", 6))
test <- tdtlabmatrix
test[] <- replace(row.names(test)[row(test)], !test, 0)
View(test)

fGroups3@ftindex <- transpose(test)

fGroups3PFApos <- fGroups3PFAneg
fGroups3PFApos@groups <- transpose(dtstackfiltereddcast)

fGroups3PFApos@analysisInfo$analysis <- NULL 
fGroups3PFApos@analysisInfo$group <- NULL
fGroups3PFApos@analysisInfo$ref <- NULL
fGroups3PFApos@analysisInfo$path <- NULL
fGroups3PFApos@analysisInfo <- data.frame(path=rep("path", 67),
                                    analysis=samplemetadata$SampleName,
                                    group=samplemetadata$GroupID, 
                                    ref=rep("blanc", 67), 
                                    stringsAsFactors=FALSE) 

fGroups3PFApos@analysisInfo$group <- c("blanc", rep("V0.3", 3), rep("V0.3-d",3), rep("V0.1", 3), 
                                       rep("V0.1-d", 3), rep("Sc1", 3), rep("Sc1-d", 3), 
                                       rep("V0.2", 3), rep("V0.2-d", 3), "blanc", rep("V2", 3), 
                                       rep("V2-d", 2), rep("Sc2", 3), rep("Sc2-d", 3),
                                       rep("V3", 3), rep("V3-d", 3), rep("V0.4-d1", 3), 
                                       rep("V0.4-d2", 3), rep("V4-d1", 3), rep("V4-d2", 3), 
                                       rep("V1", 3), rep("V1-d", 3), 
                                       rep("blanc",3), rep("pool", 3))
library(data.table)
test <- as.data.frame(dtstackfiltereddcast)
test[] <- replace(row.names(test)[row(test)], !test, 0)
View(test)
test <- as.data.table(test)

fGroups3PFApos@ftindex <- transpose(test)
saveRDS(fGroups3, "fGroups3PFAneg.rds")


plotVenn(fGroups3PFAneg, which = c("V0.3","V0.3-d"))
plotVenn(fGroups3PFApos, which = c("V0.3","V0.3-d"))
# avec cette méthode par patroon qui prend en compte les triplicats, on obtient : 
# ech V0.1 mode neg 207/443/50
# ech V0.1 mode pos 8051/4575/733
# ech V0.3 mode neg 418/460/48
# ech V0.3 mode pos 7804/4136/833

V01 <- cbind(tdtlab[,13],tdtlab[,16])

library(dplyr)
dtstackfiltered <- tdtstack[value>10000]
# number of peaks with intensity > threshold in at least one sample
dtstackfiltereddcast <- dcast(dtstackfiltered, PrimaryId ~ sample, fill=0)
 #dtstackfiltereddcast <- dtstackfiltereddcast[,-1]


# utilisé pour le rapport SIAAP et l'ouvrage IWA (pas de prise en compte des triplicats)
library(limma)

venncount <- vennCounts(dtstackfiltereddcast[,c(4,44)])
venncount

# ech V0.1 rep1 pos 5887/3798/640
# ech V0.3 rep1 pos 6618/3350/719
# ech V0.1 rep1 neg 175/418/50
# ech V0.3 rep2 neg 357/385/35
# ech V0.3 rep1 neg 366/392/45

vennDiagram(venncount)
#diagramme d'Euler (sans les nombres de valeurs)
library(venneuler)
ve <- venneuler(venncount)
plot(ve)

meanmz <- dtstackfiltered[,mean(`m/z`), by = sample]
meanrt <- dtstackfiltered[,mean(RetentionTime), by = sample]

# reorganiser toute cette partie suivante, pour faire les choses par duo d'échantillon avant/après
# pour pouvoir par exemple compter le nombre de markers (nrow) uniques avant/après
# et ensuite tracer un barchart avec les valeurs +/- sd sur 3 réplicats (même graph que publi IWA mais avec pics uniques)
# pour l'appli: set reference, donner possibilité de montrer différences avec plusieurs échantillons à la fois (marqueurs qui apparaissent dans chaque échantillon)
V03 <- dtstackfiltereddcast[,c("PrimaryId",'V0.3-S_replicate_1', 'V0.3-d-S_replicate_1','V0.3-S_replicate_2', 'V0.3-d-S_replicate_2','V0.3-S_replicate_3', 'V0.3-d-S_replicate_3'), with=F]
V01 <- dtstackfiltereddcast[,c("PrimaryId",'V0.1-S_replicate_1', 'V0.1-d-S_replicate_1','V0.1-S_replicate_2', 'V0.1-d-S_replicate_2','V0.1-S_replicate_3', 'V0.1-d-S_replicate_3'), with=F]
V02 <- dtstackfiltereddcast[,c("PrimaryId",'V0.2-S_replicate_1', 'V0.2-d-S_replicate_1','V0.2-S_replicate_2', 'V0.2-d-S_replicate_2','V0.2-S_replicate_3', 'V0.2-d-S_replicate_3'), with=F]
V1 <- dtstackfiltereddcast[,c("PrimaryId",'V1-S_replicate_1', 'V1-d-S_replicate_1','V1-S_replicate_2', 'V1-d-S_replicate_2','V1-S_replicate_3', 'V1-d-S_replicate_3'), with=F]
V2 <- dtstackfiltereddcast[,c("PrimaryId",'V2-S_replicate_1', 'V2-d-S_replicate_1','V2-S_replicate_2', 'V2-S_replicate_3', 'V2-d-S_replicate_3'), with=F]
V3 <- dtstackfiltereddcast[,c("PrimaryId",'V3-S_replicate_1', 'V3-d-S_replicate_1','V3-S_replicate_2', 'V3-d-S_replicate_2','V3-S_replicate_3', 'V3-d-S_replicate_3'), with=F]


V03dunique <- V03[`V0.3-d-S_replicate_3` != 0 & `V0.3-d-S_replicate_2` != 0 & `V0.3-d-S_replicate_1` != 0 & `V0.3-S_replicate_3` == 0 & `V0.3-S_replicate_2` == 0 & `V0.3-S_replicate_1` == 0]
V03unique <- V03[`V0.3-S_replicate_3` != 0 & `V0.3-S_replicate_2` != 0 & `V0.3-S_replicate_1` != 0 & `V0.3-d-S_replicate_3` == 0 & `V0.3-d-S_replicate_2` == 0 & `V0.3-d-S_replicate_1` == 0]
V01dunique <- V01[`V0.1-d-S_replicate_3` != 0 & `V0.1-d-S_replicate_2` != 0 & `V0.1-d-S_replicate_1` != 0 & `V0.1-S_replicate_3` == 0 & `V0.1-S_replicate_2` == 0 & `V0.1-S_replicate_1` == 0]
V01unique <- V01[`V0.1-S_replicate_3` != 0 & `V0.1-S_replicate_2` != 0 & `V0.1-S_replicate_1` != 0 & `V0.1-d-S_replicate_3` == 0 & `V0.1-d-S_replicate_2` == 0 & `V0.1-d-S_replicate_1` == 0]
V02dunique <- V02[`V0.2-d-S_replicate_3` != 0 & `V0.2-d-S_replicate_2` != 0 & `V0.2-d-S_replicate_1` != 0 & `V0.2-S_replicate_3` == 0 & `V0.2-S_replicate_2` == 0 & `V0.2-S_replicate_1` == 0]
V02unique <- V02[`V0.2-S_replicate_3` != 0 & `V0.2-S_replicate_2` != 0 & `V0.2-S_replicate_1` != 0 & `V0.2-d-S_replicate_3` == 0 & `V0.2-d-S_replicate_2` == 0 & `V0.2-d-S_replicate_1` == 0]
V1dunique <- V1[`V1-d-S_replicate_3` != 0 & `V1-d-S_replicate_2` != 0 & `V1-d-S_replicate_1` != 0 & `V1-S_replicate_3` == 0 & `V1-S_replicate_2` == 0 & `V1-S_replicate_1` == 0]
V1unique <- V1[`V1-S_replicate_3` != 0 & `V1-S_replicate_2` != 0 & `V1-S_replicate_1` != 0 & `V1-d-S_replicate_3` == 0 & `V1-d-S_replicate_2` == 0 & `V1-d-S_replicate_1` == 0]
V2dunique <- V2[`V2-d-S_replicate_3` != 0 & `V2-d-S_replicate_1` != 0 & `V2-S_replicate_3` == 0 & `V2-S_replicate_2` == 0 & `V2-S_replicate_1` == 0]
V2unique <- V2[`V2-S_replicate_3` != 0 & `V2-S_replicate_2` != 0 & `V2-S_replicate_1` != 0 & `V2-d-S_replicate_3` == 0 & `V2-d-S_replicate_1` == 0]
V3dunique <- V3[`V3-d-S_replicate_3` != 0 & `V3-d-S_replicate_2` != 0 & `V3-d-S_replicate_1` != 0 & `V3-S_replicate_3` == 0 & `V3-S_replicate_2` == 0 & `V3-S_replicate_1` == 0]
V3unique <- V3[`V3-S_replicate_3` != 0 & `V3-S_replicate_2` != 0 & `V3-S_replicate_1` != 0 & `V3-d-S_replicate_3` == 0 & `V3-d-S_replicate_2` == 0 & `V3-d-S_replicate_1` == 0]

library(dplyr)
V03duniquevarmeta <- inner_join(tdt[,1:4], V03dunique[,1])
V03uniquevarmeta <- inner_join(tdt[,1:4], V03unique[,1])
V01duniquevarmeta <- inner_join(tdt[,1:4], V01dunique[,1])
V01uniquevarmeta <- inner_join(tdt[,1:4], V01unique[,1])
V02duniquevarmeta <- inner_join(tdt[,1:4], V02dunique[,1])
V02uniquevarmeta <- inner_join(tdt[,1:4], V02unique[,1])
V1duniquevarmeta <- inner_join(tdt[,1:4], V1dunique[,1])
V1uniquevarmeta <- inner_join(tdt[,1:4], V1unique[,1])
V2duniquevarmeta <- inner_join(tdt[,1:4], V2dunique[,1])
V2uniquevarmeta <- inner_join(tdt[,1:4], V2unique[,1])
V3duniquevarmeta <- inner_join(tdt[,1:4], V3dunique[,1])
V3uniquevarmeta <- inner_join(tdt[,1:4], V3unique[,1])

uniquemeansbef <- as.data.frame.list(colMeans(V01uniquevarmeta[,2:4]))
uniquemeansbef <- rbind(uniquemeansbef, colMeans(V02uniquevarmeta[,2:4]))
uniquemeansbef <- rbind(uniquemeansbef, colMeans(V03uniquevarmeta[,2:4]))
uniquemeansbef <- rbind(uniquemeansbef, colMeans(V1uniquevarmeta[,2:4]))
uniquemeansbef <- rbind(uniquemeansbef, colMeans(V2uniquevarmeta[,2:4]))
uniquemeansbef <- rbind(uniquemeansbef, colMeans(V3uniquevarmeta[,2:4]))
colMeans(uniquemeansbef)

uniquemeans <- as.data.frame.list(colMeans(V01duniquevarmeta[,2:4]))
uniquemeans <- rbind(uniquemeans, colMeans(V02duniquevarmeta[,2:4]))
uniquemeans <- rbind(uniquemeans, colMeans(V03duniquevarmeta[,2:4]))
uniquemeans <- rbind(uniquemeans, colMeans(V1duniquevarmeta[,2:4]))
uniquemeans <- rbind(uniquemeans, colMeans(V2duniquevarmeta[,2:4]))
uniquemeans <- rbind(uniquemeans, colMeans(V3duniquevarmeta[,2:4]))
colMeans(uniquemeans)

nmarkersbef <- as.data.frame(nrow(V01unique))
nmarkersbef <- rbind(nmarkersbef, nrow(V02unique)) 
nmarkersbef <- rbind(nmarkersbef, nrow(V03unique)) 
nmarkersbef <- rbind(nmarkersbef, nrow(V1unique)) 
nmarkersbef <- rbind(nmarkersbef, nrow(V2unique)) 
nmarkersbef <- rbind(nmarkersbef, nrow(V3unique)) 
colMeans(nmarkersbef)

imarkersbef <- as.data.frame(mean(colSums(V01unique[,c(2,4,6)])))
imarkersbef <- rbind(imarkersbef, mean(colSums(V02unique[,c(2,4,6)]))) 
imarkersbef <- rbind(imarkersbef, mean(colSums(V03unique[,c(2,4,6)]))) 
imarkersbef <- rbind(imarkersbef, mean(colSums(V1unique[,c(2,4,6)]))) 
imarkersbef <- rbind(imarkersbef, mean(colSums(V2unique[,c(2,4,6)]))) 
imarkersbef <- rbind(imarkersbef, mean(colSums(V3unique[,c(2,4,6)]))) 
colMeans(imarkersbef)

nmarkers <- as.data.frame(nrow(V01dunique))
nmarkers <- rbind(nmarkers, nrow(V02dunique)) 
nmarkers <- rbind(nmarkers, nrow(V03dunique)) 
nmarkers <- rbind(nmarkers, nrow(V1dunique))
nmarkers <- rbind(nmarkers, nrow(V2dunique)) 
nmarkers <- rbind(nmarkers, nrow(V3dunique)) 
colMeans(nmarkers)


imarkers <- as.data.frame(mean(colSums(V01dunique[,c(3,5,7)])))
imarkers <- rbind(imarkers, mean(colSums(V02dunique[,c(3,5,7)]))) 
imarkers <- rbind(imarkers, mean(colSums(V03dunique[,c(3,5,7)]))) 
imarkers <- rbind(imarkers, mean(colSums(V1dunique[,c(3,5,7)]))) 
imarkers <- rbind(imarkers, mean(colSums(V2dunique[,c(3,5)]))) 
imarkers <- rbind(imarkers, mean(colSums(V3dunique[,c(3,5,7)]))) 
colMeans(imarkers)
plot(V02uniquevarmeta[,2]~V02uniquevarmeta[,3],pch=20)
points(V02duniquevarmeta[,2]~V02duniquevarmeta[,3],col='red', pch=20)
#or :
symbols(x=tdfsubsample1[,1], y=tdfsubsample1[,2], circles=tdfsubsample1[,4], inches=1/5, bg="steelblue2", fg=NULL)
symbols(x=tdfsubsample2[,1], y=tdfsubsample2[,2], circles=tdfsubsample2[,4], inches=1/5, bg="tomato", fg=NULL, add=T)


