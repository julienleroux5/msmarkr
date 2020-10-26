library(limma)
library(eulerr)
library(UpSetR)
library(RColorBrewer)

#datamatrix<-dataTable0[[1]]
#datamatrix<-datamatrix[,-(2:5)]
#samplemetadata<-dataTable0[[2]]


Grpcomp<-function(datamatrix, samplemetadata, Graphtype){
  dt<-as.data.table(datamatrix$PrimaryId)
  colnames(dt)<-"PrimaryId"
  group <- as.factor(samplemetadata$Compgroup) #GroupID
  for(i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[,Compgroup %in% levels(group)[i]], SampleName] #GroupID
    tdt <- datamatrix[, names(datamatrix)[names(datamatrix) %in% samplenames], with=F]
    tdt$mean <- apply(tdt,1,mean)
    dt <- cbind(dt, tdt$mean)
    names(dt)[names(dt) == "V2"] <- levels(group)[i]
  }
  
  #dt<-dt[,1:6]
  if (Graphtype==1){
    #Venn
    dt<-dt[,-1]
    dt<-dt>0
    a<-vennCounts(dt)
    color<- brewer.pal(5,"Set2")
    p<-vennDiagram(a, circle.col = color)
  }
  
  if (Graphtype==2){
    #euler
    dt<-dt[,-1]
    dt<-dt>0
    p<-plot(euler(dt, shape = "ellipse"),edges = list(col = "black"), labels=F, legend = list(labels = colnames(dt)),
            fontsize = 20, quantities = list(col = "black" ,fontsize = 15), fill= list(fill = brewer.pal(5,"Set2"), alpha=0.6))
  }
  
  if (Graphtype==3){
    #Upset
    dt<-dt[,-1]
    dt[dt!=0]<-1
    p<-upset(dt, sets = colnames(dt), mb.ratio = c(0.55, 0.45), order.by = "freq", nintersects = NA,
             main.bar.color = "dodgerblue3", sets.bar.color = "dodgerblue3", matrix.color= "dodgerblue3",
             text.scale = c(3, 2, 3, 2, 3, 3))
  }
  
  return(p)
}

