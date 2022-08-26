## Group comparison
#------------------

#datamatrix<-dtlist[[1]]
#samplemetadata<-dataTable0[[2]]
#samplenames <- "blanc_replicate_1"

Grpcomp<-function(datamatrix, samplemetadata, Graphtype, intensitythreshold){

  group <- as.factor(samplemetadata$Compgroup) #GroupID

  dt <- as.data.table(datamatrix[,PrimaryId])
  colnames(dt)<-"PrimaryId"
  # calculate intensity mean for each marker in each group
  for(i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[,Compgroup %in% levels(group)[i]], SampleName] #GroupID
    tdt <- datamatrix[, names(datamatrix)[names(datamatrix) %in% samplenames], with=F]
    tdt[,mean:=rowMeans(.SD)]
    dt <- cbind(dt, tdt$mean)
    names(dt)[names(dt) == "V2"] <- levels(group)[i]
  }

  # datastack <- melt(datamatrix, id=c("PrimaryId","RetentionTime","mz","DriftTime"))
  dt <- melt(dt, id=c("PrimaryId"))
  dt <- dt[dt[, .SD[, value] > intensitythreshold]]
  dt <- dcast(dt, PrimaryId ~ variable, value.var = "value")
  dt[is.na(dt)] <- 0

  #dt<-dt[,1:6]
  if (Graphtype==1){
    #Venn
    dt2<-dt[,-1]
    dt2<-dt2>0
    a<-vennCounts(dt2)
    color<- brewer.pal(5,"Set2")
    p <- vennDiagram(a, circle.col = color)
  }

  if (Graphtype==2){
    #euler
    dt2<-dt[,-1]
    dt2<-dt2>0
    p<-plot(euler(dt2, shape = "ellipse"),edges = list(col = "black"), labels=F, legend = list(labels = colnames(dt2)),
            fontsize = 20, quantities = list(col = "black" ,fontsize = 15), fill= list(fill = brewer.pal(5,"Set2"), alpha=0.6))
  }

  if (Graphtype==3){
    #Upset
    dt2<-dt[,-1]
    dt2[dt2!=0]<-1
    p<-upset(dt2, sets = colnames(dt2), mb.ratio = c(0.55, 0.45), order.by = "freq", nintersects = NA,
             main.bar.color = "dodgerblue3", sets.bar.color = "dodgerblue3", matrix.color= "dodgerblue3",
             text.scale = c(3, 2, 3, 2, 3, 3))
  }

  return(p)
}
