#datamatrix<-dataTable0[[1]]
#variablemetadata<-datamatrix[,1:5]
#samplemetadata<-dataTable0[[2]]
#datamatrix<-datamatrix[,-(2:5)]

#======Number of features per sample
NbMarker<-function(datamatrix, samplemetadata){
  #cat(file=stderr(), head(datamatrix), "\n")
  datamatrix<-datamatrix[,-(2:5)]
  Number<-as.data.table(colSums(datamatrix > 0))
  Number<-Number[-1,]
  Number$sample<-sort(samplemetadata$GroupID)
  Number<-setDT(Number)[, mean(V1), by=sample]
  fig <- plot_ly(
    x = Number$sample,
    y = Number$V1,
    type = "bar"
  )
  fig <- fig %>% layout(yaxis = list(title = 'Number of markers'), xaxis = list(title = 'Samples'))
  return(fig)
}


#=====Distribution panel

#samplelist<-c("Bassin aux bois_replicate_1", "Bassin St Gervais_replicate_1", "Bassin Grd Quevilly_replicate_1")
#datamatrix<-dataTable0[[1]]
#distributionaxis<-"Area"

distribution<-function(datamatrix, samplelist, distributionaxis){
  selectedsampledata <- datamatrix[, c("RetentionTime", "m/z", "DriftTime", noquote(samplelist)), with=F]
  datastack2 <- melt(selectedsampledata, id=c("RetentionTime","m/z","DriftTime"))
  datastack2<-datastack2%>%dplyr::filter(value>0)
  if(distributionaxis==1){xaxis <- datastack2$`m/z`; bin=10; xaxistitle<-"m/z"}
  if(distributionaxis==2){xaxis <- datastack2$RetentionTime; bin=15; xaxistitle<-"Retention Time (min)"}
  if(distributionaxis==3){xaxis <- datastack2$DriftTime; bin=15; xaxistitle<-"Drift Time (ms)"}
  if(distributionaxis==4){xaxis <- log10(datastack2$value); bin=15; xaxistitle<-"log(Area)"}
  
  p<-plot_ly(alpha=0.5,
             type='histogram',
             x=xaxis,
             split = datastack2$variable,
             nbinsx=bin)
  
  p <- p%>% plotly::layout(barmode="overlay",
                   bargap=0.1, xaxis=list(title=xaxistitle), yaxis=list(title="Counts"))
  return(p)
}



#========Average table panel
#samplelist<-c("Prox aval_replicate_1_2", "darse bois a2_replicate_1_3", "blanc_replicate_1" )
#datamatrix<-dataTable0[[1]]

Propaverage<-function(datamatrix, samplelist){
  selectedsampledata <- datamatrix[, c("m/z", "RetentionTime","DriftTime", noquote(samplelist)), with=F]
  datastack3 <- melt(selectedsampledata, id=c("m/z","RetentionTime", "DriftTime"))
  datastack3 <- datastack3%>%dplyr::filter(value>0)
  datastack3 <- datastack3%>%select(variable, everything())
  average <- aggregate(datastack3[, 2:5], list(datastack3$variable), mean)
  colnames(average)<-cbind("Sample","Average m/z", "Average Retention Time (min)", "Average Drift Time (ms)", "Average Area")
  return(average)
}
