#dt<-fread("C:/Users/167160/CloudStation/Code/markertable from UNIFI/markertable-lubrizol-eau-c18pos.csv")

#datamatrix<-dataTable0()[[1]]
#variablemetadata <- datamatrix[,1:5]
#datamatrix<-datamatrix[,-(2:5)]
#samplemetadata<-dataTable0()[[2]]

#dt<-fread("datamatrix.tsv")
#variablemetadata<-fread("variablemetadata.tsv")
#samplemetadata<-fread("samplemetadata.tsv")


#dt=datamatrix
repfilter<-function(dt, variablemetadata, samplemetadata){
  group <- as.factor(samplemetadata$GroupID)
  #nlevels(group)
  #levels(group)[11]

  #create replicate filtered table
  tdtfiltered <- data.table(NULL)
  tdt<-data.table(NULL)
  for(i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[,GroupID %in% levels(group)[i]], SampleName]
    tdt <- dt[, names(dt)[names(dt) %in% samplenames], with=F]
    test <- rowSums(tdt>0)
    tdt[test<ncol(tdt)] <- 0
    colSums(tdt > 0)
    tdtfiltered <- cbind(tdtfiltered, tdt)
  }
  tdtfiltered[] <- lapply(tdtfiltered, as.numeric)
  tdtfiltered <- cbind(dt[,1], tdtfiltered)
  tdtfiltered<-tdtfiltered%>%filter_if(is.numeric, any_vars(.>0))%>%as.data.table()
  tdtfiltered<-merge(variablemetadata, tdtfiltered, by = "PrimaryId")
  dtfilteredlist <- list(tdtfiltered, samplemetadata)
  return(dtfilteredlist)
}


#substract blank sample en cours
substractblank<-function(dt, samplemetadata){
  blank<-samplemetadata[SampleType=="blank", SampleName]
  dt<-dt%>%filter((dt[, names(dt)[names(dt) %in% blank]])==0)
  return(dt)
}




#
# #replace all zero values by min value (~ LD of a marker)
# min<-apply(tdtfiltered[,2:length(tdtfiltered)], 1, FUN = function(x) {min(x[x > 0])})
# #for each column, replace 0 values by min value of the line
# for(j in 2:length(tdtfiltered)) {
#   i1 <- tdtfiltered[[j]]==0
#   set(tdtfiltered, i=which(i1), j=j, value = min[i1])
# }
