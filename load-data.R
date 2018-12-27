# vieille version d'import (lent) :
df <- read.csv("MarkerTable-roulepur.csv")



# nouvelle version plus rapide :
library(data.table)
dt <- fread("MarkerTable-ozone-pos.csv")

#dft <- t(df)
#transpose is much faster than t()
  #check with system.time(transpose(df)) and system.time(t(df))
  dtrows <- names(dt)
  dtcols <- as.list(c(dt[,1]))
  
  tdt <- transpose(dt)
  
  tdt <- cbind(dtrows, tdt)
  row.names(tdt) <- tdt$dtrows

  tdt <- tdt[-(1:9),]

  # tdt[, "ID" := dtrows]
  setnames(tdt, old = names(tdt), new = c("Id",dtcols[[1]]))
  tdt <- tdt[-1,]
  samplenames <- names(tdt[,4:ncol(tdt)])
  
  tdt <- tdt[,(samplenames):= lapply(.SD, as.numeric), .SDcols = samplenames]
  
  #blank substraction => make function to select blank column by user
  dtsub <- tdt[-which(tdt[,4]!=0),]
  
 #export files ready for Workflow4metabolomics: 3 files datamatrix.tsv, variablemetadata.tsv, samplemetadata.tsv
  
  datamatrix <- cbind(dtrows[-(1:9)],tdt[,-(1:4)])
  fwrite(datamatrix, file="o3datamatrix.tsv", sep="\t")
  
  variablemetadata <- cbind(dtrows[-(1:9)], tdt[,1:3])
  fwrite(variablemetadata, file="o3variablemetadata.tsv", sep="\t")

  tdt2 <- tdt1[(1:9),-(1:4)]
  tdt3 <- rbind(tdt2[1,],tdt2[4,],tdt2[9,])
  tdt4 <- transpose(tdt3)
  names(tdt4) <- c("SampleName","GroupID","SampleType")
  samplemetadata <- tdt4
  fwrite(samplemetadata, file="o3samplemetadata.tsv", sep="\t")
  