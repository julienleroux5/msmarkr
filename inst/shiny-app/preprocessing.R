
#datamatrix<-dtlist[[1]]
#variablemetadata <- dtlist[[2]]
#samplemetadata<-dtlist[[3]]

#dt=datamatrix

repfilter<-function(dt, variablemetadata, samplemetadata){
  group <- as.factor(samplemetadata$GroupID)
  #nlevels(group)
  #levels(group)[11]

  #create replicate filtered table
  tdtfiltered <- data.table(NULL)
  tdt<-data.table(NULL)

  # if marker present in only one or two replicates, replace by 0
  for(i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[,GroupID %in% levels(group)[i]], SampleName]
    tdt <- dt[, names(dt)[names(dt) %in% samplenames], with=F]
    test <- rowSums(tdt>0)
    tdt[test<ncol(tdt)] <- 0
    #colSums(tdt > 0)
    tdtfiltered <- cbind(tdtfiltered, tdt)
  }
  tdtfiltered[] <- lapply(tdtfiltered, as.numeric)
  tdtfiltered <- cbind(dt[,1], tdtfiltered)
  # remove markers with only 0 values in all samples
  tdtfiltered<-tdtfiltered%>%filter_if(is.numeric, any_vars(.>0))%>%as.data.table()
  tdtfiltered<-merge(variablemetadata, tdtfiltered, by = "PrimaryId")
  #dtfilteredlist <- list(tdtfiltered, samplemetadata)
  newvariablemetadata = tdtfiltered[, 1:ncol(variablemetadata)]
  newdatamatrix = tdtfiltered[, -(1:ncol(variablemetadata))]
  return(list(newvariablemetadata, newdatamatrix))
}


#substract blank sample
substractblank <- function(mt, blanksample){
  datamatrix <- mt[[1]]
  samplemetadata <- mt[[3]]
  variablemetadata <- mt[[2]]
  # Ajouter PrimaryId au datamatrix pour pouvoir filtrer les lignes
  dtsub <- cbind(variablemetadata[, 1], datamatrix)

  # Ne garder que les blancs encore présents dans le datamatrix
  blanksample <- blanksample[blanksample %in% names(dtsub)]

  for(sample in blanksample) {
    # test needed if replicates have been filtered previously
    if(colSums(dtsub[, ..sample]) != 0) {
      # Garder uniquement les lignes où le blanc est à 0
      dtsub <- dtsub[dtsub[[sample]] == 0, ]
      # Mettre à jour variablemetadata en se basant sur les PrimaryId restants
      variablemetadata <- variablemetadata[PrimaryId %in% dtsub$PrimaryId]
    }
    # Retirer la colonne blank après traitement
    dtsub[, (sample) := NULL]
  }

  # Retirer la colonne PrimaryId du datamatrix final
  dtsub[, PrimaryId := NULL]

  submt <- list(dtsub, variablemetadata, samplemetadata)
  return(submt)
}


#
# #replace all zero values by min value (~ LD of a marker)
# min<-apply(tdtfiltered[,6:length(tdtfiltered)], 1, FUN = function(x) {min(x[x > 0])})
# #for each column, replace 0 values by min value of the line
# for(j in 2:length(tdtfiltered)) {
#   i1 <- tdtfiltered[[j]]==0
#   set(tdtfiltered, i=which(i1), j=j, value = min[i1])
# }

# normalization

# normalizing by intensity of Internal Standard
ISNormalization <- function(dt, ISmarker){
  # separate PrimaryId column
  PrimaryIds <- dt[,"PrimaryId"]
  # creates NaN values when dividing 0 by 0:
  tdtnorm <- as.data.table(mapply('/', dt[,2:ncol(dt)], dt[PrimaryId == ISmarker,2:ncol(dt)]))
  setnafill(tdtnorm, fill = 0)
  # rounding digits to limit the size of the exported csv table.
  tdtnorm = round(tdtnorm, 6)
  #tdtnorm <- cbind(dt[,1:5],tdtnorm)
  # remove IS marker to avoid bugs in statistics (e.g. PCA scaling) due to zero variance
  tdtnorm <- cbind(PrimaryIds, tdtnorm)
  tdtnorm <- tdtnorm[!(tdtnorm$PrimaryId %in% ISmarker),]
  #remove PrimaryId column
  tdtnorm <- tdtnorm[,-1]
  return(tdtnorm)
}
# normalizing by total intensity of sample
TINormalization <- function(dt){
  tdtnorm <- as.data.table(mapply('/', dt, colSums(dt)))
  setnafill(tdtnorm, fill = 0)
  tdtnorm = round(tdtnorm, 6)
  #tdtnorm <- cbind(dt[,1:5],tdtnorm)
  return(tdtnorm)
}
