#Functions to import  a markertable (csv file from Unifi), prepare and clean the data table, and list all samples
#library(data.table)

markertablePrep <- function(dt){
  #dt <- fread("MarkerTable-ozone-pos.csv")

  #transpose is much faster than t()
    #check with system.time(transpose(df)) and system.time(t(df))
    dtrows <- names(dt)
    dtcols <- as.list(c(dt[,1]))
    tdt <- transpose(dt)

    tdt <- cbind(dtrows, tdt)
    # tdt[, "ID" := dtrows]
    setnames(tdt, old = names(tdt), new = c("Id",dtcols[[1]]))

    tdt <- tdt[-(1:3),]
    tdt <- tdt[-(2:5),]

    # get table of sample metadata (sample name, sample group ID, sample type)
    samplemetadata <- t(tdt[1:2,-(2:5)])
    samplemetadata <- samplemetadata[-1,]
    samplemetadata <- cbind(colnames(tdt[,6:ncol(tdt)]),samplemetadata)
    colnames(samplemetadata) <- c("SampleName", "GroupID", "SampleType")

    tdt <- tdt[-(1:2),]
    dtlist <- list(tdt, samplemetadata)
  return(dtlist)

}

markertableMelt <- function(dt) {
  #blank substraction => make function to select blank column by user
  dtsub <- tdt[-which(tdt[,4]!=0),]

  #melt function from data.table much faster than melt for dataframes (it is a different melt function)
  tdtstack <- melt(tdt, id=c("m/z","DriftTime","RetentionTime"))

  tdtstack$value <- as.numeric(as.character(tdtstack$value))
  tdtstack$`m/z` <- as.numeric(as.character(tdtstack$`m/z`))
  tdtstack$DriftTime <- as.numeric(as.character(tdtstack$DriftTime))
  tdtstack$RetentionTime <- as.numeric(as.character(tdtstack$RetentionTime))
  # class(tdtstack$value)
  # class(tdtstack$`m/z`)
  # system.time(tdtstack <- melt(tdt, id=c("m/z","DriftTime","RetentionTime")))
  # system.time(dftstack <- melt(dft, id=c("m/z","DriftTime","RetentionTime")))

  setnames(tdtstack, old = "variable", new = "sample")

  #names(dftstack)[names(dftstack)=="variable"] <- "sample"
  #supprimer la fin du texte de la colonne sample : _replicate_1
  # Ã  supprimer dans le futur (pas nécessaire de garder)
  tdtstack$sample <- sub("_replicate_1","",tdtstack$sample)


  # dftstack$sample <- gsub("_replicate_1","",dftstack$sample)

  #fonction pour sauvegarder le tableau de données dans l'environnement pour réutilisation du tableau
  #commenter cette fonction si besoin de réutiliser la fonction compoundChoice
  #assign(paste("dftstack"), dftstack, envir = .GlobalEnv)
}

sampleChoice <- function() {

  # fonction qui affiche la liste des échantillons (renvoie une liste).
  #samplelist <- unique(dftstack$sample)
  assign("samplelist", unique(dftstack$sample), envir = .GlobalEnv)

  # fonction qui crée des tableaux individuels pour tous les échantillons Ã  partir de la liste
  for (i in 1:length(samplelist)) {
    assign(paste0("dftstack", i), subset(dftstack, sample %in% samplelist[i]), envir = .GlobalEnv)
  }
}
