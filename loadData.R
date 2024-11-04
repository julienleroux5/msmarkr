#Function to import  a markertable (csv file from Unifi), prepare and clean the data table, and list all samples
#library(data.table)

markertablePrep <- function(dt, mtname){

  #dt <- fread("markertablePFA.csv")

  #transpose is much faster than t()
    #check with system.time(transpose(df)) and system.time(t(df))
    dtrows <- names(dt)
    dtcols <- as.list(c(dt[,1]))
    dtcols[[1]][1] <- "mz"
    # get table of sample metadata (sample name, sample group ID, sample type)
    samplemetadata <- dt[-(1:4),.(PrimaryId,`Group ID`,`Sample type`)]
    if (samplemetadata[1,1] == "ccs")
      samplemetadata <- samplemetadata[-1,]
    colnames(samplemetadata) <- c("SampleName", "GroupID", "SampleType")

    dt2 <- dt[,-(1:9)]
    dtrows2 <- dtrows[-(1:9)]
    # following tdt table contains all intensities and variablemetadata columns (mz, rt, dt if present, comment)
    tdt <- transpose(dt2)
    # adding PrimaryId column
    tdt <- cbind(dtrows2, tdt)
    # tdt[, "ID" := dtrows]
    setnames(tdt, old = names(tdt), new = c("PrimaryId",dtcols[[1]]))
    # check if DriftTime column is present
    if (!"DriftTime" %in% colnames(tdt)) {
      variablemetadata <- tdt[, 1:4]
      tdtf <- tdt[, -(1:4)]
    } else {
      variablemetadata <- tdt[, 1:5]
      tdtf <- tdt[, -(1:5)]
    }
    if ("ccs" %in% names(tdt)) {
      variablemetadata <- cbind(variablemetadata, ccs = tdt$ccs)
      tdtf <- tdt[, -(1:6)]
    }

    mtmetadata <- list("rawmtname" = mtname)

    dtlist <- list("dt" = tdtf, "variablemetadata" = variablemetadata, "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
    return(dtlist)

}

#Function to import  a markertable (rds file from R patRoon featureGroups object), prepare and clean the data table, and list all samples
#library(data.table)

markertablePrepRds <- function(rdsfile, mtname){
  #rdsfile <- readRDS("/media/data/julien/marker-table/fGroupsTestCaroopenms.rds")
  dtrows <- names(rdsfile@groups)
  dt <- rdsfile@groups
  tdt <- transpose(dt)
  setnames(tdt, old = names(tdt), new = rdsfile@analysisInfo[["analysis"]])
  if (!is.null(rdsfile@groupInfo[["dts"]])) {
    dts = rdsfile@groupInfo[["dts"]]
  } else {
    dts = 0
  }

  # get table of variables metadata (PrimaryId, m/z, RT and DT (if any) of all markers)
  variablemetadata <- data.table(
    PrimaryId = dtrows,
    mz = rdsfile@groupInfo[["mzs"]],
    RetentionTime = rdsfile@groupInfo[["rts"]] / 60,
    DriftTime = dts,
    Comment = NA
    )
    # get table of sample metadata (sample name, sample group ID, sample type)
  samplemetadata <- data.table(
    SampleName = rdsfile@analysisInfo[["analysis"]],
    GroupID = rdsfile@analysisInfo[["group"]],
    SampleType = "unknown"
  )

  #tdt <- cbind(variablemetadata, tdt)

  mtmetadata <- list("rawmtname" = mtname)

  dtlist <- list("dt" = tdt, "variablemetadata" = variablemetadata, "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
  return(dtlist)

}

markertableMelt <- function(dt) {
  #blank substraction => make function to select blank column by user
  dtsub <- tdt[-which(tdt[,4]!=0),]

  tdt2 <- tdt[,Comment:=NULL]

  #melt function from data.table much faster than melt for dataframes (it is a different melt function)
  tdtstack <- melt(tdt2, id=c("PrimaryId","mz","DriftTime","RetentionTime"))

  #tdtstack$value <- as.numeric(as.character(tdtstack$value))
  #tdtstack$`m/z` <- as.numeric(as.character(tdtstack$`m/z`))
  #tdtstack$DriftTime <- as.numeric(as.character(tdtstack$DriftTime))
  #tdtstack$RetentionTime <- as.numeric(as.character(tdtstack$RetentionTime))
  # class(tdtstack$value)
  # class(tdtstack$`m/z`)
  # system.time(tdtstack <- melt(tdt, id=c("m/z","DriftTime","RetentionTime")))
  # system.time(dftstack <- melt(dft, id=c("m/z","DriftTime","RetentionTime")))

  setnames(tdtstack, old = "variable", new = "sample")

  #names(dftstack)[names(dftstack)=="variable"] <- "sample"
  #supprimer la fin du texte de la colonne sample : _replicate_1
  # A supprimer dans le futur (pas nécessaire de garder)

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

  # fonction qui crée des tableaux individuels pour tous les échantillons a partir de la liste

  for (i in 1:length(samplelist)) {
    assign(paste0("dftstack", i), subset(dftstack, sample %in% samplelist[i]), envir = .GlobalEnv)
  }
}


#Function to import  a feature table from MZmine (csv file exported from MZmine), prepare and clean the data table, and list all samples

markertablePrepMzmine <- function(featureList, mtname){
  fl = featureList
  vartable = fl[, c("rt", "mz", "ion_mobility")]
  vartable = vartable[, PrimaryId := paste(mz, rt, ion_mobility, sep = "_")]
  setcolorder(vartable, c("PrimaryId", "mz", "rt", "ion_mobility"))
  setnames(vartable, c("PrimaryId", "mz", "rt", "ion_mobility"), c("PrimaryId", "mz", "RetentionTime", "DriftTime"))

  samplestable = select(fl,contains("datafile"))
  samplestable = select(samplestable, contains("area"))
  # replace NA by 0
  samplestable[is.na(samplestable)] = 0

  samplenames = substring(names(samplestable),10, nchar(names(samplestable))-10)
  samplenames = str_remove(samplenames, "\\.")

  setnames(samplestable, names(samplestable), samplenames)

  samplemetadata = data.frame("SampleName" = names(samplestable))
  samplemetadata2 = setNames(data.table(matrix(nrow = nrow(samplemetadata), ncol = 2)), c("GroupID", "SampleType"))
  samplemeta = cbind(samplemetadata, samplemetadata2)
  samplemeta = as.data.table(samplemeta)

    mtmetadata <- list("rawmtname" = mtname)

    dtlist <- list("dt" = samplestable, "variablemetadata" = vartable, "samplemetadata" = samplemeta, "mtmetadata" = mtmetadata)
    return(dtlist)

}
