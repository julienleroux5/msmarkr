#Fonction pour la sÃ©lection d'un composÃ© modÃ¨le et le nettoyage du tableau de marqueurs
#library(data.table)

#todo : optimiser la vitesse en utilisant data.table plutot que les dataframes

compoundChoice <- function(dt){
  #dt <- fread("MarkerTable-230518-Atenolol (pos)-reprocess-modifiers.csv")
  
  #dft <- t(df)
  #transpose is much faster than t()
  #check with system.time(transpose(df)) and system.time(t(df))
  dtrows <- names(dt)
  dtcols <- as.list(c(dt[,1]))
  tdt <- transpose(dt)
  # tdt[, "ID" := dtrows]
  setnames(tdt, old = names(tdt), new = c(dtcols[[1]]))
  tdt <- tdt[-(1:9),-4]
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
  # Ã  supprimer dans le futur (pas nÃ©cessaire de garder)
  tdtstack$sample <- sub("_replicate_1","",tdtstack$sample)
  
  
  # dftstack$sample <- gsub("_replicate_1","",dftstack$sample)
  
  #fonction pour sauvegarder le tableau de donnÃ©es dans l'environnement pour rÃ©utilisation du tableau
  #commenter cette fonction si besoin de rÃ©utiliser la fonction compoundChoice
  #assign(paste("dftstack"), dftstack, envir = .GlobalEnv)
  return(tdtstack)
  
}

#system.time(compoundChoice("Atenolol"))

compoundChoiceOld <- function(nom){
  if(nom=="Atenolol"){df <- fread("MarkerTable-230518-Atenolol (pos)-reprocess-modifiers.csv") }
  if(nom=="Diclofenac"){df <- fread("MarkerTable-230518-Diclofenac (pos)-reprocess-modifiers.csv") }
  if(nom=="Paracetamol"){df <- fread("MarkerTable-230518-Paracetamol (pos)-reprocess-modifiers.csv") }
  if(nom=="BisphenolA"){df <- fread("MarkerTable-290518-BisphenolA (pos)-reprocess-modifiers.csv")}
  if(nom=="Caffeine"){df <- fread("MarkerTable-290518-Caffeine (pos)-reprocess-modifiers.csv") }
  if(nom=="Irbesartan"){df <- fread("MarkerTable-290518-Irbesartan (pos)-reprocess-modifiers.csv") }
  
  #dt <- fread("MarkerTable-230518-Atenolol (pos)-reprocess-modifiers.csv")
  
  tdf <- t(df)
  colnames(tdf) <- tdf[1,]
  tdf <- tdf[-(1:9),-4]
  tdf <- as.data.frame(tdf)
  #melt function from data.table much faster than melt for dataframes (it is a different melt function)
  tdfstack <- melt(tdf, id=c("m/z","DriftTime","RetentionTime"))
  
  tdfstack$value <- as.numeric(as.character(tdfstack$value))
  tdfstack$`m/z` <- as.numeric(as.character(tdfstack$`m/z`))
  # class(tdtstack$value)
  # class(tdtstack$`m/z`)
  # system.time(tdtstack <- melt(tdt, id=c("m/z","DriftTime","RetentionTime")))
  # system.time(dftstack <- melt(dft, id=c("m/z","DriftTime","RetentionTime")))
  
  
  
  names(tdfstack)[names(tdfstack)=="variable"] <- "sample"
  #supprimer la fin du texte de la colonne sample : _replicate_1
  # Ã  supprimer dans le futur (pas nÃ©cessaire de garder)
  tdfstack$sample <- sub("_replicate_1","",tdfstack$sample)
  
  
  # dftstack$sample <- gsub("_replicate_1","",dftstack$sample)
  
  #fonction pour sauvegarder le tableau de donnÃ©es dans l'environnement pour rÃ©utilisation du tableau
  #commenter cette fonction si besoin de rÃ©utiliser la fonction compoundChoice
  #assign(paste("dftstack"), dftstack, envir = .GlobalEnv)
  return(tdfstack)
  
}

#system.time(compoundChoiceOld("Atenolol"))

sampleChoice <- function() {
  
  # fonction qui affiche la liste des Ã©chantillons (renvoie une liste).
  #samplelist <- unique(dftstack$sample)
  assign("samplelist", unique(dftstack$sample), envir = .GlobalEnv) 
  
  # fonction qui crÃ©e des tableaux individuels pour tous les Ã©chantillons Ã  partir de la liste
  for (i in 1:length(samplelist)) {
    assign(paste0("dftstack", i), subset(dftstack, sample %in% samplelist[i]), envir = .GlobalEnv)
  }
}

