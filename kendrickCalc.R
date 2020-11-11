#source("https://bioconductor.org/biocLite.R")
#biocLite("Rdisop")


calculKendrick <- function(datamatrix, samplelist, kendrickratiogroup){

  masses <- getMolecule(kendrickratiogroup)
  masses <- as.data.frame(masses)
  masses$NM <- round(masses$exactmass,0)
  #masses <- masses[-2,-(4:17)]
  masses$kendrickratio <- masses$NM / masses$exactmass

  dt <- datamatrix[, c("PrimaryId", "RetentionTime", "m/z", "DriftTime", noquote(samplelist)), with=F]
  dt <- melt(dt, id=c("PrimaryId","RetentionTime","m/z","DriftTime"))
  # dt <- dt%>%filter(value>0)
  dt <- dt[value>0,]

  # find why CH2 gave two lines
  dt$KM <- dt$`m/z`*masses$kendrickratio[1]
  # dt$KM <- dt$`m/z`*masses$kendrickratio
  dt$KMn <- round(dt$KM,0)
  dt$KMD <- round(dt$KMn-dt$KM,4)
  return(dt)
}




#version jeremy

#calculKendrick <- function(dftstack, kendrickratiogroup){
#  library(Rdisop)
#
 # masses <- getMolecule(kendrickratiogroup)
 # masses <- as.data.frame(masses)
  #masses$NM <- round(masses$exactmass,0)
  #masses <- masses[-2,-(4:17)]
  #masses$kendrickratio <- masses$NM / masses$exactmass

  #Multiplier les masses par un ratio de réference : KM = mass * (14/14.01565) pour CH2
  #kendrickratio <- masses[which(masses$formula == kendrickratiogroup),5]

  #Calcul KM = accurate mass * Ratio
  #dftstack$value <- as.numeric(as.character(dftstack$value))
  #dftstack$KM <- as.numeric(as.character(dftstack$`m/z`))*kendrickratio
  #dftstack$NKM <- round(dftstack$KM,0)
  #Calculer le Kendrick Mass defect : KMD = NKM - KM (rounded value ) Kendrick nominal mass is obtained by rounding the Kendrick mass to the nearest integer.
  #dftstack$KMD <- dftstack$NKM-dftstack$KM
  #assign(paste("dftstack"), dftstack, envir = .GlobalEnv)
  #return(dftstack)
#}
