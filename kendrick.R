#source("https://bioconductor.org/biocLite.R")
#biocLite("Rdisop")

kendrickMassCalc <- function(kendrickratiogroup){
  masses <- getMolecule(kendrickratiogroup)
  masses <- as.data.frame(masses)
  masses$NM <- round(masses$exactmass,0)
  #masses <- masses[-2,-(4:17)]
  masses$kendrickratio <- masses$NM / masses$exactmass
  return(masses)
}

calcKendrick <- function(datamatrix, samplelist, masses){
  dt <- datamatrix[, c("PrimaryId", "RetentionTime", "mz", "DriftTime", noquote(samplelist)), with=F]
  dt <- melt(dt, id=c("PrimaryId","RetentionTime","mz","DriftTime"))
  # dt <- dt%>%filter(value>0)
  dt <- dt[value>0,]

  # CH2 gives two lines (one with isotopes, one with relative proportion of isotopes) so must select first value:
  dt$KM <- dt$mz*masses$kendrickratio[1]
  # dt$KM <- dt$mz*masses$kendrickratio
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
  #dftstack$KM <- as.numeric(as.character(dftstack$mz))*kendrickratio
  #dftstack$NKM <- round(dftstack$KM,0)
  #Calculer le Kendrick Mass defect : KMD = NKM - KM (rounded value ) Kendrick nominal mass is obtained by rounding the Kendrick mass to the nearest integer.
  #dftstack$KMD <- dftstack$NKM-dftstack$KM
  #assign(paste("dftstack"), dftstack, envir = .GlobalEnv)
  #return(dftstack)
#}

#Kendrick plot
kendrickPlot <- function(df, threshold, bubblesize, session){
  #Assigne un numéro "n" correspondant à la position dans la liste de l'élément dftstack
  #n <- which(input$Samples == samplename)
  #Crée un df à partir d'un dftstack.n
  #df <- get(paste("dftstack",n,sep=""))

  # graph "classic" Kendrick plot
  #if(type==1){
  # p <- plot(df$KMn,df$KMD, split=df$variable)
  #}

  max<-max(df[,value])
  updateSliderInput(session, "kendrick_threshold", step = 1, min = 0, max = max)

  # df<-df%>%filter(value>threshold)
  # radius <- sqrt(df$value/ pi) * 0.5
  p <- plot_ly(type='scattergl', mode = "markers", x = ~KMn, y = ~KMD, data=df, size=~value, sizes = bubblesize, split = df$variable, key = ~PrimaryId, source="kendrickselect",
               marker = list(
                 symbol = 'circle',
                 sizemode = 'diameter',
                 opacity = 0.5,
                 line = list(width = 0.5, color = 'rgba(100, 100, 100,0.5)')
               ),

               text = paste("RT (min):", df[,RetentionTime], "; m/z:", df[,mz], "; Drift Time (ms):", df[,DriftTime], "; intensity:", df[,value]))
  p <- layout(p,
              xaxis=list(title="Nominal Kendrick Mass"
                         #,range=c(50,750)
              ),
              yaxis = list(title="Kendrick Mass Defect"
                           #,range=c(-0.05,0.09)
              ),
              legend = list(x=0, y=-0.3, orientation = 'h', itemsizing='constant')
            )
  return(p)
}
