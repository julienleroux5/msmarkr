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

calcKendrick <- function(datamatrix, masses){
  if (!"DriftTime" %in% colnames(datamatrix)) {
      dt <- melt(datamatrix, id=c("PrimaryId","RetentionTime","mz"))
    } else {
      dt <- melt(datamatrix, id=c("PrimaryId","RetentionTime","mz","DriftTime"))
    }
  # dt <- dt%>%filter(value>0)
  dt <- dt[value>0,]

  # CH2 gives two lines (one with isotopes, one with relative proportion of isotopes) so must select first value:
  dt$KM <- dt$mz*masses$kendrickratio[1]
  # dt$KM <- dt$mz*masses$kendrickratio
  dt$KMn <- round(dt$KM,0)
  dt$KMD <- round(dt$KMn-dt$KM,4)
  return(dt)
}

kendrickComp <- function(datamatrix, sample1, sample2, masses, mode, diffthreshold){
  s1 <- noquote(sample1)
  s2 <- noquote(sample2)

# selection of variables:
if (!"DriftTime" %in% colnames(datamatrix)) {
    dt <- datamatrix[, c("PrimaryId", "RetentionTime", "mz", ..s1, ..s2), with=F]
    dt2 <- melt(dt, id=c("PrimaryId","mz","RetentionTime"))
  } else {
    dt <- datamatrix[, c("PrimaryId", "RetentionTime", "mz", "DriftTime", ..s1, ..s2), with=F]
    dt2 <- melt(dt, id=c("PrimaryId","mz","DriftTime","RetentionTime"))
  }
dt2 <- dt2[value>0,]
kendrickratio <- masses$kendrickratio[1]
dt2[,KM:=mz*kendrickratio]
dt2[,NKM:=round(KM,0)]
dt2[,KMD:=NKM-KM] # not rounded now as in calcKendrick() function, check if needed
if (!"DriftTime" %in% colnames(datamatrix)) {
  dt3 <- dcast(dt2, PrimaryId + mz + RetentionTime + KM + NKM + KMD ~ variable, fill=0)
} else {
  dt3 <- dcast(dt2, PrimaryId + mz + DriftTime + RetentionTime + KM + NKM + KMD ~ variable, fill=0)
}

dt3[,inc:=ifelse((dt3[,..s2]-dt3[,..s1])*100/dt3[,..s2]>diffthreshold,T,F)]
dt3[,dec:=ifelse((dt3[,..s1]-dt3[,..s2])*100/dt3[,..s1]>diffthreshold,T,F)]
dt3[, KMR:=round(KM/5,4)*5]
dt3[, KMDR:=round(KMD*5,3)/5]

dtinc <- dt3[inc==TRUE]
dtdec <- dt3[dec==TRUE]

# can be deleted, check: dtdec <- dtdec[,KMO:=KM+16]
# check if needed: dtdecinc <- dt[inc==T | dec==T]

# filter all peaks having same KMD values in precursors table (dtdec) and products table (dtinc)
dtdecfiltered <- dtdec[dtdec[,KMDR] %in% intersect(dtdec[,KMDR], dtinc[,KMDR]),]
dtincfiltered <- dtinc[dtinc[,KMDR] %in% intersect(dtdec[,KMDR], dtinc[,KMDR]),]

# apply intensity threshold
# dtdecfiltered <- dtdecfiltered[`SIAAP Avant O3 HLB_replicate_1`>5000]
# dtincfiltered <- dtincfiltered[`SIAAP Après O3 HLB_replicate_1`>5000]

if (mode == 1) {
  rexactmass <- round(masses["exactmass"][1,],0)
} else {
  rexactmass <- -round(masses["exactmass"][1,],0)
}
precursors <- dt3[dt3[,KMR] %in% intersect(dtdecfiltered[,KMR], dtincfiltered[,KMR-rexactmass]),]
products <- dt3[dt3[,KMR] %in% intersect(dtdecfiltered[,KMR+rexactmass], dtincfiltered[,KMR]),]

#keep precursors decreasing in 2nd sample and products increasing in 2nd sample => maybe do this step earlier
precursors <- precursors[dec==T]
products <- products[inc==T]

# bizarre:
#precursors[,productsrt:=products[,RetentionTime] %in% intersect(precursors[,NKM], products[,NKM-16]),]

precursors[,NKMprod:=NKM+rexactmass]
precursors[,NKMprod2:=NKMprod]

precursors[, join_KMR:=KMR]
products[, join_KMR:=KMR]

# merge lines with NKMprod = NKM
setkey(precursors, NKMprod, join_KMR)
setkey(products, NKM, join_KMR)
if (mode == 1) {
  merge <- precursors[products, roll = T] # difference with merge ?
  merge[,NKMprec:=NKM]
} else {
  merge <- products[precursors, roll=T]
  merge[,NKMprec:=i.NKM]
}
#table <- merge[merge[,RetentionTime] < merge[,i.RetentionTime]]

return(merge)
# dans l'autre sens
merge2 <- products[precursors, roll = -Inf]
df2 <- test2[test2[,RetentionTime] < test2[,i.RetentionTime]]
noxides <- test2[test2[,RetentionTime] < test2[,i.RetentionTime]]


# avec merge, a l'air de donner le meme graph que le premier rolling join
products2 <- products
setnames(products2, "NKM", "NKMprod")
test3 <- merge(precursors, products2, by = "NKMprod", allow.cartesian=T)

noxides3 <- test3[test3[,RetentionTime.x] < test3[,RetentionTime.y]]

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
  if("DriftTime" %in% colnames(df)) {
    hovertext = paste("RT (min):", df[,RetentionTime], "; m/z:", df[,mz], "; Drift Time (ms):", df[,DriftTime], "; intensity:", df[,value])
  } else {
    hovertext = paste("RT (min):", df[,RetentionTime], "; m/z:", df[,mz], "; intensity:", df[,value])
  }
  max<-max(df[,value])
  updateSliderInput(session, "kendrick_threshold", step = 1, min = 0, max = max)
  updateNumericInput(session, "kendrick_threshold_num", min = 0, max = max)
  
  # df<-df%>%filter(value>threshold)
  # radius <- sqrt(df$value/ pi) * 0.5
  p <- plot_ly(type='scattergl', mode = "markers", x = ~KMn, y = ~KMD, data=df, size=~value, fill = ~'', sizes = bubblesize, split = df$variable, key = ~PrimaryId, source="kendrickselect",
               marker = list(
                 symbol = 'circle',
                 sizemode = 'diameter',
                 opacity = 0.5,
                 line = list(width = 0.5, color = 'rgba(100, 100, 100,0.5)')
               ),

               text = hovertext
             )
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

# Kendrick analysis plot

ka_kendrickPlot <- function(df, threshold, bubblesize, sample1, sample2, session){

  if("DriftTime" %in% colnames(df)) {
    hovertext1 = paste("RT (min):", df[,RetentionTime], "; m/z:", df[,mz], "; Drift Time (ms):", df[,DriftTime])
    hovertext2 = paste("RT (min):", df[,i.RetentionTime], "; m/z:", df[,i.mz], "; Drift Time (ms):", df[,i.DriftTime])
  } else {
    hovertext1 = paste("RT (min):", df[,RetentionTime], "; m/z:", df[,mz])
    hovertext2 = paste("RT (min):", df[,i.RetentionTime], "; m/z:", df[,i.mz])
  }

  p <- plot_ly(x = df[,NKMprec], y = df[,KMD], type = "scatter", name = sample1,
                           marker = list(size=10, color='rgba(255,90,90,.9'),
                           text = hovertext1
                           )
p <- add_trace(p, x=df[,NKMprod2], y=df[,i.KMD], name = sample2,
                             marker = list(size=10, color='rgba(90,90,90,.9'),
                             text = hovertext2
                             )
p <- layout(p,
           xaxis=list(title="Nominal Kendrick Mass"),
           yaxis = list(title="Kendrick Mass Defect")
         )
p
}
