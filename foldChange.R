## Fold Change
#---------------


#======Get fold change values between two samples or two groups of samples

fcValuesCalc <- function(mt, group1, group2) {
  datamatrix = cbind(mt[[2]], mt[[1]])
  samplemetadata = mt[[3]]
  g1meta = samplemetadata[samplemetadata$SampleName %in% group1,]
  g1meta$Compgroup = "Group1"
  g2meta = samplemetadata[samplemetadata$SampleName %in% group2,]
  g2meta$Compgroup = "Group2"
  selmeta = rbind(g1meta, g2meta)

  group <- as.factor(selmeta$Compgroup) #Group factors

  data = datamatrix
  dtIds <- as.data.table(data[,PrimaryId])
  colnames(dtIds) <- "PrimaryId"
  # calculate intensity mean for each marker by group
  for(i in 1:nlevels(group)) {
     samplenames <- selmeta[selmeta[,Compgroup %in% levels(group)[i]], SampleName]
     tdt <- data[, names(data)[names(data) %in% samplenames], with=F]
     tdt[,mean:=rowMeans(.SD)]
     dtIds <- cbind(dtIds, tdt$mean)
     names(dtIds)[names(dtIds) == "V2"] <- levels(group)[i]
  }
  # needed to remove values < threshold
   # dtIds <- melt(dtIds, id=c("PrimaryId"))
   # # dt <- dt[dt[, .SD[, value] > intensitythreshold]]
   # dtIds <- dcast(dtIds, PrimaryId ~ variable, value.var = "value")
   # dtIds[is.na(dtIds)] <- 0

   # calculate fold change values
   dtIds[, fc:=Group2/Group1]
   # remove NA values (markers with 0 intensity in both group)
   t = dtIds[-which(is.na(dtIds$fc)),]
   # replace Inf values by large value (10)
   t[fc == Inf,"fc"] = 10

   # add category name for each class
   t = t %>% mutate(fcclass =
                      case_when(fc < 0.2 ~ "eliminated",
                                fc < 0.5 & fc > 0.2 ~ "decreased",
                                fc < 2 & fc > 0.5 ~ "consistent",
                                fc < 5 & fc > 2 ~ "increased",
                                fc >= 5 ~ "formed")
   ) %>% mutate(fcclass = fct_relevel(fcclass,
             "consistent", "eliminated", "decreased",
             "increased", "formed"))

  return(t)

}

fcPlotGen <- function(t) {
  g <- ggplot(t, aes(fcclass, fill=factor(fcclass)))
  ggplotly(g + geom_bar() + geom_text(stat = "count", aes(label = after_stat(count), y = after_stat(count)+100), position = position_dodge(width = 0.9)) + labs(y = "count") + theme_light() + theme(axis.title.x=element_blank(), legend.position="none") + scale_fill_brewer(palette="Spectral", direction = -1))
}

fcpropPlot <- function(fcvalues, var, type) {
  fc = fcvalues

  fc1 = fc[fcclass == "consistent", .(PrimaryId)]
  fc1s = subset(mt[[2]],PrimaryId %in% fc1$PrimaryId)
  fc1s$cat = "consistent"

  fc2 = fc[fcclass == "eliminated", .(PrimaryId)]
  fc2s = subset(mt[[2]],PrimaryId %in% fc2$PrimaryId)
  fc2s$cat = "eliminated"

  fc3 = fc[fcclass == "formed", .(PrimaryId)]
  fc3s = subset(mt[[2]],PrimaryId %in% fc3$PrimaryId)
  fc3s$cat = "formed"

  df = rbind(fc1s, fc2s, fc3s)

  if (type == 1) {
    g = ggdensity(df, x = var,
          add = "mean", rug = TRUE,
          color = "cat", fill = "cat",
          palette = c("#00AFBB", "#E7B800", "#FC4E07"))
  } else {
    if (var == "RetentionTime") {bw = 2} else {bw = 50}
    var = sym(var)
    g = ggplot(df, aes(x=!!var, fill=cat)) +
      geom_histogram(binwidth=bw, position="dodge")
  }
return(ggplotly(g))
}
