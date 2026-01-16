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
   # remove markers with 0 intensity in both group
   dtIds = dtIds[Group1 != 0 | Group2 != 0,]
   # replace zero values by small value
   setDT(dtIds)[Group1 == 0, Group1 := 0.0000000001]
   setDT(dtIds)[Group2 == 0, Group2 := 0.0000000001]
   # calculate fold change values
   dtIds[, fc:=Group2/Group1]

   # replace Inf values by large value (10)
   #t[fc == Inf,"fc"] = 10

   # add category name for each class
   dtIds = dtIds %>% mutate(fcclass =
                      case_when(fc < 0.2 ~ "eliminated",
                                fc < 0.5 & fc > 0.2 ~ "decreased",
                                fc < 2 & fc > 0.5 ~ "consistent",
                                fc < 5 & fc > 2 ~ "increased",
                                fc >= 5 ~ "formed")
   ) %>% mutate(fcclass = fct_relevel(fcclass,
             "consistent", "eliminated", "decreased",
             "increased", "formed"))

  return(dtIds)

}

fcPlotGen <- function(t) {
  g <- ggplot(t, aes(fcclass, fill=factor(fcclass)))
  ggplotly(g + geom_bar() + geom_text(stat = "count", aes(label = after_stat(count), y = after_stat(count)+100), position = position_dodge(width = 0.9)) + labs(y = "count") + theme_light() + theme(axis.title.x=element_blank(), legend.position="none") + scale_fill_brewer(palette="Spectral", direction = -1))
}

fcpropPlot <- function(fcvalues, mt, var, type) {
  # Filtrer uniquement les catégories d'intérêt en une seule opération
  fc_filtered <- fcvalues[fcclass %in% c("consistent", "eliminated", "formed"),
                          .(PrimaryId, cat = as.character(fcclass))]

  # Jointure unique au lieu de 3 subset + rbind
  df <- mt[[2]][fc_filtered, on = "PrimaryId", nomatch = NULL]
  df[, cat := fc_filtered[.SD, cat, on = "PrimaryId"]]

  if (type == 1) {
    g <- ggdensity(df, x = var,
                   add = "mean", rug = TRUE,
                   color = "cat", fill = "cat",
                   palette = c("#00AFBB", "#E7B800", "#FC4E07"))
  } else {
    bw <- if (var == "RetentionTime") 2 else 50
    g <- ggplot(df, aes(x = .data[[var]], fill = cat)) +
      geom_histogram(binwidth = bw, position = "dodge")
  }

  ggplotly(g)
}
