dt1 <- fread("Galaxy1126-dataMatrix.tsv")
dt2 <- fread("Galaxy1138-SampleMetadata.tsv")
dt3 <- fread("Galaxy1138-variableMetadata.tsv")

dtstack <- melt(dt1, id=c("name"))
GroupID <- unique(dtstack[,variable])

# set threshold
threshold <- 5000

# number of peaks with intensity > threshold
dtstackfiltered <- dtstack[value>threshold,]
peaknumber <- dtstackfiltered[, .('Number of rows' = .N), by = variable]
plot_ly(x=peaknumber[,variable], y=peaknumber[,`Number of rows`], type="bar")

lowthreshold <- 400000
dtstackfiltered <- dtstackfiltered[value<lowthreshold, ]

dtstackfiltered$name <- as.character(dtstackfiltered$variable)
dtstackfiltered$group <- substr(dtstackfiltered$name, 1, nchar(dtstackfiltered$name) - 14)

dtstackfiltered$group[which(dtstackfiltered$group == "bla")] <- "blanc"
dtstackfiltered$group[which(dtstackfiltered$group == "po")] <- "pool"

dtstackfiltered$groupsample <- substr(dtstackfiltered$group, 1, 4)
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "blan")] <- "blanc"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "Sc1-")] <- "Sc1"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "Sc2-")] <- "Sc2"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V4-d")] <- "V4"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V0.4")] <- "V0.3"

dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "Sc1")] <- "brute SEC"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "Sc2")] <- "décantée SEC"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V0.1")] <- "rejet SEV 1"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V0.2")] <- "rejet SEV 2"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V0.3")] <- "rejet SEV 3"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V4")] <- "rejet SEV 3"



peaknumber_sample <- dtstackfiltered[, .('number_of_peaks' = .N), by = .(variable, group, groupsample)]
peaknumber_mean <- peaknumber_sample[, mean(number_of_peaks), by = .(group, groupsample)]
peaknumber_sd <- peaknumber_sample[, sd(number_of_peaks), by = .(group, groupsample)]
peaknumber <- cbind(peaknumber_mean, peaknumber_sd[, V1])
peaknumber$group[which(peaknumber$group == "Sc1")] <- "brute SEC"
peaknumber$group[which(peaknumber$group == "Sc1-d")] <- "brute SEC - 10 ppm PFA"
peaknumber$group[which(peaknumber$group == "Sc2")] <- "décantée SEC"
peaknumber$group[which(peaknumber$group == "Sc2-d")] <- "décantée SEC - 10 ppm PFA"
peaknumber$group[which(peaknumber$group == "V0.1")] <- "rejet SEV 1"
peaknumber$group[which(peaknumber$group == "V0.1-d")] <- "rejet SEV 1 - 2 ppm PFA"
peaknumber$group[which(peaknumber$group == "V0.2")] <- "rejet SEV 2"
peaknumber$group[which(peaknumber$group == "V0.2-d")] <- "rejet SEV 2 - 2 ppm PFA"
peaknumber$group[which(peaknumber$group == "V0.3")] <- "rejet SEV 3"
peaknumber$group[which(peaknumber$group == "V0.3-d")] <- "rejet SEV 3 - 2 ppm PFA"
peaknumber$group[which(peaknumber$group == "V0.4-d1")] <- "rejet SEV 3 - 30 ppm PFA"
peaknumber$group[which(peaknumber$group == "V0.4-d2")] <- "rejet SEV 3 - 100 ppm PFA"
peaknumber$group[which(peaknumber$group == "V4-d1")] <- "rejet SEV 3 - 1 ppm PFA"
peaknumber$group[which(peaknumber$group == "V4-d2")] <- "rejet SEV 3 - NO2 - 1 ppm PFA"

peaknumber$group <- factor(peaknumber$group, levels = c("blanc", "blanc ex", "pool", "brute SEC", "brute SEC - 10 ppm PFA", "décantée SEC", "décantée SEC - 10 ppm PFA", "rejet SEV 1", "rejet SEV 1 - 2 ppm PFA", "rejet SEV 2", "rejet SEV 2 - 2 ppm PFA", "rejet SEV 3", "rejet SEV 3 - 1 ppm PFA", "rejet SEV 3 - 2 ppm PFA", "rejet SEV 3 - 30 ppm PFA", "rejet SEV 3 - 100 ppm PFA", "rejet SEV 3 - NO2 - 1 ppm PFA"))
peaknumber$groupsample <- factor(peaknumber$groupsample, levels = c("blanc", "pool", "brute SEC", "décantée SEC", "rejet SEV 1", "rejet SEV 2", "rejet SEV 3"))

peakintensity_sample <- dtstackfiltered[, sum(value), by = .(variable, group, groupsample)]
peakintensity_mean <- peakintensity_sample[, mean(V1), by = .(group, groupsample)]
peakintensity_sd <- peakintensity_sample[, sd(V1), by = .(group, groupsample)]
peakintensity <- cbind(peakintensity_mean, peakintensity_sd[, V1])
peakintensity$group[which(peakintensity$group == "Sc1")] <- "brute SEC"
peakintensity$group[which(peakintensity$group == "Sc1-d")] <- "brute SEC - 10 ppm PFA"
peakintensity$group[which(peakintensity$group == "Sc2")] <- "décantée SEC"
peakintensity$group[which(peakintensity$group == "Sc2-d")] <- "décantée SEC - 10 ppm PFA"
peakintensity$group[which(peakintensity$group == "V0.1")] <- "rejet SEV 1"
peakintensity$group[which(peakintensity$group == "V0.1-d")] <- "rejet SEV 1 - 2 ppm PFA"
peakintensity$group[which(peakintensity$group == "V0.2")] <- "rejet SEV 2"
peakintensity$group[which(peakintensity$group == "V0.2-d")] <- "rejet SEV 2 - 2 ppm PFA"
peakintensity$group[which(peakintensity$group == "V0.3")] <- "rejet SEV 3"
peakintensity$group[which(peakintensity$group == "V0.3-d")] <- "rejet SEV 3 - 2 ppm PFA"
peakintensity$group[which(peakintensity$group == "V0.4-d1")] <- "rejet SEV 3 - 30 ppm PFA"
peakintensity$group[which(peakintensity$group == "V0.4-d2")] <- "rejet SEV 3 - 100 ppm PFA"
peakintensity$group[which(peakintensity$group == "V4-d1")] <- "rejet SEV 3 - 1 ppm PFA"
peakintensity$group[which(peakintensity$group == "V4-d2")] <- "rejet SEV 3 - NO2 - 1 ppm PFA"
peakintensity$groupsample <- factor(peakintensity$groupsample, levels = c("blanc", "pool", "brute SEC", "décantée SEC", "rejet SEV 1", "rejet SEV 2", "rejet SEV 3"))

peakintensity$group <- factor(peakintensity$group, levels = c("blanc", "blanc ex", "pool", "brute SEC", "brute SEC - 10 ppm PFA", "décantée SEC", "décantée SEC - 10 ppm PFA", "rejet SEV 1", "rejet SEV 1 - 2 ppm PFA", "rejet SEV 2", "rejet SEV 2 - 2 ppm PFA", "rejet SEV 3", "rejet SEV 3 - 1 ppm PFA", "rejet SEV 3 - 2 ppm PFA", "rejet SEV 3 - 30 ppm PFA", "rejet SEV 3 - 100 ppm PFA", "rejet SEV 3 - NO2 - 1 ppm PFA"))

saveRDS(dtstack, "dtstackPFA")
saveRDS(tdtlab, "tdtlab")
saveRDS(peaknumber, "peaknumber")
saveRDS(peakintensity, "peakintensity")

plot_ly(data = peaknumber, x= ~group, y= ~V1, error_y = ~list(array = V2, color = "#000000"), color = ~groupsample, type="bar") %>%
  layout(xaxis = list(title = ""), yaxis = list(title = "Nombre de pics"))

plot_ly(data = peakintensity, x= ~group, y= ~V1, error_y = ~list(array = V2, color = "#000000"), color = ~groupsample, type="bar") %>%
  layout(xaxis = list(title = ""), yaxis = list(title = "Intensité totale"))

plot_ly(data = peaknumber, x= ~groupsample, y= ~V1, error_y = ~list(array = V2, color = "#000000"), color = ~group, type="bar") %>%
  layout(barmode = "group")


plot_ly(x=dtstackfiltered[,variable], y=dtstackfiltered[,value], type="box", boxpoints = F)
boxplot(dtstackfiltered[,value]~dtstackfiltered[,variable])

plot_ly(x=dtstackfiltered[,group], y=dtstackfiltered[,value], color = dtstackfiltered[,groupsample], type = "box") %>%
  layout(boxmode = "group")

 # sum of intensities > threshold in each sample


# distribution of intensities along retention times


# distribution of intensities along m/z

# code Adèle