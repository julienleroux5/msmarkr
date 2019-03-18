tdtclichy <- tdt2[,6:20]
tdtclichy <- rbind(list(0, 0, 0, 15, 15, 15, 30, 30, 30, 45, 45, 45, 60, 60, 60), tdtclichy)
dtclichy <- transpose(tdtclichy)
as.numeric(tdtclichy[1,])
corresult <- cor.test(as.numeric(dtclichy[,1]) ~ as.numeric(dtclichy[,2]))


# ideal : substract all markers present in blank  :


library(plotly)
# set threshold
threshold <- 0
dtstackfiltered <- tdtstack
# number of peaks with intensity > threshold
dtstackfiltered <- tdtstack[value>threshold,]

lowthreshold <- 10000
dtstackfiltered <- dtstackfiltered[value<lowthreshold, ]

dtstackfiltered$name <- as.character(dtstackfiltered$sample)
dtstackfiltered$name <- substr(dtstackfiltered$name, 1, nchar(dtstackfiltered$name) - 12)

dtstackfiltered$grouprep <- substr(dtstackfiltered$name, 1, nchar(dtstackfiltered$name) - 2)
dtstackfiltered$group <- substr(dtstackfiltered$name, 1, 7)
dtstackfiltered$time <- substr(dtstackfiltered$grouprep, nchar(dtstackfiltered$grouprep) - 4, nchar(dtstackfiltered$grouprep)-3)

dtstackfiltered$time[which(dtstackfiltered$time == "")] <- "blanc"
dtstackfiltered$time[which(dtstackfiltered$time == "-0")] <- "0"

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



peaknumber_sample <- dtstackfiltered[, .('number_of_peaks' = .N), by = .(sample, grouprep, group)]
peaknumber_mean <- peaknumber_sample[, mean(number_of_peaks), by = .(grouprep)]
peaknumber_sd <- peaknumber_sample[, sd(number_of_peaks), by = .(grouprep)]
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

peakintensity_sample <- dtstackfiltered[, sum(value), by = .(sample, grouprep, group)]
peakintensity_mean <- peakintensity_sample[, mean(V1), by = .(grouprep)]
peakintensity_sd <- peakintensity_sample[, sd(V1), by = .(grouprep)]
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

plot_ly(data = peaknumber, x= ~grouprep, y= ~V1, error_y = ~list(array = V2, color = "#000000"), color = ~grouprep, type="bar") %>%
  layout(xaxis = list(title = ""), yaxis = list(title = "Nombre de pics"))

plot_ly(data = peakintensity, x= ~grouprep, y= ~V1, error_y = ~list(array = V2, color = "#000000"), color = ~grouprep, type="bar") %>%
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