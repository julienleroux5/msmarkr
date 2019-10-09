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

dtstackfiltered$group[which(dtstackfiltered$group == "blanc e")] <- "blanc"
dtstackfiltered$group[which(dtstackfiltered$group == "blanc_r")] <- "blanc"
dtstackfiltered$group[which(dtstackfiltered$group == "blanc_r")] <- "blanc"
dtstackfiltered$grouprep[which(dtstackfiltered$grouprep == "bla")] <- "blanc"
dtstackfiltered$grouprep[which(dtstackfiltered$grouprep == "blanc ex")] <- "blanc"

dtstackfiltered$groupsample <- substr(dtstackfiltered$group, 1, 4)
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "blan")] <- "blanc"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "Sc1-")] <- "Sc1"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "Sc2-")] <- "Sc2"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V4-d")] <- "V4"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V0.4")] <- "V0.3"

dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "Sc1")] <- "SEC-RW"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "Sc2")] <- "SEC-SW"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V0.1")] <- "SEV-TW 1"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V0.2")] <- "SEV-TW 2"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V0.3")] <- "SEV-TW 6"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V1-S")] <- "SEV-TW 3"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V2-S")] <- "SEV-TW 4"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V3-S")] <- "SEV-TW 5"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V1-d")] <- "SEV-TW 3"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V2-d")] <- "SEV-TW 4"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V3-d")] <- "SEV-TW 5"
dtstackfiltered$groupsample[which(dtstackfiltered$groupsample == "V4")] <- "SEV-TW 6"

levels(as.factor(dtstackfiltered$sample))
levels(as.factor(dtstackfiltered$groupsample))
levels(as.factor(dtstackfiltered$group))
levels(as.factor(dtstackfiltered$grouprep))

peaknumber_sample <- dtstackfiltered[, .('number_of_peaks' = .N), by = .(sample, grouprep, group, groupsample)]
peaknumber_mean <- peaknumber_sample[, mean(number_of_peaks), by = .(grouprep, group, groupsample)]
peaknumber_sd <- peaknumber_sample[, sd(number_of_peaks), by = .(grouprep)]
peaknumber <- cbind(peaknumber_mean, peaknumber_sd[, V1])
peaknumber$grouprep[which(peaknumber$grouprep == "Sc1")] <- "SEC-RW"
peaknumber$grouprep[which(peaknumber$grouprep == "Sc1-d")] <- "SEC-RW + 10 ppm PFA"
peaknumber$grouprep[which(peaknumber$grouprep == "Sc2")] <- "SEC-SW"
peaknumber$grouprep[which(peaknumber$grouprep == "Sc2-d")] <- "SEC-SW + 10 ppm PFA"
peaknumber$grouprep[which(peaknumber$grouprep == "V0.1")] <- "SEV-TW1"
peaknumber$grouprep[which(peaknumber$grouprep == "V0.1-d")] <- "SEV-TW1 + 2 ppm PFA"
peaknumber$grouprep[which(peaknumber$grouprep == "V0.2")] <- "SEV-TW2"
peaknumber$grouprep[which(peaknumber$grouprep == "V0.2-d")] <- "SEV-TW2 + 2 ppm PFA"
peaknumber$grouprep[which(peaknumber$grouprep == "V0.3")] <- "SEV-TW6"
peaknumber$grouprep[which(peaknumber$grouprep == "V0.3-d")] <- "SEV-TW6 + 2 ppm PFA"
peaknumber$grouprep[which(peaknumber$grouprep == "V1")] <- "SEV-TW3"
peaknumber$grouprep[which(peaknumber$grouprep == "V1-d")] <- "SEV-DW (1.2 ppm PFA)"
peaknumber$grouprep[which(peaknumber$grouprep == "V2")] <- "SEV-TW4"
peaknumber$grouprep[which(peaknumber$grouprep == "V2-d")] <- "SEV-DW (0.8 ppm PFA)"
peaknumber$grouprep[which(peaknumber$grouprep == "V3")] <- "SEV-TW5"
peaknumber$grouprep[which(peaknumber$grouprep == "V3-d")] <- "SEV-DW (2.5 ppm PFA)"
peaknumber$grouprep[which(peaknumber$grouprep == "V0.4-d1")] <- "SEV-TW6 + 30 ppm PFA"
peaknumber$grouprep[which(peaknumber$grouprep == "V0.4-d2")] <- "SEV-TW6 + 100 ppm PFA"
peaknumber$grouprep[which(peaknumber$grouprep == "V4-d1")] <- "SEV-TW6 + 1 ppm PFA"
peaknumber$grouprep[which(peaknumber$grouprep == "V4-d2")] <- "SEV-TW6 + 2 mg-N/L of NO2- + 1 ppm PFA"

peaknumber$grouprep <- factor(peaknumber$grouprep, levels = c("blanc", "po", "SEV-TW1", "SEV-TW1 + 2 ppm PFA", "SEV-TW2", "SEV-TW2 + 2 ppm PFA", "SEV-TW3", "SEV-DW (1.2 ppm PFA)", "SEV-TW4", "SEV-DW (0.8 ppm PFA)", "SEV-TW5", "SEV-DW (2.5 ppm PFA)", "SEV-TW6", "SEV-TW6 + 1 ppm PFA", "SEV-TW6 + 2 ppm PFA", "SEV-TW6 + 30 ppm PFA", "SEV-TW6 + 100 ppm PFA", "SEV-TW6 + 2 mg-N/L of NO2- + 1 ppm PFA", "SEC-RW", "SEC-RW + 10 ppm PFA", "SEC-SW", "SEC-SW + 10 ppm PFA"))
peaknumber$groupsample <- factor(peaknumber$groupsample, levels = c("blanc", "pool", "SEC-RW", "SEC-SW", "SEV-TW 1", "SEV-TW 2", "SEV-TW 3", "SEV-TW 4", "SEV-TW 5", "SEV-TW 6"))
# revert order of factors for plot
peaknumber$grouprep <- factor(peaknumber$grouprep, levels=rev(levels(peaknumber$grouprep)))

peakintensity_sample <- dtstackfiltered[, sum(value), by = .(sample, grouprep, group, groupsample)]
peakintensity_mean <- peakintensity_sample[, mean(V1), by = .(grouprep, group, groupsample)]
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
peakintensity$groupsample <- factor(peakintensity$groupsample, levels = c("blanc", "pool", "SEC-RW", "SEC-SW", "SEV-TW 1", "SEV-TW 2", "SEV-TW 3"))
peakintensity$group <- factor(peakintensity$group, levels = c("blanc", "blanc ex", "pool", "brute SEC", "brute SEC - 10 ppm PFA", "décantée SEC", "décantée SEC - 10 ppm PFA", "rejet SEV 1", "rejet SEV 1 - 2 ppm PFA", "rejet SEV 2", "rejet SEV 2 - 2 ppm PFA", "rejet SEV 3", "rejet SEV 3 - 1 ppm PFA", "rejet SEV 3 - 2 ppm PFA", "rejet SEV 3 - 30 ppm PFA", "rejet SEV 3 - 100 ppm PFA", "rejet SEV 3 - NO2 - 1 ppm PFA"))


saveRDS(dtstack, "dtstackPFA")
saveRDS(tdtlab, "tdtlab")
saveRDS(peaknumber, "peaknumber")
saveRDS(peakintensity, "peakintensity")

peaknumberforplot <- peaknumber[-which(grouprep == "blanc")]
peaknumberforplot <- peaknumberforplot[-which(grouprep == "po")]

p <- plot_ly(data = peaknumberforplot, y= ~grouprep, x= ~V1, error_x = ~list(array = V2, color = "#000000"), color = ~groupsample, type="bar", orientation = "h") %>%
  layout(yaxis = list(title = ""), xaxis = list(title = "Number of markers"), showlegend = F)
p
# export as SVG file
packageVersion('plotly')
install.packages("processx")
require("processx")
orca(p, "barchart.svg")

plot_ly(data = peakintensity, x= ~grouprep, y= ~V1, error_y = ~list(array = V2, color = "#000000"), color = ~grouprep, type="bar") %>%
  layout(xaxis = list(title = ""), yaxis = list(title = "Intensité totale"))

plot_ly(data = peaknumber, x= ~groupsample, y= ~V1, error_y = ~list(array = V2, color = "#000000"), color = ~group, type="bar") %>%
  layout(barmode = "group")


plot_ly(x=dtstackfiltered[,variable], y=dtstackfiltered[,value], type="box", boxpoints = F)
boxplot(dtstackfiltered[,value]~dtstackfiltered[,variable])

plot_ly(x=dtstackfiltered[,group], y=dtstackfiltered[,value], color = dtstackfiltered[,groupsample], type = "box") %>%
  layout(boxmode = "group")


plotly2Dscattergl(dtlist[[1]], c("V0.3-S_replicate_3","V0.3-d-S_replicate_3"), "RetentionTime", "m/z", 1, c(1,50))
