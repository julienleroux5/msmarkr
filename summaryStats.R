
# function to set a threshold for summary plots of peak numbers and total intensity

#dt <- tdt
#threshold <- 10000

dtfilter <- function(dt, threshold){
  
  dt <- dt[,-(2:5)]
  dtstack <- melt(dt, id=c("PrimaryId"))

  # number of peaks with intensity > threshold
  dtstackfiltered <- dtstack[value>threshold]
  return(dtstackfiltered)
}

# boxplots
summaryBoxplots <- function(dtstackfiltered, session) {

p <- plot_ly(data = dtstackfiltered, x= ~variable, y = ~value, type = "box"
             , boxpoints="all", jitter = 0.3
             )

  return(p)
}

# replicates management

# set groups of samples for comparisons inside group (ex. before/after treatment)


# number of peaks (mean and sd) per groups of replicate samples

peaknumber <- function(dtfiltered) {
  peaknumber_sample <- dtfiltered[, .('number_of_peaks' = .N), by = .(variable, group, groupsample)]
  peaknumber_mean <- peaknumber_sample[, mean(number_of_peaks), by = .(group, groupsample)]
  peaknumber_sd <- peaknumber_sample[, sd(number_of_peaks), by = .(group, groupsample)]
  peaknumber <- cbind(peaknumber_mean, peaknumber_sd[, V1])
  
  return(peaknumber)
}

# two lines necessary? 
#peaknumber$group <- factor(peaknumber$group, levels = c("blanc", "blanc ex", "pool", "brute SEC", "brute SEC - 10 ppm PFA", "décantée SEC", "décantée SEC - 10 ppm PFA", "rejet SEV 1", "rejet SEV 1 - 2 ppm PFA", "rejet SEV 2", "rejet SEV 2 - 2 ppm PFA", "rejet SEV 3", "rejet SEV 3 - 1 ppm PFA", "rejet SEV 3 - 2 ppm PFA", "rejet SEV 3 - 30 ppm PFA", "rejet SEV 3 - 100 ppm PFA", "rejet SEV 3 - NO2 - 1 ppm PFA"))
#peaknumber$groupsample <- factor(peaknumber$groupsample, levels = c("blanc", "pool", "brute SEC", "décantée SEC", "rejet SEV 1", "rejet SEV 2", "rejet SEV 3"))

# total intensity of peaks (mean and sd) per groups of replicate samples
peakintensity <- function(dtfiltered) {
  peakintensity_sample <- dtstackfiltered[, sum(value), by = .(variable, group, groupsample)]
  peakintensity_mean <- peakintensity_sample[, mean(V1), by = .(group, groupsample)]
  peakintensity_sd <- peakintensity_sample[, sd(V1), by = .(group, groupsample)]
  peakintensity <- cbind(peakintensity_mean, peakintensity_sd[, V1])
  return(peakintensity)
  }